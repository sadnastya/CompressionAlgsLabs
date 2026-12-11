package lab1

import java.io._
import java.nio.charset.StandardCharsets.US_ASCII
import scala.collection.mutable.ArrayBuffer
import Schema._

final case class EncodeStats(rows: Long,
                             sessions: Long,
                             malformed: Long,
                             srcBytes: Long,
                             dstBytes: Long,
                             colBytes: Array[Long],
                             millis: Long)

/** Encodes the click-stream CSV into the custom columnar binary format.
  *
  * Per block of rows each column is turned into its own independent bit stream:
  *   session_id      run-length encoded v4 UUIDs (122 bits/run + run length)
  *   event_name      4-bit dictionary code
  *   event_time      delta vs. previous timestamp, /1e6 when the delta is a
  *                   whole number of seconds, then length-prefixed binary
  *   event_id        raw 122 bits of the v4 UUID
  *   traffic_source  1-bit dictionary code
  *   event_metadata  3-bit shape tag + fixed-width fields from closed dictionaries
 */
final class Encoder(src: File, dst: File, blockRows: Int = DEFAULT_BLOCK_ROWS):

  private val evDict = new ByteDict(EVENT_NAMES)
  private val tsDict = new ByteDict(TRAFFIC_SOURCES)
  private val kwDict = new ByteDict(SEARCH_KEYWORDS)
  private val pcDict = new ByteDict(PROMO_CODES)
  private val psDict = new ByteDict(PAYMENT_STATUSES)

  // ---- input buffering -------------------------------------------------
  private var inBuf = new Array[Byte](1 << 22) // buffer for reading 4 Mb
  private var inLen = 0
  private var inPos = 0
  private var inEof = false
  private var lineStart = 0
  private var lineEnd = 0
  private var in: InputStream = null

  private def refill(): Unit =
    if inPos > 0 then //перенос данных в начало, чтобы освободить место в конце буфера
      System.arraycopy(inBuf, inPos, inBuf, 0, inLen - inPos)
      inLen -= inPos
      inPos = 0
    if inLen == inBuf.length then //если прочитанные данные(байты) занимают весь массив, то увеличиваем его длину в 2 раза
      val nb = new Array[Byte](inBuf.length << 1)
      System.arraycopy(inBuf, 0, nb, 0, inLen)
      inBuf = nb
    val n = in.read(inBuf, inLen, inBuf.length - inLen) //читаем на свободное место с inLen до конца массива
    if n < 0 then inEof = true else inLen += n

  /** Advance to the next line; content is inBuf[lineStart, lineEnd) without '\n'. */
  private def nextLine(): Boolean =
    var scanned = inPos //начало откуда читать
    while true do
      var j = scanned
      while j < inLen && inBuf(j) != '\n' do j += 1 //ищем конец строки
      if j < inLen then
        lineStart = inPos; lineEnd = j; inPos = j + 1 // по индексам показываем начало и конец 1 строки
        return true
      if inEof then
        if inPos < inLen then
          lineStart = inPos; lineEnd = inLen; inPos = inLen
          return true
        else return false
      val keep = j - inPos //запомнили на сколько сдвинулись от начала
      refill() //довычитали блок
      scanned = inPos + keep // новый inPos, но показываем, где остановились в прошлый раз
    false

  // ---- per-block column buffers ---------------------------------------
  private val sidHi = new Array[Long](blockRows)
  private val sidMid = new Array[Long](blockRows)
  private val sidLo = new Array[Long](blockRows)
  private val sidOk = new Array[Boolean](blockRows)
  private val sidRaw = new Array[Array[Byte]](blockRows)
  private val evCode = new Array[Int](blockRows)
  private val evRaw = new Array[Array[Byte]](blockRows)
  private val tsMicros = new Array[Long](blockRows)
  private val tsOk = new Array[Boolean](blockRows)
  private val tsRaw = new Array[Array[Byte]](blockRows)
  private val eidHi = new Array[Long](blockRows)
  private val eidMid = new Array[Long](blockRows)
  private val eidLo = new Array[Long](blockRows)
  private val eidOk = new Array[Boolean](blockRows)
  private val eidRaw = new Array[Array[Byte]](blockRows)
  private val srcCode = new Array[Int](blockRows)
  private val srcRaw = new Array[Array[Byte]](blockRows)
  private val mdTag = new Array[Int](blockRows)
  private val mdA = new Array[Int](blockRows)
  private val mdB = new Array[Int](blockRows)
  private val mdC = new Array[Int](blockRows)
  private val mdRaw = new Array[Array[Byte]](blockRows)

  private val malformedIdx = ArrayBuffer.empty[Int]
  private val malformedRaw = ArrayBuffer.empty[Array[Byte]]

  private var nRows = 0            // well-formed rows buffered in this block
  private var nSlots = 0           // total row slots in this block (incl. malformed)
  private var sessionRuns = 0L

  private val wSid = new BitWriter(1 << 20)
  private val wEv = new BitWriter(1 << 18)
  private val wTs = new BitWriter(1 << 20)
  private val wEid = new BitWriter(1 << 22)
  private val wSrc = new BitWriter(1 << 16)
  private val wMd = new BitWriter(1 << 20)
  private val writers = Array(wSid, wEv, wTs, wEid, wSrc, wMd)
  private val colTotals = new Array[Long](6)

  // ---- field parsers ---------------------------------------------------
  private var scanPos = 0

  /** Parses a lowercase v4 UUID at b[off, off+36). Returns false if it does not match. */
  private def parseUuid(b: Array[Byte], off: Int, end: Int, slot: Int,
                        hi: Array[Long], mid: Array[Long], lo: Array[Long]): Boolean =
    if end - off != 36 then return false
    if b(off + 8) != '-' || b(off + 13) != '-' || b(off + 18) != '-' || b(off + 23) != '-' then return false
    var msb = 0L
    var lsb = 0L
    var i = 0
    var seen = 0
    while i < 36 do
      if i != 8 && i != 13 && i != 18 && i != 23 then
        val v = hexVal(b(off + i) & 0xFF)
        if v < 0 then return false
        if seen < 16 then msb = (msb << 4) | v else lsb = (lsb << 4) | v
        seen += 1
      i += 1
    if ((msb >>> 12) & 0xFL) != 4L then return false        // version must be 4
    if ((lsb >>> 62) & 0x3L) != 2L then return false        // variant must be 0b10
    hi(slot) = uuidPayloadHi(msb)
    mid(slot) = uuidPayloadMid(msb)
    lo(slot) = uuidPayloadLo(lsb)
    true

  /** Parses `YYYY-MM-DDTHH:MM:SS.ffffffZ` into microseconds since the epoch. */
  private def parseTimestamp(b: Array[Byte], off: Int, end: Int): Long =
    if end - off != 27 then return Long.MinValue
    if b(off + 4) != '-' || b(off + 7) != '-' || b(off + 10) != 'T' ||
       b(off + 13) != ':' || b(off + 16) != ':' || b(off + 19) != '.' || b(off + 26) != 'Z' then
      return Long.MinValue
    var i = 0
    while i < 27 do
      val c = b(off + i)
      if i != 4 && i != 7 && i != 10 && i != 13 && i != 16 && i != 19 && i != 26 && !isDigit(c) then
        return Long.MinValue
      i += 1
    def d(k: Int): Int = b(off + k) - '0'
    val year = d(0) * 1000 + d(1) * 100 + d(2) * 10 + d(3)
    val mon = d(5) * 10 + d(6)
    val day = d(8) * 10 + d(9)
    val hh = d(11) * 10 + d(12)
    val mm = d(14) * 10 + d(15)
    val ss = d(17) * 10 + d(18)
    val frac = d(20) * 100000 + d(21) * 10000 + d(22) * 1000 + d(23) * 100 + d(24) * 10 + d(25)
    if mon < 1 || mon > 12 || day < 1 || day > 31 || hh > 23 || mm > 59 || ss > 59 then return Long.MinValue
    val days = daysFromCivil(year, mon, day)
    (days * 86400L + hh * 3600L + mm * 60L + ss) * 1000000L + frac

  /** Reads digits at scanPos; -1 if none. Leaves scanPos after the last digit. */
  private def readInt(b: Array[Byte], end: Int): Long =
    var v = 0L
    var n = 0
    while scanPos < end && isDigit(b(scanPos)) do
      v = v * 10 + (b(scanPos) - '0')
      scanPos += 1
      n += 1
      if n > 18 then return -1L
    if n == 0 then -1L else v

  private def lit(b: Array[Byte], end: Int, s: Array[Byte]): Boolean =
    if end - scanPos < s.length then false
    else
      var i = 0
      while i < s.length do
        if b(scanPos + i) != s(i) then return false
        i += 1
      scanPos += s.length
      true

  private val L_PRODUCT = "{'product_id': ".getBytes(US_ASCII)
  private val L_QUANTITY = ", 'quantity': ".getBytes(US_ASCII)
  private val L_PRICE = ", 'item_price': ".getBytes(US_ASCII)
  private val L_SEARCH = "{'search_keywords': '".getBytes(US_ASCII)
  private val L_PAYMENT = "{'payment_status': '".getBytes(US_ASCII)
  private val L_PROMOC = "{'promo_code': '".getBytes(US_ASCII)
  private val L_PROMOA = "', 'promo_amount': ".getBytes(US_ASCII)
  private val L_CLOSE = "}".getBytes(US_ASCII)
  private val L_QCLOSE = "'}".getBytes(US_ASCII)

  /** Classifies the metadata field, filling mdTag/mdA/mdB/mdC for the slot. */
  private def parseMetadata(b: Array[Byte], off0: Int, end0: Int, slot: Int): Unit =
    var off = off0
    var end = end0
    if end - off >= 2 && b(off) == '"' && b(end - 1) == '"' then { off += 1; end -= 1 }
    if off == end then { mdTag(slot) = MD_EMPTY; return }
    scanPos = off
    if lit(b, end, L_PRODUCT) then
      val pid = readInt(b, end)
      if pid >= PID_MIN && pid < PID_MIN + (1L << PID_BITS) && lit(b, end, L_QUANTITY) then
        val qty = readInt(b, end)
        if qty >= 1 && qty - 1 < (1L << ((1 << QTY_LEN_BITS) - 1)) && lit(b, end, L_PRICE) then
          val price = readInt(b, end)
          if price >= PRICE_MIN && price < PRICE_MIN + (1L << PRICE_BITS) &&
             lit(b, end, L_CLOSE) && scanPos == end then
            mdTag(slot) = MD_PRODUCT
            mdA(slot) = (pid - PID_MIN).toInt
            mdB(slot) = (qty - 1).toInt
            mdC(slot) = (price - PRICE_MIN).toInt
            return
    else
      scanPos = off
      if lit(b, end, L_SEARCH) then
        val vs = scanPos
        val close = end - 2
        if close >= vs && b(close) == '\'' && b(close + 1) == '}' then
          val k = kwDict.lookup(b, vs, close)
          if k >= 0 then { mdTag(slot) = MD_SEARCH; mdA(slot) = k; return }
      else
        scanPos = off
        if lit(b, end, L_PAYMENT) then
          val vs = scanPos
          val close = end - 2
          if close >= vs && b(close) == '\'' && b(close + 1) == '}' then
            val k = psDict.lookup(b, vs, close)
            if k >= 0 then { mdTag(slot) = MD_PAYMENT; mdA(slot) = k; return }
        else
          scanPos = off
          if lit(b, end, L_PROMOC) then
            val vs = scanPos
            var p = vs
            while p < end && b(p) != '\'' do p += 1
            val k = pcDict.lookup(b, vs, p)
            if k >= 0 then
              scanPos = p
              if lit(b, end, L_PROMOA) then
                val amt = readInt(b, end)
                if amt >= PROMO_MIN && amt < PROMO_MIN + (1L << PROMO_BITS) &&
                   lit(b, end, L_CLOSE) && scanPos == end then
                  mdTag(slot) = MD_PROMO
                  mdA(slot) = k
                  mdB(slot) = (amt - PROMO_MIN).toInt
                  return
    mdTag(slot) = MD_RAW
    mdRaw(slot) = java.util.Arrays.copyOfRange(b, off0, end0)

  // ---- block flush -----------------------------------------------------
  private def encodeSessionColumn(): Unit =
    val w = wSid
    val exc = new ExcList
    // first pass: run boundaries
    val runStart = new Array[Int](nRows + 1)
    var runs = 0
    var i = 0
    while i < nRows do
      val isNew =
        if i == 0 then true
        else if sidOk(i) != sidOk(i - 1) then true
        else if sidOk(i) then
          sidHi(i) != sidHi(i - 1) || sidMid(i) != sidMid(i - 1) || sidLo(i) != sidLo(i - 1)
        else !java.util.Arrays.equals(sidRaw(i), sidRaw(i - 1))
      if isNew then { runStart(runs) = i; runs += 1 }
      i += 1
    runStart(runs) = nRows
    var r = 0
    while r < runs do
      if !sidOk(runStart(r)) then exc.add(r, sidRaw(runStart(r)), 0, sidRaw(runStart(r)).length)
      r += 1
    exc.writeTo(w)
    w.writeVarLong(runs)
    r = 0
    while r < runs do
      val s = runStart(r)
      if sidOk(s) then
        w.writeBits(sidHi(s), 48); w.writeBits(sidMid(s), 12); w.writeBits(sidLo(s), 62)
      else
        w.writeBits(0L, 48); w.writeBits(0L, 12); w.writeBits(0L, 62)
      w.writeVarBits((runStart(r + 1) - s).toLong, RUN_LEN_BITS)
      r += 1
    sessionRuns += runs

  private def encodeDictColumn(w: BitWriter, codes: Array[Int], raws: Array[Array[Byte]], width: Int): Unit =
    val exc = new ExcList
    var i = 0
    while i < nRows do
      if codes(i) < 0 then exc.add(i, raws(i), 0, raws(i).length)
      i += 1
    exc.writeTo(w)
    i = 0
    while i < nRows do
      w.writeBits(if codes(i) < 0 then 0L else codes(i).toLong, width)
      i += 1

  private def encodeTimeColumn(): Unit =
    val w = wTs
    val exc = new ExcList
    var i = 0
    while i < nRows do
      if !tsOk(i) then exc.add(i, tsRaw(i), 0, tsRaw(i).length)
      i += 1
    exc.writeTo(w)
    var prev = 0L
    var first = true
    i = 0
    while i < nRows do
      if tsOk(i) then
        val v = tsMicros(i)
        if first then
          w.writeVarLong(ZigZag.encode(v))
          first = false
        else
          val d = v - prev
          if d % 1000000L == 0L then
            w.writeBits(0L, 1); w.writeVarBitsEsc(ZigZag.encode(d / 1000000L), TS_LEN_BITS, TS_ESC_BITS)
          else
            w.writeBits(1L, 1); w.writeVarBitsEsc(ZigZag.encode(d), TS_LEN_BITS, TS_ESC_BITS)
        prev = v
      else if !first then { w.writeBits(0L, 1); w.writeVarBitsEsc(0L, TS_LEN_BITS, TS_ESC_BITS) }
      else { w.writeVarLong(ZigZag.encode(0L)); first = false }
      i += 1

  private def encodeEventIdColumn(): Unit =
    val w = wEid
    val exc = new ExcList
    var i = 0
    while i < nRows do
      if !eidOk(i) then exc.add(i, eidRaw(i), 0, eidRaw(i).length)
      i += 1
    exc.writeTo(w)
    i = 0
    while i < nRows do
      if eidOk(i) then
        w.writeBits(eidHi(i), 48); w.writeBits(eidMid(i), 12); w.writeBits(eidLo(i), 62)
      else
        w.writeBits(0L, 48); w.writeBits(0L, 12); w.writeBits(0L, 62)
      i += 1

  private def encodeMetadataColumn(): Unit =
    val w = wMd
    // validity bitmap: two thirds of the rows carry no metadata at all, so the
    // shape tag is only spent on the rows that actually have a value
    var i = 0
    while i < nRows do
      w.writeBits(if mdTag(i) == MD_EMPTY then 0L else 1L, 1)
      i += 1
    i = 0
    while i < nRows do
      val t = mdTag(i)
      if t != MD_EMPTY then
       w.writeBits(t.toLong, MD_TAG_BITS)
       t match
        case MD_PRODUCT =>
          w.writeBits(mdA(i).toLong, PID_BITS)
          w.writeVarBits(mdB(i).toLong, QTY_LEN_BITS)
          w.writeBits(mdC(i).toLong, PRICE_BITS)
        case MD_SEARCH => w.writeBits(mdA(i).toLong, kwDict.width)
        case MD_PAYMENT => w.writeBits(mdA(i).toLong, psDict.width)
        case MD_PROMO =>
          w.writeBits(mdA(i).toLong, pcDict.width)
          w.writeBits(mdB(i).toLong, PROMO_BITS)
        case _ =>
          val d = mdRaw(i)
          w.writeVarLong(d.length)
          w.writeBytes(d, 0, d.length)
      i += 1

  private def flushBlock(out: OutputStream): Unit =
    if nSlots == 0 then return
    var k = 0
    while k < 6 do { writers(k).reset(); k += 1 }
    encodeSessionColumn()
    encodeDictColumn(wEv, evCode, evRaw, evDict.width)
    encodeTimeColumn()
    encodeEventIdColumn()
    encodeDictColumn(wSrc, srcCode, srcRaw, tsDict.width)
    encodeMetadataColumn()

    Framing.writeVarLong(out, nSlots)
    Framing.writeVarLong(out, malformedIdx.length)
    var m = 0
    var prev = 0
    while m < malformedIdx.length do
      Framing.writeVarLong(out, malformedIdx(m) - prev)
      prev = malformedIdx(m)
      Framing.writeVarLong(out, malformedRaw(m).length)
      out.write(malformedRaw(m))
      m += 1
    k = 0
    while k < 6 do { Framing.writeVarLong(out, writers(k).byteLength); k += 1 }
    k = 0
    while k < 6 do
      val n = writers(k).byteLength
      out.write(writers(k).buffer, 0, n)
      colTotals(k) += n
      k += 1
    nRows = 0
    nSlots = 0
    malformedIdx.clear()
    malformedRaw.clear()

  // ---- main loop -------------------------------------------------------
  def run(): EncodeStats =
    val t0 = System.currentTimeMillis()
    in = new BufferedInputStream(new FileInputStream(src), 1 << 20)
    val out = new BufferedOutputStream(new FileOutputStream(dst), 1 << 20)
    var totalRows = 0L
    var malformed = 0L
    try
      if !nextLine() then throw new IOException("empty input file")
      val headerLine = java.util.Arrays.copyOfRange(inBuf, lineStart, lineEnd)

      out.write(MAGIC)
      out.write(VERSION)
      Framing.writeVarLong(out, headerLine.length)
      out.write(headerLine)
      Framing.writeVarLong(out, blockRows)
      Framing.writeDict(out, EVENT_NAMES)
      Framing.writeDict(out, TRAFFIC_SOURCES)
      Framing.writeDict(out, SEARCH_KEYWORDS)
      Framing.writeDict(out, PROMO_CODES)
      Framing.writeDict(out, PAYMENT_STATUSES)
      Framing.writeVarLong(out, PID_MIN); Framing.writeVarLong(out, PID_BITS)
      Framing.writeVarLong(out, PRICE_MIN); Framing.writeVarLong(out, PRICE_BITS)
      Framing.writeVarLong(out, PROMO_MIN); Framing.writeVarLong(out, PROMO_BITS)

      while nextLine() do
        val b = inBuf
        val s = lineStart
        val e = lineEnd
        // locate the first five commas; the sixth field is the rest of the line
        var c = 0
        var p = s
        val cpos = new Array[Int](5)
        while c < 5 && p < e do
          if b(p) == ',' then { cpos(c) = p; c += 1 }
          p += 1
        if c < 5 then
          malformedIdx += nSlots
          malformedRaw += java.util.Arrays.copyOfRange(b, s, e)
          malformed += 1
          nSlots += 1
        else
          val slot = nRows
          val okSid = parseUuid(b, s, cpos(0), slot, sidHi, sidMid, sidLo)
          sidOk(slot) = okSid
          if !okSid then sidRaw(slot) = java.util.Arrays.copyOfRange(b, s, cpos(0))
          val ec = evDict.lookup(b, cpos(0) + 1, cpos(1))
          evCode(slot) = ec
          if ec < 0 then evRaw(slot) = java.util.Arrays.copyOfRange(b, cpos(0) + 1, cpos(1))
          val tv = parseTimestamp(b, cpos(1) + 1, cpos(2))
          tsOk(slot) = tv != Long.MinValue
          if tv != Long.MinValue then tsMicros(slot) = tv
          else tsRaw(slot) = java.util.Arrays.copyOfRange(b, cpos(1) + 1, cpos(2))
          val okEid = parseUuid(b, cpos(2) + 1, cpos(3), slot, eidHi, eidMid, eidLo)
          eidOk(slot) = okEid
          if !okEid then eidRaw(slot) = java.util.Arrays.copyOfRange(b, cpos(2) + 1, cpos(3))
          val sc = tsDict.lookup(b, cpos(3) + 1, cpos(4))
          srcCode(slot) = sc
          if sc < 0 then srcRaw(slot) = java.util.Arrays.copyOfRange(b, cpos(3) + 1, cpos(4))
          parseMetadata(b, cpos(4) + 1, e, slot)
          nRows += 1
          nSlots += 1
        totalRows += 1
        if nSlots == blockRows then flushBlock(out)
      flushBlock(out)
      Framing.writeVarLong(out, 0L)                  // terminator block
      Framing.writeVarLong(out, totalRows)
      out.write(if endsWithNewline(src) then 1 else 0)
    finally
      out.close()
      in.close()
    EncodeStats(totalRows, sessionRuns, malformed, src.length(), dst.length(),
                colTotals.clone(), System.currentTimeMillis() - t0)

  private def endsWithNewline(f: File): Boolean =
    val raf = new RandomAccessFile(f, "r")
    try
      if raf.length() == 0 then false
      else { raf.seek(raf.length() - 1); raf.read() == '\n' }
    finally raf.close()
end Encoder

/** File-level (byte-aligned) framing helpers. */
object Framing:
  def writeVarLong(out: OutputStream, v0: Long): Unit =
    var v = v0
    while (v & ~0x7FL) != 0L do
      out.write(((v & 0x7FL) | 0x80L).toInt)
      v >>>= 7
    out.write(v.toInt)

  def readVarLong(in: InputStream): Long =
    var shift = 0
    var r = 0L
    var more = true
    while more do
      val b = in.read()
      if b < 0 then throw new EOFException("truncated varint")
      r |= (b & 0x7FL) << shift
      shift += 7
      more = (b & 0x80) != 0
    r

  def writeDict(out: OutputStream, values: Array[String]): Unit =
    writeVarLong(out, values.length)
    for v <- values do
      val b = v.getBytes(java.nio.charset.StandardCharsets.US_ASCII)
      writeVarLong(out, b.length)
      out.write(b)

  def readDict(in: InputStream): Array[String] =
    val n = readVarLong(in).toInt
    Array.fill(n) {
      val len = readVarLong(in).toInt
      val b = new Array[Byte](len)
      var got = 0
      while got < len do
        val r = in.read(b, got, len - got)
        if r < 0 then throw new EOFException("truncated dictionary")
        got += r
      new String(b, java.nio.charset.StandardCharsets.US_ASCII)
    }
