package lab1

import java.io._
import java.nio.charset.StandardCharsets.US_ASCII
import Schema._

final case class DecodeStats(rows: Long, srcBytes: Long, dstBytes: Long, millis: Long)

/** Reconstructs the original CSV byte-for-byte from the binary format. */
final class Decoder(src: File, dst: File):

  private var evNames: Array[Array[Byte]] = null
  private var trafficSrc: Array[Array[Byte]] = null
  private var keywords: Array[Array[Byte]] = null
  private var promoCodes: Array[Array[Byte]] = null
  private var payStatus: Array[Array[Byte]] = null
  private var kwQuoted: Array[Boolean] = null
  private var psQuoted: Array[Boolean] = null
  private var evW = 0; private var srcW = 0; private var kwW = 0
  private var pcW = 0; private var psW = 0
  private var pidMin = 0L; private var pidBits = 0
  private var priceMin = 0L; private var priceBits = 0
  private var promoMin = 0L; private var promoBits = 0

  private var out: OutputStream = null
  private var ob = new Array[Byte](1 << 22)
  private var op = 0

  private def flushOut(): Unit = { out.write(ob, 0, op); op = 0 }
  private inline def room(n: Int): Unit = if op + n > ob.length then flushOut()

  private val hexChars = "0123456789abcdef".getBytes(US_ASCII)

  private def putHex(v: Long, n: Int): Unit =
    var i = n - 1
    while i >= 0 do
      ob(op + i) = hexChars(((v >>> (4 * (n - 1 - i))) & 0xFL).toInt)
      i -= 1
    op += n

  private def putUuid(hi: Long, mid: Long, lo: Long): Unit =
    val msb = uuidMsb(hi, mid)
    val lsb = uuidLsb(lo)
    putHex(msb >>> 32, 8); ob(op) = '-'; op += 1
    putHex((msb >>> 16) & 0xFFFFL, 4); ob(op) = '-'; op += 1
    putHex(msb & 0xFFFFL, 4); ob(op) = '-'; op += 1
    putHex((lsb >>> 48) & 0xFFFFL, 4); ob(op) = '-'; op += 1
    putHex(lsb & 0xFFFFFFFFFFFFL, 12)

  private def putFixed(v: Int, n: Int): Unit =
    var x = v
    var i = n - 1
    while i >= 0 do { ob(op + i) = ('0' + (x % 10)).toByte; x /= 10; i -= 1 }
    op += n

  private def putUInt(v0: Long): Unit =
    if v0 == 0 then { ob(op) = '0'; op += 1 }
    else
      var v = v0
      var n = 0
      var t = v
      while t > 0 do { n += 1; t /= 10 }
      var i = n - 1
      while i >= 0 do { ob(op + i) = ('0' + (v % 10)).toByte; v /= 10; i -= 1 }
      op += n

  private def putTimestamp(micros: Long): Unit =
    val secs = Math.floorDiv(micros, 1000000L)
    val frac = Math.floorMod(micros, 1000000L).toInt
    val days = Math.floorDiv(secs, 86400L)
    val sod = Math.floorMod(secs, 86400L).toInt
    val ymd = civilFromDays(days)
    putFixed((ymd / 10000L).toInt, 4); ob(op) = '-'; op += 1
    putFixed(((ymd / 100L) % 100L).toInt, 2); ob(op) = '-'; op += 1
    putFixed((ymd % 100L).toInt, 2); ob(op) = 'T'; op += 1
    putFixed(sod / 3600, 2); ob(op) = ':'; op += 1
    putFixed((sod / 60) % 60, 2); ob(op) = ':'; op += 1
    putFixed(sod % 60, 2); ob(op) = '.'; op += 1
    putFixed(frac, 6); ob(op) = 'Z'; op += 1

  private def putBytes(b: Array[Byte]): Unit =
    System.arraycopy(b, 0, ob, op, b.length); op += b.length

  private def toBytes(a: Array[String]): Array[Array[Byte]] = a.map(_.getBytes(US_ASCII))

  private def readFully(in: InputStream, n: Int): Array[Byte] =
    val b = new Array[Byte](n)
    var got = 0
    while got < n do
      val r = in.read(b, got, n - got)
      if r < 0 then throw new EOFException("truncated block")
      got += r
    b

  /** Expands one column's exception list into a per-row override array
    * (null when the block has none, which is the normal case). */
  private def overrides(r: BitReader, nRows: Int): Array[Array[Byte]] =
    val (ii, dd) = ExcList.read(r)
    if ii.isEmpty then null
    else
      val a = new Array[Array[Byte]](nRows)
      var k = 0
      while k < ii.length do { a(ii(k)) = dd(k); k += 1 }
      a

  def run(): DecodeStats =
    val t0 = System.currentTimeMillis()
    val in = new BufferedInputStream(new FileInputStream(src), 1 << 20)
    out = new BufferedOutputStream(new FileOutputStream(dst), 1 << 20)
    var rows = 0L
    try
      val magic = readFully(in, MAGIC.length)
      if !java.util.Arrays.equals(magic, MAGIC) then throw new IOException("bad magic")
      val ver = in.read()
      if ver != VERSION then throw new IOException(s"unsupported version $ver")
      val headerLine = readFully(in, Framing.readVarLong(in).toInt)
      val blockRows = Framing.readVarLong(in).toInt
      evNames = toBytes(Framing.readDict(in)); evW = widthFor(evNames.length)
      trafficSrc = toBytes(Framing.readDict(in)); srcW = widthFor(trafficSrc.length)
      val kwStr = Framing.readDict(in); keywords = toBytes(kwStr); kwW = widthFor(keywords.length)
      kwQuoted = kwStr.map(_.contains(','))
      promoCodes = toBytes(Framing.readDict(in)); pcW = widthFor(promoCodes.length)
      val psStr = Framing.readDict(in); payStatus = toBytes(psStr); psW = widthFor(payStatus.length)
      psQuoted = psStr.map(_.contains(','))
      pidMin = Framing.readVarLong(in); pidBits = Framing.readVarLong(in).toInt
      priceMin = Framing.readVarLong(in); priceBits = Framing.readVarLong(in).toInt
      promoMin = Framing.readVarLong(in); promoBits = Framing.readVarLong(in).toInt

      room(headerLine.length + 1)
      putBytes(headerLine); ob(op) = '\n'; op += 1

      // reusable row buffers
      var cap = blockRows
      var sHi = new Array[Long](cap); var sMid = new Array[Long](cap); var sLo = new Array[Long](cap)
      var tsv = new Array[Long](cap)
      var eHi = new Array[Long](cap); var eMid = new Array[Long](cap); var eLo = new Array[Long](cap)
      var evc = new Array[Int](cap); var svc = new Array[Int](cap)
      var mTag = new Array[Int](cap); var mA = new Array[Int](cap)
      var mB = new Array[Int](cap); var mC = new Array[Int](cap)
      var mRaw = new Array[Array[Byte]](cap)

      var more = true
      while more do
        val nSlots = Framing.readVarLong(in).toInt
        if nSlots == 0 then more = false
        else
          val nMal = Framing.readVarLong(in).toInt
          val malIdx = new Array[Int](nMal)
          val malRaw = new Array[Array[Byte]](nMal)
          var m = 0
          var prevIdx = 0
          while m < nMal do
            prevIdx += Framing.readVarLong(in).toInt
            malIdx(m) = prevIdx
            malRaw(m) = readFully(in, Framing.readVarLong(in).toInt)
            m += 1
          val nRows = nSlots - nMal
          if nRows > cap then
            cap = nRows
            sHi = new Array[Long](cap); sMid = new Array[Long](cap); sLo = new Array[Long](cap)
            tsv = new Array[Long](cap)
            eHi = new Array[Long](cap); eMid = new Array[Long](cap); eLo = new Array[Long](cap)
            evc = new Array[Int](cap); svc = new Array[Int](cap)
            mTag = new Array[Int](cap); mA = new Array[Int](cap)
            mB = new Array[Int](cap); mC = new Array[Int](cap)
            mRaw = new Array[Array[Byte]](cap)
          val lens = new Array[Int](6)
          var k = 0
          while k < 6 do { lens(k) = Framing.readVarLong(in).toInt; k += 1 }
          val cols = new Array[Array[Byte]](6)
          k = 0
          while k < 6 do { cols(k) = readFully(in, lens(k)); k += 1 }

          // --- session_id: run-length expansion
          val rSid = new BitReader(cols(0), 0, lens(0))
          val (sExcIdx, sExcData) = ExcList.read(rSid)
          val nRuns = rSid.readVarLong().toInt
          var sidOv: Array[Array[Byte]] = null
          if sExcIdx.nonEmpty then sidOv = new Array[Array[Byte]](nRows)
          var row = 0
          var r = 0
          var se = 0
          while r < nRuns do
            val hi = rSid.readBits(48); val mid = rSid.readBits(12); val lo = rSid.readBits(62)
            val len = rSid.readVarBits(RUN_LEN_BITS).toInt
            val isExc = se < sExcIdx.length && sExcIdx(se) == r
            var j = 0
            while j < len do
              sHi(row) = hi; sMid(row) = mid; sLo(row) = lo
              if isExc then sidOv(row) = sExcData(se)
              row += 1; j += 1
            if isExc then se += 1
            r += 1

          // --- event_name
          val rEv = new BitReader(cols(1), 0, lens(1))
          val evOv = overrides(rEv, nRows)
          var i = 0
          while i < nRows do { evc(i) = rEv.readBits(evW).toInt; i += 1 }

          // --- event_time
          val rTs = new BitReader(cols(2), 0, lens(2))
          val tsOv = overrides(rTs, nRows)
          var prev = 0L
          i = 0
          while i < nRows do
            if i == 0 then prev = ZigZag.decode(rTs.readVarLong())
            else
              val mode = rTs.readBits(1)
              val d = ZigZag.decode(rTs.readVarBitsEsc(TS_LEN_BITS, TS_ESC_BITS))
              prev = prev + (if mode == 0L then d * 1000000L else d)
            tsv(i) = prev
            i += 1

          // --- event_id
          val rEid = new BitReader(cols(3), 0, lens(3))
          val eidOv = overrides(rEid, nRows)
          i = 0
          while i < nRows do
            eHi(i) = rEid.readBits(48); eMid(i) = rEid.readBits(12); eLo(i) = rEid.readBits(62)
            i += 1

          // --- traffic_source
          val rSrc = new BitReader(cols(4), 0, lens(4))
          val srcOv = overrides(rSrc, nRows)
          i = 0
          while i < nRows do { svc(i) = rSrc.readBits(srcW).toInt; i += 1 }

          // --- event_metadata
          val rMd = new BitReader(cols(5), 0, lens(5))
          val present = new Array[Boolean](nRows)
          i = 0
          while i < nRows do { present(i) = rMd.readBits(1) != 0L; i += 1 }
          i = 0
          while i < nRows do
            if !present(i) then mTag(i) = MD_EMPTY
            else
             val t = rMd.readBits(MD_TAG_BITS).toInt
             mTag(i) = t
             t match
              case MD_PRODUCT =>
                mA(i) = rMd.readBits(pidBits).toInt
                mB(i) = rMd.readVarBits(QTY_LEN_BITS).toInt
                mC(i) = rMd.readBits(priceBits).toInt
              case MD_SEARCH => mA(i) = rMd.readBits(kwW).toInt
              case MD_PAYMENT => mA(i) = rMd.readBits(psW).toInt
              case MD_PROMO =>
                mA(i) = rMd.readBits(pcW).toInt
                mB(i) = rMd.readBits(promoBits).toInt
              case _ => mRaw(i) = rMd.readBytes(rMd.readVarLong().toInt)
            i += 1

          // --- emit rows in slot order
          var slot = 0
          var mi = 0
          var ri = 0
          while slot < nSlots do
            if mi < nMal && malIdx(mi) == slot then
              room(malRaw(mi).length + 1)
              if malRaw(mi).length + 1 > ob.length then
                out.write(malRaw(mi)); out.write('\n')
              else { putBytes(malRaw(mi)); ob(op) = '\n'; op += 1 }
              mi += 1
            else
              room(320)
              if sidOv != null && sidOv(ri) != null then putBytes(sidOv(ri))
              else putUuid(sHi(ri), sMid(ri), sLo(ri))
              ob(op) = ','; op += 1
              if evOv != null && evOv(ri) != null then putBytes(evOv(ri)) else putBytes(evNames(evc(ri)))
              ob(op) = ','; op += 1
              if tsOv != null && tsOv(ri) != null then putBytes(tsOv(ri)) else putTimestamp(tsv(ri))
              ob(op) = ','; op += 1
              if eidOv != null && eidOv(ri) != null then putBytes(eidOv(ri))
              else putUuid(eHi(ri), eMid(ri), eLo(ri))
              ob(op) = ','; op += 1
              if srcOv != null && srcOv(ri) != null then putBytes(srcOv(ri))
              else putBytes(trafficSrc(svc(ri)))
              ob(op) = ','; op += 1
              mTag(ri) match
                case MD_EMPTY =>
                case MD_PRODUCT =>
                  ob(op) = '"'; op += 1
                  putBytes(L_PRODUCT); putUInt(pidMin + mA(ri))
                  putBytes(L_QUANTITY); putUInt(mB(ri) + 1L)
                  putBytes(L_PRICE); putUInt(priceMin + mC(ri))
                  ob(op) = '}'; op += 1; ob(op) = '"'; op += 1
                case MD_SEARCH =>
                  val q = kwQuoted(mA(ri))
                  if q then { ob(op) = '"'; op += 1 }
                  putBytes(L_SEARCH); putBytes(keywords(mA(ri)))
                  ob(op) = '\''; op += 1; ob(op) = '}'; op += 1
                  if q then { ob(op) = '"'; op += 1 }
                case MD_PAYMENT =>
                  val q = psQuoted(mA(ri))
                  if q then { ob(op) = '"'; op += 1 }
                  putBytes(L_PAYMENT); putBytes(payStatus(mA(ri)))
                  ob(op) = '\''; op += 1; ob(op) = '}'; op += 1
                  if q then { ob(op) = '"'; op += 1 }
                case MD_PROMO =>
                  ob(op) = '"'; op += 1
                  putBytes(L_PROMOC); putBytes(promoCodes(mA(ri)))
                  putBytes(L_PROMOA); putUInt(promoMin + mB(ri))
                  ob(op) = '}'; op += 1; ob(op) = '"'; op += 1
                case _ =>
                  val d = mRaw(ri)
                  room(d.length + 2)
                  if d.length + 2 > ob.length then out.write(d) else putBytes(d)
              ob(op) = '\n'; op += 1
              ri += 1
            slot += 1
            rows += 1
      // trailing-newline flag
      val total = Framing.readVarLong(in)
      val endsNl = in.read() == 1
      if !endsNl && op > 0 && ob(op - 1) == '\n' then op -= 1
      flushOut()
      if rows != total then throw new IOException(s"row count mismatch: $rows vs $total")
    finally
      out.close()
      in.close()
    DecodeStats(rows, src.length(), dst.length(), System.currentTimeMillis() - t0)

  private val L_PRODUCT = "{'product_id': ".getBytes(US_ASCII)
  private val L_QUANTITY = ", 'quantity': ".getBytes(US_ASCII)
  private val L_PRICE = ", 'item_price': ".getBytes(US_ASCII)
  private val L_SEARCH = "{'search_keywords': '".getBytes(US_ASCII)
  private val L_PAYMENT = "{'payment_status': '".getBytes(US_ASCII)
  private val L_PROMOC = "{'promo_code': '".getBytes(US_ASCII)
  private val L_PROMOA = "', 'promo_amount': ".getBytes(US_ASCII)
end Decoder
