package lab1

/** Bit-level output over a growable byte array. Big-endian bit order:
  * the first bit written ends up in the MSB of byte 0. */
final class BitWriter(initialCapacity: Int = 1 << 16):
  private var buf: Array[Byte] = new Array[Byte](math.max(64, initialCapacity))
  private var len: Int = 0
  private var acc: Long = 0L
  private var accBits: Int = 0

  private def ensure(extra: Int): Unit =
    if len + extra > buf.length then
      var n = buf.length << 1
      while n < len + extra do n <<= 1
      val nb = new Array[Byte](n)
      System.arraycopy(buf, 0, nb, 0, len)
      buf = nb

  /** Write the low `n` bits of `v` (n in 0..64). */
  def writeBits(v: Long, n: Int): Unit =
    if n > 0 then
      if n > 32 then
        writeBits(v >>> 32, n - 32)
        writeBits(v & 0xFFFFFFFFL, 32)
      else
        val mask = if n == 32 then 0xFFFFFFFFL else (1L << n) - 1
        acc = (acc << n) | (v & mask)
        accBits += n
        ensure(accBits >>> 3)
        while accBits >= 8 do
          accBits -= 8
          buf(len) = ((acc >>> accBits) & 0xFF).toByte
          len += 1

  /** Variable-width integer: `lenBits` for the bit-length, then the mantissa
    * with the implicit leading 1 removed. Cost = lenBits + max(0, bitlen-1). */
  def writeVarBits(v: Long, lenBits: Int): Unit =
    val b = 64 - java.lang.Long.numberOfLeadingZeros(v)
    if b >= (1 << lenBits) then
      throw new IllegalArgumentException(s"value $v needs $b bits, field holds ${(1 << lenBits) - 1}")
    writeBits(b.toLong, lenBits)
    if b > 1 then writeBits(v, b - 1)

  /** As writeVarBits, but the length field reserves its top code as an escape
    * that is followed by `escBits` more bits. Lets a narrow length field cover
    * the common range while still representing the rare long tail. */
  def writeVarBitsEsc(v: Long, lenBits: Int, escBits: Int): Unit =
    val b = 64 - java.lang.Long.numberOfLeadingZeros(v)
    val esc = (1 << lenBits) - 1
    if b < esc then writeBits(b.toLong, lenBits)
    else
      writeBits(esc.toLong, lenBits)
      writeBits((b - esc).toLong, escBits)
    if b > 1 then writeBits(v, b - 1)

  /** LEB128-style varint, written as 8-bit groups (need not be byte-aligned). */
  def writeVarLong(v0: Long): Unit =
    var v = v0
    while (v & ~0x7FL) != 0L do
      writeBits((v & 0x7FL) | 0x80L, 8)
      v >>>= 7
    writeBits(v, 8)

  def writeBytes(a: Array[Byte], off: Int, n: Int): Unit =
    var i = 0
    while i < n do
      writeBits((a(off + i) & 0xFF).toLong, 8)
      i += 1

  /** Pad with zero bits up to the next byte boundary. */
  def align(): Unit = if accBits > 0 then writeBits(0L, 8 - accBits)

  def bitLength: Long = len.toLong * 8 + accBits
  def byteLength: Int = { align(); len }
  def buffer: Array[Byte] = buf
  def reset(): Unit = { len = 0; acc = 0L; accBits = 0 }
end BitWriter

/** Bit-level input, mirror of BitWriter. */
final class BitReader(private val buf: Array[Byte], off: Int, limit: Int):
  private var pos = off
  private var acc = 0L
  private var accBits = 0

  def readBits(n: Int): Long =
    if n <= 0 then 0L
    else if n > 32 then
      val hi = readBits(n - 32)
      val lo = readBits(32)
      (hi << 32) | lo
    else
      while accBits < n do
        val b = if pos < limit then (buf(pos) & 0xFF).toLong else 0L
        pos += 1
        acc = (acc << 8) | b
        accBits += 8
      accBits -= n
      val mask = if n == 32 then 0xFFFFFFFFL else (1L << n) - 1
      (acc >>> accBits) & mask

  def readVarBits(lenBits: Int): Long =
    val b = readBits(lenBits).toInt
    if b == 0 then 0L
    else if b == 1 then 1L
    else (1L << (b - 1)) | readBits(b - 1)

  def readVarBitsEsc(lenBits: Int, escBits: Int): Long =
    var b = readBits(lenBits).toInt
    val esc = (1 << lenBits) - 1
    if b == esc then b = esc + readBits(escBits).toInt
    if b == 0 then 0L
    else if b == 1 then 1L
    else (1L << (b - 1)) | readBits(b - 1)

  def readVarLong(): Long =
    var shift = 0
    var r = 0L
    var more = true
    while more do
      val b = readBits(8)
      r |= (b & 0x7FL) << shift
      shift += 7
      more = (b & 0x80L) != 0L
    r

  def readBytes(n: Int): Array[Byte] =
    val a = new Array[Byte](n)
    var i = 0
    while i < n do
      a(i) = readBits(8).toByte
      i += 1
    a

  def align(): Unit = if accBits > 0 then { accBits = 0; acc = 0L }
end BitReader

object ZigZag:
  inline def encode(v: Long): Long = (v << 1) ^ (v >> 63)
  inline def decode(u: Long): Long = (u >>> 1) ^ -(u & 1L)
