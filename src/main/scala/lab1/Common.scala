package lab1

import java.nio.charset.StandardCharsets.US_ASCII
import scala.collection.mutable.ArrayBuffer

/** Byte-array dictionary with (length, first byte) pre-filtering. */
final class ByteDict(val values: Array[String]):
  private val raw: Array[Array[Byte]] = values.map(_.getBytes(US_ASCII))
  val width: Int = Schema.widthFor(values.length)

  def lookup(b: Array[Byte], off: Int, end: Int): Int =
    val n = end - off
    var i = 0
    while i < raw.length do
      val r = raw(i)
      if r.length == n && r(0) == b(off) then
        var j = 1
        while j < n && r(j) == b(off + j) do j += 1
        if j == n then return i
      i += 1
    -1

  def bytesOf(i: Int): Array[Byte] = raw(i)
end ByteDict

/** Per-block, per-column list of values that did not fit the fast path.
  * Keeps unusual values local to their own column stream. */
final class ExcList:
  private val idx = ArrayBuffer.empty[Int]
  private val data = ArrayBuffer.empty[Array[Byte]]

  def add(i: Int, b: Array[Byte], off: Int, len: Int): Unit =
    idx += i
    data += java.util.Arrays.copyOfRange(b, off, off + len)

  def isEmpty: Boolean = idx.isEmpty
  def clear(): Unit = { idx.clear(); data.clear() }

  def writeTo(w: BitWriter): Unit =
    w.writeVarLong(idx.length)
    var k = 0
    var prev = 0
    while k < idx.length do
      w.writeVarLong(idx(k) - prev)
      prev = idx(k)
      val d = data(k)
      w.writeVarLong(d.length)
      w.writeBytes(d, 0, d.length)
      k += 1
end ExcList

object ExcList:
  /** Reads an exception list; returns (indices, payloads). */
  def read(r: BitReader): (Array[Int], Array[Array[Byte]]) =
    val n = r.readVarLong().toInt
    val ii = new Array[Int](n)
    val dd = new Array[Array[Byte]](n)
    var k = 0
    var prev = 0
    while k < n do
      prev += r.readVarLong().toInt
      ii(k) = prev
      dd(k) = r.readBytes(r.readVarLong().toInt)
      k += 1
    (ii, dd)
