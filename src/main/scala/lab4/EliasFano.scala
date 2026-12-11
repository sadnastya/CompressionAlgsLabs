package lab4

import java.io.{DataInputStream, DataOutputStream}

/** A sorted sequence of non-negative integers encoded with Elias–Fano.
  *
  * The low bits are packed together. The high bits are represented by a unary
  * bit vector; selectOne finds the high part of the i-th value.
  */
final class EliasFanoSequence private (
    val length: Int,
    private val lowBitCount: Int,
    private val highWords: Array[Long],
    private val lowWords: Array[Long]):

  def apply(index: Int): Int =
    if index < 0 || index >= length then
      throw new IndexOutOfBoundsException(index.toString)
    val high = selectOne(index) - index
    val low = readLowBits(index)
    ((high.toLong << lowBitCount) | low).toInt

  def toArray: Array[Int] =
    val result = new Array[Int](length)
    var i = 0
    while i < length do
      result(i) = apply(i)
      i += 1
    result

  /** Binary search without decoding the rest of the posting list. */
  def contains(value: Int): Boolean =
    var left = 0
    var right = length - 1
    while left <= right do
      val middle = (left + right) >>> 1
      val current = apply(middle)
      if current == value then return true
      if current < value then left = middle + 1
      else right = middle - 1
    false

  private def selectOne(rank: Int): Int =
    var remaining = rank
    var wordIndex = 0
    while wordIndex < highWords.length do
      val word = highWords(wordIndex)
      val ones = java.lang.Long.bitCount(word)
      if remaining >= ones then
        remaining -= ones
        wordIndex += 1
      else
        var bit = 0
        while bit < 64 do
          if ((word & (1L << bit)) != 0L) then
            if remaining == 0 then return wordIndex * 64 + bit
            remaining -= 1
          bit += 1
    throw new IllegalStateException("Invalid Elias-Fano high bit vector")

  private def readLowBits(index: Int): Long =
    if lowBitCount == 0 then return 0L
    val firstBit = index.toLong * lowBitCount
    val wordIndex = (firstBit >>> 6).toInt
    val offset = (firstBit & 63L).toInt
    val mask = (1L << lowBitCount) - 1L
    var value = lowWords(wordIndex) >>> offset
    if offset + lowBitCount > 64 then
      value |= lowWords(wordIndex + 1) << (64 - offset)
    value & mask

  def write(out: DataOutputStream): Unit =
    out.writeInt(length)
    out.writeInt(lowBitCount)
    out.writeInt(highWords.length)
    for word <- highWords do out.writeLong(word)
    out.writeInt(lowWords.length)
    for word <- lowWords do out.writeLong(word)

object EliasFanoSequence:
  def fromSorted(values: Array[Int]): EliasFanoSequence =
    val n = values.length
    if n == 0 then return new EliasFanoSequence(0, 0, Array.empty, Array.empty)

    var i = 0
    while i < n do
      if values(i) < 0 then throw new IllegalArgumentException("Values must be non-negative")
      if i > 0 && values(i) <= values(i - 1) then
        throw new IllegalArgumentException("Values must be strictly increasing")
      i += 1

    val universe = values(n - 1) + 1
    val lowBitCount = math.max(0, 31 - Integer.numberOfLeadingZeros(universe / n))
    val lowMask = if lowBitCount == 0 then 0L else (1L << lowBitCount) - 1L
    val lastHighPosition = (values(n - 1) >>> lowBitCount) + n - 1
    val highWords = new Array[Long]((lastHighPosition + 64) / 64)
    val lowWords = new Array[Long](((n.toLong * lowBitCount + 63L) / 64L).toInt)

    i = 0
    while i < n do
      val highPosition = (values(i) >>> lowBitCount) + i
      highWords(highPosition >>> 6) |= 1L << (highPosition & 63)

      if lowBitCount > 0 then
        val firstBit = i.toLong * lowBitCount
        val wordIndex = (firstBit >>> 6).toInt
        val offset = (firstBit & 63L).toInt
        val low = values(i).toLong & lowMask
        lowWords(wordIndex) |= low << offset
        if offset + lowBitCount > 64 then
          lowWords(wordIndex + 1) |= low >>> (64 - offset)
      i += 1

    new EliasFanoSequence(n, lowBitCount, highWords, lowWords)

  def read(in: DataInputStream): EliasFanoSequence =
    val length = in.readInt()
    val lowBitCount = in.readInt()
    val highWords = new Array[Long](in.readInt())
    var i = 0
    while i < highWords.length do
      highWords(i) = in.readLong()
      i += 1
    val lowWords = new Array[Long](in.readInt())
    i = 0
    while i < lowWords.length do
      lowWords(i) = in.readLong()
      i += 1
    new EliasFanoSequence(length, lowBitCount, highWords, lowWords)
