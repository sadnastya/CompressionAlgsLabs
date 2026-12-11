package lab4

import java.io.*
import java.nio.charset.StandardCharsets.UTF_8
import java.util.zip.{GZIPInputStream, GZIPOutputStream}
import scala.collection.mutable

final class CompactInvertedIndex(
    val documentCount: Int,
    private val terms: Array[String],
    private val postings: Array[EliasFanoSequence]):

  /** Only the matching compressed posting list is decoded. */
  def search(term: String): Array[Int] =
    val position = findTerm(term)
    if position < 0 then Array.emptyIntArray else postings(position).toArray

  def contains(term: String, rowId: Int): Boolean =
    val position = findTerm(term)
    position >= 0 && postings(position).contains(rowId)

  private def findTerm(term: String): Int =
    var left = 0
    var right = terms.length - 1
    while left <= right do
      val middle = (left + right) >>> 1
      val comparison = terms(middle).compareTo(term)
      if comparison == 0 then return middle
      if comparison < 0 then left = middle + 1
      else right = middle - 1
    -1

  def save(file: File): Unit =
    val out = new DataOutputStream(new BufferedOutputStream(new FileOutputStream(file)))
    try
      out.writeBytes(CompactInvertedIndex.MAGIC)
      out.writeInt(documentCount)
      out.writeInt(terms.length)
      var i = 0
      while i < terms.length do
        val bytes = terms(i).getBytes(UTF_8)
        out.writeInt(bytes.length)
        out.write(bytes)
        postings(i).write(out)
        i += 1
    finally out.close()

object CompactInvertedIndex:
  private val MAGIC = "EFIDX1"

  def build(rows: Array[IndexedRow]): CompactInvertedIndex =
    val data = IndexData.collect(rows)
    val postings = new Array[EliasFanoSequence](data.terms.length)
    var i = 0
    while i < postings.length do
      postings(i) = EliasFanoSequence.fromSorted(data.lists(i))
      i += 1
    new CompactInvertedIndex(rows.length, data.terms, postings)

  def load(file: File): CompactInvertedIndex =
    val in = new DataInputStream(new BufferedInputStream(new FileInputStream(file)))
    try
      val magic = new Array[Byte](MAGIC.length)
      in.readFully(magic)
      if new String(magic, UTF_8) != MAGIC then
        throw new IOException("Not a Lab 4 Elias-Fano index")
      val documentCount = in.readInt()
      val terms = new Array[String](in.readInt())
      val postings = new Array[EliasFanoSequence](terms.length)
      var i = 0
      while i < terms.length do
        val bytes = new Array[Byte](in.readInt())
        in.readFully(bytes)
        terms(i) = new String(bytes, UTF_8)
        postings(i) = EliasFanoSequence.read(in)
        i += 1
      new CompactInvertedIndex(documentCount, terms, postings)
    finally in.close()

/** Conventional integer posting lists, serialized as one GZIP stream. */
object GzipBaseline:
  private val MAGIC = "RAWIDX"

  def write(rows: Array[IndexedRow], file: File, compressed: Boolean): Unit =
    val data = IndexData.collect(rows)
    val fileOut = new BufferedOutputStream(new FileOutputStream(file))
    val stream = if compressed then new GZIPOutputStream(fileOut) else fileOut
    val out = new DataOutputStream(stream)
    try
      out.writeBytes(MAGIC)
      out.writeInt(rows.length)
      out.writeInt(data.terms.length)
      var i = 0
      while i < data.terms.length do
        val bytes = data.terms(i).getBytes(UTF_8)
        out.writeInt(bytes.length)
        out.write(bytes)
        out.writeInt(data.lists(i).length)
        for rowId <- data.lists(i) do out.writeInt(rowId)
        i += 1
    finally out.close()

  /** This models a disk-based compressed index: every query reads and
    * decompresses the complete index before looking up the term.
    */
  def search(file: File, term: String): Array[Int] =
    val index = load(file, compressed = true)
    index.getOrElse(term, Array.emptyIntArray)

  def load(file: File, compressed: Boolean): Map[String, Array[Int]] =
    val fileIn = new BufferedInputStream(new FileInputStream(file))
    val stream = if compressed then new GZIPInputStream(fileIn) else fileIn
    val in = new DataInputStream(stream)
    try
      val magic = new Array[Byte](MAGIC.length)
      in.readFully(magic)
      if new String(magic, UTF_8) != MAGIC then throw new IOException("Not a raw inverted index")
      in.readInt() // document count is not needed by this baseline
      val result = mutable.HashMap.empty[String, Array[Int]]
      val termCount = in.readInt()
      var i = 0
      while i < termCount do
        val bytes = new Array[Byte](in.readInt())
        in.readFully(bytes)
        val term = new String(bytes, UTF_8)
        val list = new Array[Int](in.readInt())
        var j = 0
        while j < list.length do
          list(j) = in.readInt()
          j += 1
        result(term) = list
        i += 1
      result.toMap
    finally in.close()

private object IndexData:
  final class Collected(val terms: Array[String], val lists: Array[Array[Int]])

  def collect(rows: Array[IndexedRow]): Collected =
    val map = mutable.HashMap.empty[String, mutable.ArrayBuffer[Int]]
    for row <- rows do
      for term <- row.terms do
        val list = map.getOrElseUpdate(term, mutable.ArrayBuffer.empty[Int])
        list += row.rowId
    val terms = map.keys.toArray.sorted
    val lists = new Array[Array[Int]](terms.length)
    var i = 0
    while i < terms.length do
      lists(i) = map(terms(i)).toArray
      i += 1
    new Collected(terms, lists)
