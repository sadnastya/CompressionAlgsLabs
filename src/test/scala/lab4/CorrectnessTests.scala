package lab4

import java.io.File

/** Dependency-free correctness tests; run with Test/runMain lab4.CorrectnessTests. */
object CorrectnessTests:
  private var checks = 0

  private def check(condition: Boolean, message: String): Unit =
    checks += 1
    if !condition then throw new AssertionError(message)

  private def testSequence(values: Array[Int]): Unit =
    val sequence = EliasFanoSequence.fromSorted(values)
    check(sequence.toArray.sameElements(values), s"Round trip failed for ${values.toSeq}")
    var i = 0
    while i < values.length do
      check(sequence(i) == values(i), s"Random access failed at $i")
      check(sequence.contains(values(i)), s"Missing value ${values(i)}")
      i += 1
    check(!sequence.contains(-1), "Negative value should not be found")
    check(!sequence.contains(Int.MaxValue), "Large absent value should not be found")

  private def bruteForce(rows: Array[IndexedRow], term: String): Array[Int] =
    rows.filter(row => row.terms.contains(term)).map(_.rowId)

  def main(args: Array[String]): Unit =
    testSequence(Array.emptyIntArray)
    testSequence(Array(0))
    testSequence(Array(0, 1, 2, 3, 4, 5, 6, 7, 8, 9))
    testSequence(Array(1, 2, 100, 1000, 100000))
    testSequence(Array(0, 63, 64, 65, 127, 128, 129, 1000000))
    testSequence(Array(7, 8, 9, 100, 101, 102, 10000, 10000000))

    val rows = Array(
      IndexedRow(0, Array("event:A", "source:WEB", "keyword:shoes")),
      IndexedRow(1, Array("event:B", "source:MOBILE")),
      IndexedRow(2, Array("event:A", "source:WEB", "payment:Success")),
      IndexedRow(3, Array("event:C", "source:MOBILE", "keyword:shoes")),
      IndexedRow(4, Array("event:A", "source:WEB", "keyword:dress")),
      IndexedRow(5, Array("event:B", "source:WEB", "promo:SALE")))

    val index = CompactInvertedIndex.build(rows)
    val terms = rows.flatMap(_.terms).distinct.sorted :+ "event:MISSING"
    for term <- terms do
      val expected = bruteForce(rows, term)
      check(index.search(term).sameElements(expected), s"Search mismatch for $term")
      for row <- rows do
        check(index.contains(term, row.rowId) == row.terms.contains(term),
          s"Membership mismatch for $term at row ${row.rowId}")

    val outDir = new File("out")
    if !outDir.exists() then outDir.mkdirs()
    val compactFile = File.createTempFile("lab4-test-", ".ef", outDir)
    val baselineFile = File.createTempFile("lab4-test-", ".raw.gz", outDir)
    try
      index.save(compactFile)
      val loaded = CompactInvertedIndex.load(compactFile)
      GzipBaseline.write(rows, baselineFile, compressed = true)
      for term <- terms do
        val expected = bruteForce(rows, term)
        check(loaded.search(term).sameElements(expected), s"Loaded index mismatch for $term")
        check(GzipBaseline.search(baselineFile, term).sameElements(expected),
          s"GZIP baseline mismatch for $term")
    finally
      compactFile.delete()
      baselineFile.delete()

    println(s"Lab 4 correctness tests passed: $checks checks")
