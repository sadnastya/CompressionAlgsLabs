package lab4

import java.io.File

/** Lab 4 benchmark.
  *
  * Usage: lab4.Main [input.csv] [rowLimit] [workDirectory]
  */
object Main:
  private final case class QueryResult(
      term: String, matches: Int, compactMicros: Double, baselineMillis: Double)

  private val queries = Array(
    "event:HOMEPAGE",
    "event:SEARCH",
    "event:ADD_TO_CART",
    "source:WEB",
    "keyword:Dress Kondangan",
    "keyword:Sepatu Nike",
    "payment:Success",
    "promo:AZ2022",
    "keyword:not-in-the-dataset")

  private def bruteForce(rows: Array[IndexedRow], term: String): Array[Int] =
    rows.filter(row => row.terms.contains(term)).map(_.rowId)

  private def elapsedMillis(start: Long): Double =
    (System.nanoTime() - start) / 1000000.0

  def main(args: Array[String]): Unit =
    val input = new File(if args.length > 0 then args(0) else "src/main/scala/lab1/click_stream.csv")
    val rowLimit = if args.length > 1 then args(1).toInt else 100000
    val workDir = new File(if args.length > 2 then args(2) else "out/lab4")
    if !workDir.exists() && !workDir.mkdirs() then
      throw new IllegalStateException("Cannot create " + workDir)

    val compactFile = new File(workDir, "index.ef")
    val baselineFile = new File(workDir, "index.raw.gz")
    val rawIndexFile = new File(workDir, "index.raw")
    val dataFile = new File(workDir, "data.csv.gz")

    println(s"Reading at most $rowLimit rows from $input")
    val readStart = System.nanoTime()
    val dataset = ClickStreamSubset.read(input, rowLimit)
    println(f"Rows: ${dataset.rows.length}%,d; read time: ${elapsedMillis(readStart) / 1000.0}%.3f s")

    ClickStreamSubset.writeGzip(dataset.csvBytes, dataFile)

    val compactStart = System.nanoTime()
    val builtIndex = CompactInvertedIndex.build(dataset.rows)
    builtIndex.save(compactFile)
    val compactBuildMillis = elapsedMillis(compactStart)
    val compact = CompactInvertedIndex.load(compactFile)

    val baselineStart = System.nanoTime()
    GzipBaseline.write(dataset.rows, baselineFile, compressed = true)
    GzipBaseline.write(dataset.rows, rawIndexFile, compressed = false)
    val baselineBuildMillis = elapsedMillis(baselineStart)

    println("Checking compact and baseline results against brute-force search...")
    for term <- queries do
      val expected = bruteForce(dataset.rows, term)
      val actual = compact.search(term)
      val baseline = GzipBaseline.search(baselineFile, term)
      if !actual.sameElements(expected) then
        throw new AssertionError(s"Compact index mismatch for $term")
      if !baseline.sameElements(expected) then
        throw new AssertionError(s"Baseline mismatch for $term")
    println(s"All ${queries.length} query results match exactly.")

    val repetitions = 20
    var checksum = 0L
    for round <- 0 until 3 do
      for term <- queries do
        checksum += compact.search(term).length
        checksum += GzipBaseline.search(baselineFile, term).length

    val results = new Array[QueryResult](queries.length)
    var i = 0
    while i < queries.length do
      val term = queries(i)
      val compactStartQuery = System.nanoTime()
      var round = 0
      while round < repetitions do
        checksum += compact.search(term).length
        round += 1
      val compactMicros = (System.nanoTime() - compactStartQuery) / 1000.0 / repetitions

      val baselineStartQuery = System.nanoTime()
      round = 0
      while round < repetitions do
        checksum += GzipBaseline.search(baselineFile, term).length
        round += 1
      val baselineMillis = (System.nanoTime() - baselineStartQuery) / 1000000.0 / repetitions
      results(i) = QueryResult(term, compact.search(term).length, compactMicros, baselineMillis)
      i += 1

    println()
    println("SEARCH (average of 20 runs after warm-up)")
    println(f"${"query"}%-30s ${"rows"}%10s ${"compact us"}%14s ${"baseline ms"}%14s")
    println("-" * 72)
    for result <- results do
      println(f"${result.term}%-30s ${result.matches}%10d ${result.compactMicros}%14.1f ${result.baselineMillis}%14.3f")
    val averageCompact = results.map(_.compactMicros).sum / results.length
    val averageBaseline = results.map(_.baselineMillis).sum / results.length
    println("-" * 72)
    println(f"${"average"}%-30s ${""}%10s $averageCompact%14.1f $averageBaseline%14.3f")
    println("Baseline includes a full disk read and GZIP decompression per query.")
    println("The compact index is loaded once; only its matching posting list is decoded.")

    val rawDataBytes = dataset.csvBytes.length.toLong
    val rawIndexBytes = rawIndexFile.length()
    val compactIndexBytes = compactFile.length()
    val baselineIndexBytes = baselineFile.length()
    val compressedDataBytes = dataFile.length()
    val rawTotal = rawDataBytes + rawIndexBytes
    val compactTotal = compressedDataBytes + compactIndexBytes
    val baselineTotal = compressedDataBytes + baselineIndexBytes

    println()
    println("STORAGE")
    println(f"${"representation"}%-38s ${"data bytes"}%14s ${"index bytes"}%14s ${"total"}%14s ${"ratio"}%8s")
    println("-" * 92)
    println(f"${"Uncompressed CSV + inverted index"}%-38s $rawDataBytes%,14d $rawIndexBytes%,14d $rawTotal%,14d ${1.0}%8.3f")
    println(f"${"Elias-Fano + shared GZIP CSV"}%-38s $compressedDataBytes%,14d $compactIndexBytes%,14d $compactTotal%,14d ${rawTotal.toDouble / compactTotal}%8.3f")
    println(f"${"GZIP index + shared GZIP CSV"}%-38s $compressedDataBytes%,14d $baselineIndexBytes%,14d $baselineTotal%,14d ${rawTotal.toDouble / baselineTotal}%8.3f")
    println("Ratio = uncompressed searchable data and index / stored representation.")

    println()
    println("BUILD TIME (including index serialization)")
    println(f"Elias-Fano index: $compactBuildMillis%.1f ms")
    println(f"Raw + GZIP indexes: $baselineBuildMillis%.1f ms")
    println(s"Benchmark checksum: $checksum")
