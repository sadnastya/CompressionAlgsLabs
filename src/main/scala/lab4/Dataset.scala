package lab4

import java.io.*
import java.nio.charset.StandardCharsets.UTF_8
import java.util.zip.GZIPOutputStream
import scala.collection.mutable.ArrayBuffer

final case class IndexedRow(rowId: Int, terms: Array[String])

final class ClickStreamSubset(val rows: Array[IndexedRow], val csvBytes: Array[Byte])

object ClickStreamSubset:
  /** Reads only the requested prefix; the rest of the large CSV is untouched. */
  def read(file: File, rowLimit: Int): ClickStreamSubset =
    require(rowLimit > 0, "Row limit must be positive")
    val in = new BufferedReader(new InputStreamReader(new FileInputStream(file), UTF_8), 1 << 20)
    val csv = new ByteArrayOutputStream()
    val rows = ArrayBuffer.empty[IndexedRow]
    try
      val header = in.readLine()
      if header == null then throw new IOException("Empty CSV file")
      writeLine(csv, header)
      var line = in.readLine()
      var rowId = 0
      while line != null && rowId < rowLimit do
        writeLine(csv, line)
        val fields = parseCsvLine(line)
        if fields.length < 6 then throw new IOException(s"Invalid CSV row ${rowId + 2}")
        val terms = ArrayBuffer.empty[String]
        terms += "event:" + fields(1)
        terms += "source:" + fields(4)
        val metadata = fields(5)
        addMetadataTerm(terms, metadata, "search_keywords", "keyword:")
        addMetadataTerm(terms, metadata, "payment_status", "payment:")
        addMetadataTerm(terms, metadata, "promo_code", "promo:")
        rows += IndexedRow(rowId, terms.toArray)
        rowId += 1
        line = in.readLine()
    finally in.close()
    new ClickStreamSubset(rows.toArray, csv.toByteArray)

  private def writeLine(out: ByteArrayOutputStream, line: String): Unit =
    out.write(line.getBytes(UTF_8))
    out.write('\n')

  private def addMetadataTerm(
      terms: ArrayBuffer[String], metadata: String, key: String, prefix: String): Unit =
    val value = metadataValue(metadata, key)
    if value.nonEmpty then terms += prefix + value

  private def metadataValue(metadata: String, key: String): String =
    val marker = "'" + key + "': '"
    val keyPosition = metadata.indexOf(marker)
    if keyPosition < 0 then return ""
    val start = keyPosition + marker.length
    val end = metadata.indexOf('\'', start)
    if end < 0 then "" else metadata.substring(start, end)

  /** Small CSV parser with support for the quoted metadata column. */
  private def parseCsvLine(line: String): Array[String] =
    val fields = ArrayBuffer.empty[String]
    val field = new StringBuilder
    var quoted = false
    var i = 0
    while i < line.length do
      val ch = line.charAt(i)
      if ch == '"' then
        if quoted && i + 1 < line.length && line.charAt(i + 1) == '"' then
          field.append('"')
          i += 1
        else quoted = !quoted
      else if ch == ',' && !quoted then
        fields += field.result()
        field.clear()
      else field.append(ch)
      i += 1
    fields += field.result()
    fields.toArray

  def writeGzip(data: Array[Byte], file: File): Unit =
    val out = new GZIPOutputStream(new BufferedOutputStream(new FileOutputStream(file)))
    try out.write(data)
    finally out.close()
