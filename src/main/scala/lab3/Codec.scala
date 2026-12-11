package lab3

import java.io._
import java.nio.charset.StandardCharsets.US_ASCII
import Schema._

/** Читает файл построчно без создания строк String. */
final class LineReader(in: InputStream):
  private val buf = new Array[Byte](1 << 20)
  private var pos = 0
  private var end = 0
  var line = new Array[Byte](1024)
  var endsWithNewline = false

  /** Кладёт очередную строку в line и возвращает её длину; -1 в конце файла. */
  def readLine(): Int =
    var n = 0
    while true do
      if pos == end then
        end = math.max(0, in.read(buf))
        pos = 0
        if end == 0 then
          if n == 0 then return -1
          endsWithNewline = false
          return n
      val b = buf(pos)
      pos += 1
      if b == '\n' then
        endsWithNewline = true
        return n
      if n == line.length then line = java.util.Arrays.copyOf(line, n * 2)
      line(n) = b
      n += 1
    -1

object Encoder:
  /** Сжимает CSV и возвращает модель со статистикой по столбцам. */
  def run(src: File, dst: File): RowModel =
    val in = new FileInputStream(src)
    val out = new BufferedOutputStream(new FileOutputStream(dst), 1 << 20)
    val lines = new LineReader(in)
    val coder = new RangeEncoder(out)
    val model = new RowModel
    val text = new RowText
    val row = new Row
    val rendered = new Array[Byte](512)

    out.write(MAGIC.getBytes(US_ASCII))
    var length = lines.readLine()
    while length >= 0 do
      val line = lines.line
      // строка обычная, если после разбора и обратной сборки получаются те же байты
      var regular = text.parse(line, length, row)
      if regular then
        val n = text.render(row, rendered)
        regular = java.util.Arrays.equals(line, 0, length, rendered, 0, n)

      if regular then
        model.codeRowKind(coder, ROW_REGULAR)
        model.codeRow(coder, row)
      else
        // заголовок и любые нестандартные строки хранятся побайтно
        model.codeRowKind(coder, ROW_RAW)
        model.codeRawLength(coder, length)
        var i = 0
        while i < length do
          model.codeRawByte(coder, line(i) & 0xFF)
          i += 1
      length = lines.readLine()

    model.codeRowKind(coder, ROW_END)
    coder.raw(if lines.endsWithNewline then 1 else 0, 1)
    coder.finish()
    out.close()
    in.close()
    model

object Decoder:
  def run(src: File, dst: File): Unit =
    val in = new BufferedInputStream(new FileInputStream(src), 1 << 20)
    val out = new BufferedOutputStream(new FileOutputStream(dst), 1 << 20)
    val magic = new String(in.readNBytes(MAGIC.length), US_ASCII)
    if magic != MAGIC then throw new IOException("это не файл формата " + MAGIC)

    val coder = new RangeDecoder(in)
    val model = new RowModel
    val text = new RowText
    val row = new Row
    val rendered = new Array[Byte](512)

    var first = true
    var kind = model.codeRowKind(coder, 0)
    while kind != ROW_END do
      if !first then out.write('\n')
      first = false
      if kind == ROW_REGULAR then
        model.codeRow(coder, row)
        val n = text.render(row, rendered)
        out.write(rendered, 0, n)
      else
        val length = model.codeRawLength(coder, 0)
        var i = 0
        while i < length do
          out.write(model.codeRawByte(coder, 0))
          i += 1
      kind = model.codeRowKind(coder, 0)

    if coder.raw(0, 1) == 1 then out.write('\n')
    out.close()
    in.close()
