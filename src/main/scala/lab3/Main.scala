package lab3

import java.io._

/** Практическая работа №3: формат из работы №1 + сжатие без потерь.
  *
  *   encode <in.csv> <out.bin>
  *   decode <in.bin> <out.csv>
  *   verify <a> <b>
  *   roundtrip <in.csv> [каталог]   -- сжать, распаковать, сравнить
  */
object Main:

  private def report(src: File, dst: File, model: RowModel, seconds: Double): Unit =
    val srcBytes = src.length()
    val dstBytes = dst.length()
    println(f"исходный файл   $srcBytes%,d байт")
    println(f"сжатый файл     $dstBytes%,d байт")
    println(f"коэффициент     ${srcBytes.toDouble / dstBytes}%.3f")
    println(f"время сжатия    $seconds%.1f с")
    println()
    println(f"${"столбец"}%-22s ${"байт"}%14s ${"доля"}%7s")
    var i = 0
    while i < model.COLUMNS.length do
      val bytes = model.columnBits(i) / 8
      println(f"${model.COLUMNS(i)}%-22s ${bytes.round}%,14d ${bytes * 100 / dstBytes}%6.2f%%")
      i += 1

  /** Позиция первого отличия двух файлов или -1, если они одинаковые. */
  private def firstDifference(a: File, b: File): Long =
    val inA = new BufferedInputStream(new FileInputStream(a), 1 << 20)
    val inB = new BufferedInputStream(new FileInputStream(b), 1 << 20)
    val bufA = new Array[Byte](1 << 16)
    val bufB = new Array[Byte](1 << 16)
    var offset = 0L
    var result = -1L
    var done = false
    while !done do
      val nA = inA.readNBytes(bufA, 0, bufA.length)
      val nB = inB.readNBytes(bufB, 0, bufB.length)
      val mismatch = java.util.Arrays.mismatch(bufA, 0, nA, bufB, 0, nB)
      if mismatch >= 0 then
        result = offset + mismatch
        done = true
      else if nA == 0 then done = true
      offset += nA
    inA.close()
    inB.close()
    result

  private def encode(src: File, dst: File): Unit =
    val start = System.currentTimeMillis()
    val model = Encoder.run(src, dst)
    report(src, dst, model, (System.currentTimeMillis() - start) / 1000.0)

  private def decode(src: File, dst: File): Unit =
    val start = System.currentTimeMillis()
    Decoder.run(src, dst)
    println(f"время распаковки ${(System.currentTimeMillis() - start) / 1000.0}%.1f с")

  private def verify(a: File, b: File): Boolean =
    val diff = firstDifference(a, b)
    if diff < 0 then println("файлы совпадают побайтно")
    else println(s"файлы различаются с байта $diff")
    diff < 0

  def main(args: Array[String]): Unit =
    val command = if args.isEmpty then "" else args(0)
    command match
      case "encode" => encode(new File(args(1)), new File(args(2)))
      case "decode" => decode(new File(args(1)), new File(args(2)))
      case "verify" =>
        if !verify(new File(args(1)), new File(args(2))) then sys.exit(1)
      case "roundtrip" =>
        val src = new File(args(1))
        val dir = if args.length > 2 then new File(args(2)) else src.getAbsoluteFile.getParentFile
        val bin = new File(dir, src.getName + ".lab3.bin")
        val back = new File(dir, src.getName + ".lab3.decoded")
        encode(src, bin)
        println()
        decode(bin, back)
        if !verify(src, back) then sys.exit(1)
      case _ =>
        println("encode <in.csv> <out.bin> | decode <in.bin> <out.csv> | verify <a> <b> | roundtrip <in.csv> [каталог]")
