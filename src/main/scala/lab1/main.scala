package lab1

import java.io._
import java.security.MessageDigest

/** Lab 1 — binary encoding of a structured click-stream dataset.
  *
  * Usage:
  *   encode <in.csv> <out.bin>
  *   decode <in.bin> <out.csv>
  *   verify <a> <b>
  *   roundtrip <in.csv> [workdir]   -- encode, decode, compare, print the report
  */
object Main:

  private def human(n: Long): String =
    if n >= (1L << 30) then f"${n.toDouble / (1L << 30)}%.2f GiB"
    else if n >= (1L << 20) then f"${n.toDouble / (1L << 20)}%.2f MiB"
    else if n >= 1024 then f"${n.toDouble / 1024}%.2f KiB"
    else s"$n B"

  private def sha256(f: File): String =
    val md = MessageDigest.getInstance("SHA-256")
    val in = new BufferedInputStream(new FileInputStream(f), 1 << 20)
    val buf = new Array[Byte](1 << 20)
    try
      var n = in.read(buf)
      while n > 0 do { md.update(buf, 0, n); n = in.read(buf) }
    finally in.close()
    md.digest().map(b => f"$b%02x").mkString

  /** Byte-exact comparison; returns the offset of the first difference or -1. */
  private def firstDiff(a: File, b: File): Long =
    if a.length() != b.length() then math.min(a.length(), b.length())
    else
      val ia = new BufferedInputStream(new FileInputStream(a), 1 << 20)
      val ib = new BufferedInputStream(new FileInputStream(b), 1 << 20)
      val ba = new Array[Byte](1 << 20)
      val bb = new Array[Byte](1 << 20)
      var off = 0L
      try
        var done = false
        while !done do
          val na = ia.readNBytes(ba, 0, ba.length)
          val nb = ib.readNBytes(bb, 0, bb.length)
          if na != nb then return off
          if na == 0 then done = true
          else
            var i = 0
            while i < na do
              if ba(i) != bb(i) then return off + i
              i += 1
            off += na
        -1L
      finally { ia.close(); ib.close() }

  private val colNames = Array("session_id", "event_name", "event_time",
                               "event_id", "traffic_source", "event_metadata")

  private def report(st: EncodeStats): Unit =
    println()
    println("=" * 68)
    println(f"rows            ${st.rows}%,d")
    println(f"session runs    ${st.sessions}%,d")
    if st.malformed > 0 then println(f"malformed rows  ${st.malformed}%,d")
    println(f"original        ${st.srcBytes}%,d bytes  (${human(st.srcBytes)})")
    println(f"encoded         ${st.dstBytes}%,d bytes  (${human(st.dstBytes)})")
    println(f"ratio           ${st.srcBytes.toDouble / st.dstBytes}%.3f x")
    println(f"bits per row    ${st.dstBytes * 8.0 / st.rows}%.2f  (was ${st.srcBytes * 8.0 / st.rows}%.2f)")
    println("-" * 68)
    println(f"${"column"}%-16s ${"bytes"}%14s ${"bits/row"}%10s ${"share"}%8s")
    val sum = st.colBytes.sum
    for i <- 0 until 6 do
      println(f"${colNames(i)}%-16s ${st.colBytes(i)}%,14d ${st.colBytes(i) * 8.0 / st.rows}%10.2f ${st.colBytes(i) * 100.0 / sum}%7.1f%%")
    val overhead = st.dstBytes - sum
    println(f"${"framing"}%-16s ${overhead}%,14d ${overhead * 8.0 / st.rows}%10.2f")
    println("=" * 68)

  def main(args: Array[String]): Unit =
    if args.isEmpty then
      println("usage: encode <in.csv> <out.bin> | decode <in.bin> <out.csv> | verify <a> <b> | roundtrip <in.csv> [workdir]")
      return
    args(0) match
      case "encode" =>
        val st = new Encoder(new File(args(1)), new File(args(2))).run()
        report(st)
        println(f"encode time     ${st.millis / 1000.0}%.1f s  (${st.srcBytes / 1048576.0 / (st.millis / 1000.0)}%.1f MiB/s)")

      case "decode" =>
        val st = new Decoder(new File(args(1)), new File(args(2))).run()
        println(f"decoded ${st.rows}%,d rows -> ${st.dstBytes}%,d bytes in ${st.millis / 1000.0}%.1f s")

      case "verify" =>
        val a = new File(args(1)); val b = new File(args(2))
        val d = firstDiff(a, b)
        if d < 0 then println(s"IDENTICAL (${a.length()} bytes)\nsha256 ${sha256(a)}")
        else { println(s"DIFFER at byte $d (${a.length()} vs ${b.length()})"); sys.exit(1) }

      case "roundtrip" =>
        val srcF = new File(args(1))
        val work = if args.length > 2 then new File(args(2)) else srcF.getParentFile
        val binF = new File(work, srcF.getName + ".bin")
        val outF = new File(work, srcF.getName + ".decoded")
        println(s"encoding ${srcF.getPath} -> ${binF.getPath}")
        val es = new Encoder(srcF, binF).run()
        report(es)
        println(f"encode          ${es.millis / 1000.0}%.1f s   (${es.srcBytes / 1048576.0 / (es.millis / 1000.0)}%.1f MiB/s)")
        println(s"decoding -> ${outF.getPath}")
        val ds = new Decoder(binF, outF).run()
        println(f"decode          ${ds.millis / 1000.0}%.1f s   (${ds.dstBytes / 1048576.0 / (ds.millis / 1000.0)}%.1f MiB/s)")
        val gb = es.srcBytes / 1073741824.0
        println(f"total           ${(es.millis + ds.millis) / 1000.0}%.1f s for ${gb}%.2f GiB " +
                f"= ${(es.millis + ds.millis) / 1000.0 / 60.0 / gb}%.2f min/GiB (limit 5)")
        print("verifying byte-exactness ... ")
        val d = firstDiff(srcF, outF)
        if d < 0 then
          println("IDENTICAL")
          println(s"sha256 original ${sha256(srcF)}")
          println(s"sha256 decoded  ${sha256(outF)}")
        else
          println(s"MISMATCH at byte $d")
          sys.exit(1)

      case other =>
        println(s"unknown command: $other"); sys.exit(2)
end Main
