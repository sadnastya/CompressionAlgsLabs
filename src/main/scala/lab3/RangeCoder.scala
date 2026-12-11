package lab3

import java.io.{InputStream, OutputStream}

/** Вероятности для числа: его битовая длина и несколько старших бит. */
final class NumberModel(contexts: Int):
  val lengthProbs = BitCoder.newProbs(contexts * 64)
  val topProbs = BitCoder.newProbs(64 << BitCoder.TOP_BITS)

object BitCoder:
  val PROB_BITS = 15
  val PROB_ONE = 1 << PROB_BITS
  val ADAPT_SHIFT = 6
  val TOP_BITS = 4          // сколько старших бит числа кодируется с моделью
  val MIN_RANGE = 1L << 24

  /** Массив вероятностей нуля, изначально 1/2. */
  def newProbs(size: Int): Array[Int] = Array.fill(size)(PROB_ONE / 2)

/** Общий интерфейс арифметического кодировщика и декодировщика.
  *
  * Каждый метод принимает значение и возвращает значение. Кодировщик записывает
  * переданное значение и возвращает его же. Декодировщик игнорирует аргумент и
  * возвращает прочитанное значение. Благодаря этому модель данных (RowModel)
  * написана один раз и работает в обе стороны. */
abstract class BitCoder:
  import BitCoder._

  /** Один бит с адаптивной вероятностью probs(i). */
  def bit(probs: Array[Int], i: Int, value: Int): Int

  /** До 8 бит без модели (все значения равновероятны). */
  protected def rawChunk(value: Int, bits: Int): Int

  /** Позиция в выходном потоке в битах (только у кодировщика, для статистики). */
  def position: Double = 0

  /** Обновление вероятности нуля после очередного бита. */
  protected def adapt(probs: Array[Int], i: Int, value: Int): Unit =
    val p = probs(i)
    if value == 0 then probs(i) = p + ((PROB_ONE - p) >> ADAPT_SHIFT)
    else probs(i) = p - (p >> ADAPT_SHIFT)

  /** До 62 бит без модели. */
  def raw(value: Long, bits: Int): Long =
    var result = 0L
    var left = bits
    while left > 0 do
      val n = math.min(8, left)
      left -= n
      val chunk = ((value >>> left) & ((1 << n) - 1)).toInt
      result = (result << n) | rawChunk(chunk, n)
    result

  /** Символ из bits бит: каждый бит кодируется с вероятностью, зависящей от
    * уже закодированных старших бит (двоичное дерево). */
  def tree(probs: Array[Int], base: Int, bits: Int, symbol: Int): Int =
    var node = 1
    var i = bits - 1
    while i >= 0 do
      val b = bit(probs, base + node, (symbol >> i) & 1)
      node = node * 2 + b
      i -= 1
    node - (1 << bits)

  /** Неотрицательное число: длина в битах (дерево), старшие биты (дерево),
    * остальные младшие биты без модели. */
  def number(m: NumberModel, context: Int, value: Long): Long =
    val length = tree(m.lengthProbs, context * 64, 6, 64 - java.lang.Long.numberOfLeadingZeros(value))
    if length <= 1 then return length
    val tail = length - 1 // бит после старшей единицы
    val top = math.min(tail, TOP_BITS)
    val rest = tail - top
    val topValue = tree(m.topProbs, length << TOP_BITS, top, ((value >>> rest) & ((1 << top) - 1)).toInt)
    val restValue = raw(value & ((1L << rest) - 1), rest)
    (1L << tail) | (topValue.toLong << rest) | restValue

/** Арифметический (интервальный) кодировщик, схема как в LZMA.
  *
  * Текущий интервал — [low, low + range). Каждый бит делит его на две части
  * пропорционально вероятности и оставляет одну из них. Когда range становится
  * меньше 2^24, старший байт low уже почти определён и уходит в файл. */
final class RangeEncoder(out: OutputStream) extends BitCoder:
  import BitCoder._

  private var low = 0L
  private var range = 0xFFFFFFFFL
  // Старший байт low нельзя записать сразу: из-за переноса он может увеличиться
  // на 1. Поэтому он ждёт в cache, а pending — число ожидающих байт
  // (cache и идущие за ним байты 0xFF).
  private var cache = 0
  private var pending = 1L
  private var written = 0L

  private def shiftLow(): Unit =
    if low < 0xFF000000L || low > 0xFFFFFFFFL then
      val carry = (low >>> 32).toInt
      var b = cache
      while pending > 0 do
        out.write(b + carry)
        b = 0xFF
        pending -= 1
        written += 1
      cache = ((low >>> 24) & 0xFF).toInt
    pending += 1
    low = (low & 0x00FFFFFFL) << 8

  private def normalize(): Unit =
    while range < MIN_RANGE do
      range <<= 8
      shiftLow()

  def bit(probs: Array[Int], i: Int, value: Int): Int =
    val bound = (range >>> PROB_BITS) * probs(i)
    if value == 0 then range = bound
    else
      low += bound
      range -= bound
    adapt(probs, i, value)
    normalize()
    value

  protected def rawChunk(value: Int, bits: Int): Int =
    range >>>= bits
    low += range * value
    normalize()
    value

  override def position: Double =
    (written + pending) * 8 - math.log(range.toDouble) / math.log(2)

  def finish(): Unit =
    var i = 0
    while i < 5 do
      shiftLow()
      i += 1

final class RangeDecoder(in: InputStream) extends BitCoder:
  import BitCoder._

  private var range = 0xFFFFFFFFL
  private var code = 0L

  private def nextByte(): Long = in.read() & 0xFF

  private def normalize(): Unit =
    while range < MIN_RANGE do
      range <<= 8
      code = (code << 8) | nextByte()

  // первый байт потока всегда 0, за ним 4 байта начального значения
  private var start = 0
  while start < 5 do
    code = ((code << 8) | nextByte()) & 0xFFFFFFFFL
    start += 1

  def bit(probs: Array[Int], i: Int, ignored: Int): Int =
    val bound = (range >>> PROB_BITS) * probs(i)
    var value = 0
    if code < bound then range = bound
    else
      code -= bound
      range -= bound
      value = 1
    adapt(probs, i, value)
    normalize()
    value

  protected def rawChunk(ignored: Int, bits: Int): Int =
    range >>>= bits
    val value = (code / range).toInt
    code -= range * value
    normalize()
    value
