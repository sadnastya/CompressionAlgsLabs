package lab3

import java.nio.charset.StandardCharsets.US_ASCII
import Schema._

/** Одна разобранная строка CSV. */
final class Row:
  // UUID v4 хранится без константных бит версии и варианта: 60 + 62 бита
  var sessionHi = 0L
  var sessionLo = 0L
  var event = 0
  var seconds = 0L // целые секунды от 1970-01-01
  var micros = 0
  var eventIdHi = 0L
  var eventIdLo = 0L
  var source = 0
  // числа из event_metadata, смысл зависит от события:
  //   ADD_TO_CART: product_id, quantity, item_price
  //   SEARCH:      индекс ключевого слова
  //   BOOKING:     индекс payment_status
  //   ADD_PROMO:   индекс промокода, promo_amount
  var m1 = 0L
  var m2 = 0L
  var m3 = 0L

/** Перевод строки CSV в Row и обратно.
  *
  * Разбор нестрогий: он не проверяет формат строки. Вместо этого кодировщик
  * собирает строку обратно через render и сравнивает с оригиналом. Если байты
  * не совпали, строка сохраняется в файл как есть. */
final class RowText:
  private def bytes(s: String): Array[Byte] = s.getBytes(US_ASCII)

  private val EVENTS = EVENT_NAMES.map(bytes)
  private val SOURCES = TRAFFIC_SOURCES.map(bytes)
  private val KEYWORDS = SEARCH_KEYWORDS.map(bytes)
  private val PROMOS = PROMO_CODES.map(bytes)
  private val PAYMENTS = PAYMENT_STATUSES.map(bytes)

  private val T_PRODUCT = bytes("\"{'product_id': ")
  private val T_QUANTITY = bytes(", 'quantity': ")
  private val T_PRICE = bytes(", 'item_price': ")
  private val T_SEARCH = bytes("{'search_keywords': '")
  private val T_PAYMENT = bytes("{'payment_status': '")
  private val T_PROMO = bytes("\"{'promo_code': '")
  private val T_AMOUNT = bytes("', 'promo_amount': ")
  private val T_END_TEXT = bytes("'}")
  private val T_END_QUOTED = bytes("}\"")
  private val HEX = bytes("0123456789abcdef")

  // ---------- разбор ----------
  private val MIN_LENGTH = 112 // самая короткая возможная строка
  private var buf: Array[Byte] = null
  private var end = 0
  private var pos = 0
  private var uuidHi = 0L
  private var uuidLo = 0L

  private def at(i: Int): Int = if i < end then buf(i) else 0

  private def readUuid(): Unit =
    var msb = 0L
    var lsb = 0L
    var digits = 0
    var i = 0
    while i < 36 do
      if i != 8 && i != 13 && i != 18 && i != 23 then
        val d = Character.digit(at(pos + i), 16) & 15
        if digits < 16 then msb = (msb << 4) | d else lsb = (lsb << 4) | d
        digits += 1
      i += 1
    pos += 36
    uuidHi = ((msb >>> 16) << 12) | (msb & 0xFFF)
    uuidLo = lsb & 0x3FFFFFFFFFFFFFFFL

  /** Читает слово до символа stop и ищет его в словаре; -1, если слова там нет. */
  private def readWord(dict: Array[Array[Byte]], stop: Char): Int =
    if pos > end then return -1
    var wordEnd = pos
    while wordEnd < end && buf(wordEnd) != stop do wordEnd += 1
    val start = pos
    pos = wordEnd
    var i = 0
    while i < dict.length do
      if java.util.Arrays.equals(dict(i), 0, dict(i).length, buf, start, wordEnd) then return i
      i += 1
    -1

  private def readNumber(): Long =
    var v = 0L
    var digits = 0
    while at(pos) >= '0' && at(pos) <= '9' && digits < 18 do
      v = v * 10 + (at(pos) - '0')
      pos += 1
      digits += 1
    if digits == 0 then -1 else v

  private def skip(text: Array[Byte]): Unit =
    val stop = pos + text.length
    if stop <= end && java.util.Arrays.equals(text, 0, text.length, buf, pos, stop) then pos = stop

  private def digit(i: Int): Int = at(pos + i) - '0'

  private def readTime(r: Row): Unit =
    val year = digit(0) * 1000 + digit(1) * 100 + digit(2) * 10 + digit(3)
    val month = digit(5) * 10 + digit(6)
    val day = digit(8) * 10 + digit(9)
    val hour = digit(11) * 10 + digit(12)
    val minute = digit(14) * 10 + digit(15)
    val second = digit(17) * 10 + digit(18)
    r.seconds = daysFromCivil(year, month, day) * 86400L + hour * 3600 + minute * 60 + second
    r.micros = digit(20) * 100000 + digit(21) * 10000 + digit(22) * 1000 +
               digit(23) * 100 + digit(24) * 10 + digit(25)
    pos += 27

  /** Возвращает false, если строку точно нельзя представить как Row. */
  def parse(line: Array[Byte], length: Int, r: Row): Boolean =
    if length < MIN_LENGTH then return false
    buf = line
    end = length
    pos = 0
    r.m1 = 0
    r.m2 = 0
    r.m3 = 0

    readUuid()
    r.sessionHi = uuidHi
    r.sessionLo = uuidLo
    pos += 1
    r.event = readWord(EVENTS, ',')
    pos += 1
    readTime(r)
    pos += 1
    readUuid()
    r.eventIdHi = uuidHi
    r.eventIdLo = uuidLo
    pos += 1
    r.source = readWord(SOURCES, ',')
    pos += 1
    if r.event < 0 || r.source < 0 then return false

    r.event match
      case ADD_TO_CART =>
        skip(T_PRODUCT)
        r.m1 = readNumber()
        skip(T_QUANTITY)
        r.m2 = readNumber()
        skip(T_PRICE)
        r.m3 = readNumber()
      case SEARCH =>
        skip(T_SEARCH)
        r.m1 = readWord(KEYWORDS, '\'')
      case BOOKING =>
        skip(T_PAYMENT)
        r.m1 = readWord(PAYMENTS, '\'')
      case ADD_PROMO =>
        skip(T_PROMO)
        r.m1 = readWord(PROMOS, '\'')
        skip(T_AMOUNT)
        r.m2 = readNumber()
      case _ =>
    r.m1 >= 0 && r.m2 >= 0 && r.m3 >= 0

  // ---------- сборка ----------
  private var out: Array[Byte] = null
  private var n = 0

  private def put(c: Char): Unit =
    out(n) = c.toByte
    n += 1

  private def putBytes(b: Array[Byte]): Unit =
    System.arraycopy(b, 0, out, n, b.length)
    n += b.length

  private def putHex(v: Long, digits: Int): Unit =
    var i = digits - 1
    while i >= 0 do
      out(n) = HEX(((v >>> (4 * i)) & 15).toInt)
      n += 1
      i -= 1

  private def putUuid(hi: Long, lo: Long): Unit =
    val msb = ((hi >>> 12) << 16) | 0x4000L | (hi & 0xFFF)
    val lsb = lo | (2L << 62)
    putHex(msb >>> 32, 8)
    put('-')
    putHex(msb >>> 16, 4)
    put('-')
    putHex(msb, 4)
    put('-')
    putHex(lsb >>> 48, 4)
    put('-')
    putHex(lsb, 12)

  /** Число с ведущими нулями, ровно digits цифр. */
  private def putFixed(v: Long, digits: Int): Unit =
    var x = v
    var i = digits - 1
    while i >= 0 do
      out(n + i) = ('0' + x % 10).toByte
      x /= 10
      i -= 1
    n += digits

  private def putNumber(v: Long): Unit =
    var digits = 1
    var x = v
    while x >= 10 do
      x /= 10
      digits += 1
    putFixed(v, digits)

  private def putTime(r: Row): Unit =
    val date = civilFromDays(Math.floorDiv(r.seconds, 86400L))
    val time = Math.floorMod(r.seconds, 86400L)
    putFixed(date / 10000, 4)
    put('-')
    putFixed(date / 100 % 100, 2)
    put('-')
    putFixed(date % 100, 2)
    put('T')
    putFixed(time / 3600, 2)
    put(':')
    putFixed(time / 60 % 60, 2)
    put(':')
    putFixed(time % 60, 2)
    put('.')
    putFixed(r.micros, 6)
    put('Z')

  /** Записывает строку CSV в target, возвращает её длину. */
  def render(r: Row, target: Array[Byte]): Int =
    out = target
    n = 0
    putUuid(r.sessionHi, r.sessionLo)
    put(',')
    putBytes(EVENTS(r.event))
    put(',')
    putTime(r)
    put(',')
    putUuid(r.eventIdHi, r.eventIdLo)
    put(',')
    putBytes(SOURCES(r.source))
    put(',')
    r.event match
      case ADD_TO_CART =>
        putBytes(T_PRODUCT)
        putNumber(r.m1)
        putBytes(T_QUANTITY)
        putNumber(r.m2)
        putBytes(T_PRICE)
        putNumber(r.m3)
        putBytes(T_END_QUOTED)
      case SEARCH =>
        putBytes(T_SEARCH)
        putBytes(KEYWORDS(r.m1.toInt))
        putBytes(T_END_TEXT)
      case BOOKING =>
        putBytes(T_PAYMENT)
        putBytes(PAYMENTS(r.m1.toInt))
        putBytes(T_END_TEXT)
      case ADD_PROMO =>
        putBytes(T_PROMO)
        putBytes(PROMOS(r.m1.toInt))
        putBytes(T_AMOUNT)
        putNumber(r.m2)
        putBytes(T_END_QUOTED)
      case _ =>
    n
