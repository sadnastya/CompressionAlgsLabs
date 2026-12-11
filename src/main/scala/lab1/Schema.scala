package lab1

import java.nio.charset.StandardCharsets.US_ASCII

/** Format constants and the data-derived dictionaries.
  *
  * Dictionaries are "external data" in the sense of the assignment: they are
  * derived from the dataset once and stored in the file header, so the decoder
  * is fully self-contained. Every dictionary column also carries a per-block
  * exception list, so a value outside the dictionary still round-trips. */
object Schema:
  val MAGIC: Array[Byte] = "CSTREAM1".getBytes(US_ASCII)
  val VERSION: Int = 1

  val EVENT_NAMES: Array[String] = Array(
    "CLICK", "HOMEPAGE", "ADD_TO_CART", "SCROLL", "ITEM_DETAIL",
    "SEARCH", "BOOKING", "PROMO_PAGE", "ADD_PROMO")

  val TRAFFIC_SOURCES: Array[String] = Array("MOBILE", "WEB")

  val SEARCH_KEYWORDS: Array[String] = Array(
    "Baju", "Baju Tidur", "Barang Bekas", "Bekas", "Celana", "Celana Panjang",
    "Daster", "Dress Kondangan", "Dress Pesta", "Jam", "Kaos", "Second",
    "Second Hand", "Sendal", "Sepatu", "Sepatu Adidas", "Sepatu Nike",
    "T-Shirt", "T-shirt", "Tas Kerja", "Tas Wanita", "Thrift", "Topi")

  val PROMO_CODES: Array[String] = Array(
    "AZ2022", "BUYMORE", "WEEKENDSERU", "XX2022",
    "LIBURDONG", "WEEKENDMANTAP", "SC2022", "STARTUP")

  val PAYMENT_STATUSES: Array[String] = Array("Success", "Failed")

  /** Bits needed to index a dictionary of n entries. */
  def widthFor(n: Int): Int = math.max(1, 32 - Integer.numberOfLeadingZeros(math.max(1, n - 1)))

  // metadata shape tags (3 bits)
  val MD_EMPTY = 0
  val MD_PRODUCT = 1
  val MD_SEARCH = 2
  val MD_PAYMENT = 3
  val MD_PROMO = 4
  val MD_RAW = 7
  val MD_TAG_BITS = 3

  // numeric field parameters, from a full scan of the dataset
  val PID_MIN = 1163L;    val PID_BITS = 16     // observed 1163 .. 60000
  val PRICE_MIN = 5600L;  val PRICE_BITS = 21   // observed 5600 .. 1335959
  val PROMO_MIN = 235L;   val PROMO_BITS = 15   // observed 235 .. 24519
  val QTY_LEN_BITS = 3                          // quantity-1 needs <= 6 bits
  val TS_LEN_BITS = 5                           // timestamp delta length field
  val TS_ESC_BITS = 6                           // extra bits after the escape code
  val RUN_LEN_BITS = 6                          // session run length

  val DEFAULT_BLOCK_ROWS = 1 << 18              // 262144

  private val hexDigits = "0123456789abcdef".getBytes(US_ASCII)

  /** hex char -> value, or -1 */
  val hexVal: Array[Int] =
    val t = Array.fill(256)(-1)
    var i = 0
    while i < 10 do { t('0' + i) = i; i += 1 }
    i = 0
    while i < 6 do { t('a' + i) = 10 + i; i += 1 }
    t

  inline def isDigit(b: Byte): Boolean = b >= '0' && b <= '9'

  /** Days since 1970-01-01 from a proleptic Gregorian date (Howard Hinnant). */
  def daysFromCivil(y0: Int, m: Int, d: Int): Long =
    val y = y0 - (if m <= 2 then 1 else 0)
    val era = (if y >= 0 then y else y - 399) / 400
    val yoe = (y - era * 400).toLong                       // 0..399
    val doy = (153L * (m + (if m > 2 then -3 else 9)) + 2) / 5 + d - 1
    val doe = yoe * 365 + yoe / 4 - yoe / 100 + doy
    era.toLong * 146097L + doe - 719468L

  /** Inverse of daysFromCivil; returns y*10000 + m*100 + d packed. */
  def civilFromDays(z0: Long): Long =
    val z = z0 + 719468L
    val era = (if z >= 0 then z else z - 146096L) / 146097L
    val doe = z - era * 146097L                            // 0..146096
    val yoe = (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365
    val y0 = yoe + era * 400
    val doy = doe - (365 * yoe + yoe / 4 - yoe / 100)
    val mp = (5 * doy + 2) / 153
    val d = doy - (153 * mp + 2) / 5 + 1
    val m = mp + (if mp < 10 then 3 else -9)
    val y = y0 + (if m <= 2 then 1 else 0)
    y * 10000L + m * 100L + d

  /** Encode a v4 UUID's 122 non-constant bits. Layout of the 128 bits:
    * version nibble (always 4) at msb[15:12], variant (always 0b10) at lsb[63:62]. */
  inline def uuidPayloadHi(msb: Long): Long = msb >>> 16                  // 48 bits
  inline def uuidPayloadMid(msb: Long): Long = msb & 0xFFFL               // 12 bits
  inline def uuidPayloadLo(lsb: Long): Long = lsb & 0x3FFFFFFFFFFFFFFFL   // 62 bits

  inline def uuidMsb(hi: Long, mid: Long): Long = (hi << 16) | (4L << 12) | mid
  inline def uuidLsb(lo: Long): Long = (2L << 62) | lo
end Schema
