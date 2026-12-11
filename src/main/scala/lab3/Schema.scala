package lab3

object Schema:
  val MAGIC = "CSTREAM3"

  val EVENT_NAMES = Array("HOMEPAGE", "ADD_TO_CART", "ADD_PROMO", "BOOKING", "SEARCH",
                          "CLICK", "SCROLL", "ITEM_DETAIL", "PROMO_PAGE")
  val ADD_TO_CART = 1
  val ADD_PROMO = 2
  val BOOKING = 3
  val SEARCH = 4
  val NO_EVENT = 9 // "предыдущее событие" в начале сессии

  val TRAFFIC_SOURCES = Array("MOBILE", "WEB")

  val SEARCH_KEYWORDS = Array(
    "Baju", "Baju Tidur", "Barang Bekas", "Bekas", "Celana", "Celana Panjang",
    "Daster", "Dress Kondangan", "Dress Pesta", "Jam", "Kaos", "Second",
    "Second Hand", "Sendal", "Sepatu", "Sepatu Adidas", "Sepatu Nike",
    "T-Shirt", "T-shirt", "Tas Kerja", "Tas Wanita", "Thrift", "Topi")

  val PROMO_CODES = Array("AZ2022", "BUYMORE", "WEEKENDSERU", "XX2022",
                          "LIBURDONG", "WEEKENDMANTAP", "SC2022", "STARTUP")

  val PAYMENT_STATUSES = Array("Success", "Failed")

  // типы строк в потоке
  val ROW_REGULAR = 0
  val ROW_RAW = 1
  val ROW_END = 2

  /** Дни от 1970-01-01 (алгоритм Howard Hinnant). */
  def daysFromCivil(year: Int, m: Int, d: Int): Long =
    val y = if m <= 2 then year - 1 else year
    val era = (if y >= 0 then y else y - 399) / 400
    val yoe = (y - era * 400).toLong
    val doy = (153L * (if m > 2 then m - 3 else m + 9) + 2) / 5 + d - 1
    val doe = yoe * 365 + yoe / 4 - yoe / 100 + doy
    era * 146097L + doe - 719468L

  /** Обратная функция, результат упакован как год*10000 + месяц*100 + день. */
  def civilFromDays(days: Long): Long =
    val z = days + 719468L
    val era = (if z >= 0 then z else z - 146096L) / 146097L
    val doe = z - era * 146097L
    val yoe = (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365
    val doy = doe - (365 * yoe + yoe / 4 - yoe / 100)
    val mp = (5 * doy + 2) / 153
    val d = doy - (153 * mp + 2) / 5 + 1
    val m = if mp < 10 then mp + 3 else mp - 9
    val y = yoe + era * 400 + (if m <= 2 then 1 else 0)
    y * 10000L + m * 100L + d

  def zigzag(v: Long): Long = (v << 1) ^ (v >> 63)
  def unzigzag(u: Long): Long = (u >>> 1) ^ -(u & 1L)
