package lab3

import Schema._

/** Контекстная модель строки: решает, какой вероятностью кодировать каждый бит.
  *
  * Один и тот же код работает и при сжатии, и при распаковке (см. BitCoder):
  * при сжатии поля Row читаются, при распаковке — заполняются. */
final class RowModel:
  val COLUMNS = Array("session_id", "event_name", "event_time", "event_id",
                      "traffic_source", "event_metadata", "нестандартные строки")
  /** Сколько бит ушло на каждый столбец (считается только при сжатии). */
  val columnBits = new Array[Double](COLUMNS.length)
  private var mark = 0.0

  private def count(c: BitCoder, column: Int): Unit =
    val now = c.position
    columnBits(column) += now - mark
    mark = now

  // ---------- вероятности ----------
  private val rowKindProbs = BitCoder.newProbs(2)
  private val newSessionProbs = BitCoder.newProbs(100)
  private val eventProbs = BitCoder.newProbs(100 * 16)
  private val sameMicrosProbs = BitCoder.newProbs(2)
  private val timeModel = new NumberModel(4 * 32)
  private val sourceProbs = BitCoder.newProbs(4)
  private val productModel = new NumberModel(1)
  private val quantityModel = new NumberModel(1)
  private val priceModel = new NumberModel(1)
  private val keywordProbs = BitCoder.newProbs(32)
  private val paymentProbs = BitCoder.newProbs(1)
  private val promoProbs = BitCoder.newProbs(8)
  private val amountModel = new NumberModel(1)
  private val rawLengthModel = new NumberModel(1)
  private val rawByteProbs = BitCoder.newProbs(256)

  // ---------- состояние: что известно из предыдущих строк ----------
  private var sessionHi = 0L
  private var sessionLo = 0L
  private var prevEvent = NO_EVENT
  private var prevEvent2 = NO_EVENT
  private var source = 0
  private var micros = 0
  // Время. Строки сессии лежат в файле двумя группами: сначала первая строка,
  // добавления в корзину, промокод и оплата, потом все остальные события.
  // В каждой группе время растёт с почти постоянным шагом, и обе группы
  // начинаются от времени первой строки сессии.
  private var sessionStart = 0L // время первой строки сессии
  private var group = 0         // номер группы: 0 или 1
  private var lastTime = 0L     // время предыдущего события группы
  private var step = 0L         // последний шаг времени в группе
  private var firstStep = 0L    // самый первый шаг в сессии

  private def startSecondGroup(): Unit =
    group = 1
    lastTime = sessionStart
    step = firstStep

  def codeRowKind(c: BitCoder, kind: Int): Int =
    if c.bit(rowKindProbs, 0, if kind == ROW_REGULAR then 0 else 1) == 0 then ROW_REGULAR
    else if c.bit(rowKindProbs, 1, if kind == ROW_RAW then 0 else 1) == 0 then ROW_RAW
    else ROW_END

  def codeRawLength(c: BitCoder, length: Int): Int =
    c.number(rawLengthModel, 0, length).toInt

  def codeRawByte(c: BitCoder, b: Int): Int =
    val result = c.tree(rawByteProbs, 0, 8, b)
    count(c, 6)
    result

  def codeRow(c: BitCoder, r: Row): Unit =
    // session_id: один бит "началась новая сессия", сам UUID только при смене
    val eventContext = prevEvent * 10 + prevEvent2
    val changed = r.sessionHi != sessionHi || r.sessionLo != sessionLo
    val newSession = c.bit(newSessionProbs, eventContext, if changed then 1 else 0) == 1
    if newSession then
      sessionHi = c.raw(r.sessionHi, 60)
      sessionLo = c.raw(r.sessionLo, 62)
      prevEvent = NO_EVENT
      prevEvent2 = NO_EVENT
    r.sessionHi = sessionHi
    r.sessionLo = sessionLo
    count(c, 0)

    // event_name: вероятности зависят от двух предыдущих событий сессии
    r.event = c.tree(eventProbs, (prevEvent * 10 + prevEvent2) * 16, 4, r.event)
    prevEvent2 = prevEvent
    prevEvent = r.event
    count(c, 1)

    codeTime(c, r, newSession)
    count(c, 2)

    // event_id: случайный UUID, не сжимается
    r.eventIdHi = c.raw(r.eventIdHi, 60)
    r.eventIdLo = c.raw(r.eventIdLo, 62)
    count(c, 3)

    // traffic_source: внутри сессии не меняется
    val sourceContext = (if newSession then 2 else 0) + source
    source = c.bit(sourceProbs, sourceContext, r.source)
    r.source = source
    count(c, 4)

    // event_metadata: набор полей полностью определяется событием
    r.event match
      case ADD_TO_CART =>
        r.m1 = c.number(productModel, 0, r.m1)
        r.m2 = c.number(quantityModel, 0, r.m2)
        r.m3 = c.number(priceModel, 0, r.m3)
      case SEARCH =>
        r.m1 = c.tree(keywordProbs, 0, 5, r.m1.toInt)
      case BOOKING =>
        r.m1 = c.bit(paymentProbs, 0, r.m1.toInt)
      case ADD_PROMO =>
        r.m1 = c.tree(promoProbs, 0, 3, r.m1.toInt)
        r.m2 = c.number(amountModel, 0, r.m2)
      case _ =>
    count(c, 5)

  private def codeTime(c: BitCoder, r: Row, newSession: Boolean): Unit =
    // 1. предсказание времени и вид строки (kind) для выбора вероятностей
    var kind = 0
    var predicted = sessionStart
    var stepSize = 0
    if !newSession then
      val firstGroupEvent = r.event == ADD_TO_CART || r.event == ADD_PROMO || r.event == BOOKING
      if group == 0 && !firstGroupEvent then startSecondGroup()
      if r.event == BOOKING then kind = 1
      else if lastTime == sessionStart then kind = 2
      else kind = 3
      predicted = lastTime + step
      // ошибка предсказания пропорциональна шагу, поэтому его длина — часть контекста
      stepSize = math.min(31, 64 - java.lang.Long.numberOfLeadingZeros(step))

    // 2. кодируется только ошибка предсказания
    val error = c.number(timeModel, kind * 32 + stepSize, zigzag(r.seconds - predicted))
    r.seconds = predicted + unzigzag(error)

    // 3. обновление состояния
    if newSession then
      sessionStart = r.seconds
      lastTime = r.seconds
      group = 0
      step = 0
      firstStep = 0
    else if r.event == BOOKING then
      if group == 0 then startSecondGroup()
    else
      if firstStep == 0 then firstStep = r.seconds - sessionStart
      step = r.seconds - lastTime
      lastTime = r.seconds

    // микросекунды почти всегда те же, что в предыдущей строке
    val microsContext = if newSession then 1 else 0
    val changed = c.bit(sameMicrosProbs, microsContext, if r.micros != micros then 1 else 0) == 1
    if changed then micros = c.raw(r.micros, 20).toInt
    r.micros = micros
