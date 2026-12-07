package rpg15

// Варіант 15 (n03): Гаманець та інвентар гравця в RPG.
// Контракт n04: slug = rpg_wallet, invariant = forbid_purchase_if_insufficient_gold.
//
//   LOOT          p1 gold  money_positive 5.00 .. 350.00
//   SHOP_BUY      p1 item  token,  p2 gold money_positive 25.00 .. 2500.00
//   QUEST_REWARD  p1 gold  money_positive 100.00 .. 5000.00,  p2 xp non_negative_int 50 .. 3500
//   DEATH_PENALTY (без полів), deathPenaltyPercent = 10

// ---------- Помилки парсингу (Left-колія) ----------

enum ParseError:
  case MalformedRow(expectedCols: Int, actualCols: Int)
  case EmptyEvent
  case UnknownEvent(code: String)
  case InvalidAmount(field: String, raw: String, reason: String)
  case InvalidXp(field: String, raw: String, reason: String)
  case InvalidToken(field: String, raw: String)
  case UnexpectedValue(column: String, raw: String)

  /** Назва типу помилки для звіту (MalformedRow, InvalidAmount, ...). */
  def kind: String = toString.takeWhile(_ != '(')

/** Помилка з контекстом рядка: номер рядка у файлі та сирий текст. */
final case class LineError(lineNo: Int, raw: String, error: ParseError)

// ---------- Бізнес-помилки (порушення інваріанту) ----------

enum BusinessError:
  case InsufficientGold(item: ItemId, price: Gold, available: Gold)

// ---------- Значення-об'єкти зі smart constructors ----------

/** Межі суми з контракту (у копійках, включно). */
final case class GoldRange(minCents: Long, maxCents: Long)

object Ranges:
  val Loot: GoldRange        = GoldRange(500, 35_000)        // 5.00 .. 350.00
  val ShopBuy: GoldRange     = GoldRange(2_500, 250_000)     // 25.00 .. 2500.00
  val QuestReward: GoldRange = GoldRange(10_000, 500_000)    // 100.00 .. 5000.00
  val XpMin = 50
  val XpMax = 3500

/** Золото, що зберігається в копійках (scale 2) без похибок Double.
  * Інваріант: значення ніколи не від'ємне.
  */
final case class Gold private (cents: Long):
  def +(other: Gold): Gold = Gold(cents + other.cents)

  /** Віднімання з перевіркою: None, якщо не вистачає. */
  def -(other: Gold): Option[Gold] =
    if other.cents <= cents then Some(Gold(cents - other.cents)) else None

  /** Відсоток із округленням вниз до копійки. */
  def percent(p: Int): Gold = Gold(cents * p / 100)

  def show: String = f"${cents / 100}.${cents % 100}%02d"

object Gold:
  val zero: Gold = new Gold(0)

  private val MoneyFormat = """-?\d{1,9}(\.\d{1,2})?""".r

  /** Для балансу (може бути 0). */
  def ofCents(cents: Long): Either[ParseError, Gold] =
    if cents >= 0 then Right(new Gold(cents))
    else Left(ParseError.InvalidAmount("gold", cents.toString, "negative"))

  /** money_positive: десяткове число, scale <= 2, > 0, у межах діапазону з контракту. */
  def parse(field: String, raw: String, range: GoldRange): Either[ParseError, Gold] =
    val s = raw.trim
    if !MoneyFormat.matches(s) then
      Left(ParseError.InvalidAmount(field, raw, "malformed"))
    else
      val cents = (BigDecimal(s) * 100).toLongExact
      if cents <= 0 then
        Left(ParseError.InvalidAmount(field, raw, "non-positive"))
      else if cents < range.minCents || cents > range.maxCents then
        Left(ParseError.InvalidAmount(field, raw, "out of range"))
      else Right(new Gold(cents))

/** Досвід (non_negative_int, 50 .. 3500 за контрактом). */
final case class Xp private (value: Int)

object Xp:
  private val IntFormat = """\d{1,10}""".r

  def parse(field: String, raw: String): Either[ParseError, Xp] =
    val s = raw.trim
    if !IntFormat.matches(s) then Left(ParseError.InvalidXp(field, raw, "malformed"))
    else
      s.toIntOption match
        case None => Left(ParseError.InvalidXp(field, raw, "overflow"))
        case Some(v) if v < Ranges.XpMin || v > Ranges.XpMax =>
          Left(ParseError.InvalidXp(field, raw, "out of range"))
        case Some(v) => Right(new Xp(v))

/** Ідентифікатор предмета (token: ^[A-Za-z0-9._-]{1,64}$). */
final case class ItemId private (value: String)

object ItemId:
  private val TokenFormat = """[A-Za-z0-9._-]{1,64}""".r

  def parse(field: String, raw: String): Either[ParseError, ItemId] =
    if TokenFormat.matches(raw) then Right(new ItemId(raw))
    else Left(ParseError.InvalidToken(field, raw))

// ---------- Доменні події ----------

enum DomainEvent:
  case Loot(gold: Gold)
  case ShopBuy(item: ItemId, price: Gold)
  case QuestReward(gold: Gold, xp: Xp)
  case DeathPenalty

// ---------- Стан ----------

final case class Purchase(item: ItemId, price: Gold)

final case class WalletState(
    gold: Gold,
    xp: Long,
    inventory: Map[ItemId, Int],
    lootTotal: Gold,
    questGoldTotal: Gold,
    spentTotal: Gold,
    penaltyTotal: Gold,
    purchases: Long,
    mostExpensivePurchase: Option[Purchase]
)

object WalletState:
  val empty: WalletState = WalletState(
    gold = Gold.zero,
    xp = 0L,
    inventory = Map.empty,
    lootTotal = Gold.zero,
    questGoldTotal = Gold.zero,
    spentTotal = Gold.zero,
    penaltyTotal = Gold.zero,
    purchases = 0L,
    mostExpensivePurchase = None
  )
