package rpg15

// Варіант 15: Гаманець та інвентар гравця в RPG.
// Модель даних: значення-об'єкти, події та незмінний стан гравця.

/** Кількість золота. Інваріант: значення ніколи не буває від'ємним.
  * Конструктор приватний, створити Gold можна лише через Gold.of (з валідацією).
  */
final case class Gold private (value: Long):
  def +(other: Gold): Gold = Gold(value + other.value)

  /** Віднімання з перевіркою: None, якщо золота не вистачає. */
  def -(other: Gold): Option[Gold] =
    if other.value <= value then Some(Gold(value - other.value)) else None

  /** Відсоток від суми, округлення вниз (до цілої монети). */
  def percent(p: Int): Gold = Gold(value * p / 100)

  def isZero: Boolean = value == 0

object Gold:
  val zero: Gold = new Gold(0)

  def of(amount: Long): Either[GameError, Gold] =
    if amount >= 0 then Right(new Gold(amount))
    else Left(GameError.NegativeAmount(amount))

/** Предмет інвентарю. */
final case class Item(name: String)

/** Факт покупки у торговця (потрібен для аналітики). */
final case class Purchase(merchant: String, item: Item, price: Gold)

/** Події, що відбуваються з персонажем. */
enum GameEvent:
  /** Лут з монстра: золото та предмети. */
  case LootReceived(monster: String, gold: Gold, items: List[Item])
  /** Купівля спорядження у торговця (списання золота). */
  case ItemPurchased(merchant: String, item: Item, price: Gold)
  /** Нагорода за квест: бонусне золото та досвід. */
  case QuestCompleted(quest: String, gold: Gold, xp: Long)
  /** Поразка і відродження: штраф 10% золота. */
  case DefeatedAndRespawned

/** Помилки валідації. Невалідна подія не змінює стан. */
enum GameError:
  case NegativeAmount(amount: Long)
  case NegativeExperience(xp: Long)
  case EmptyName(field: String)
  case FreeItemPurchase(item: Item)
  case NotEnoughGold(required: Long, available: Long)

/** Поточний стан гравця. Аналітика підтримується інкрементально (O(1) на подію). */
final case class PlayerState(
    name: String,
    gold: Gold,
    xp: Long,
    inventory: Map[Item, Int],
    questGoldTotal: Gold,
    penaltyTotal: Gold,
    purchases: Vector[Purchase],
    history: Vector[GameEvent]
):
  /** Найдорожча покупка у торговця (якщо покупки були). */
  def mostExpensivePurchase: Option[Purchase] =
    purchases.maxByOption(_.price.value)

  def itemCount(item: Item): Int = inventory.getOrElse(item, 0)
