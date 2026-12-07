package rpg15

import GameEvent.*
import GameError.*

/** Чиста логіка обробки подій: (стан, подія) => Either[помилка, новий стан].
  * Жодних var, жодних винятків, жодного вводу-виводу.
  */
object Game:

  val RespawnPenaltyPercent: Int = 10

  def start(name: String): Either[GameError, PlayerState] =
    nonEmpty(name, "player").map { n =>
      PlayerState(
        name = n,
        gold = Gold.zero,
        xp = 0,
        inventory = Map.empty,
        questGoldTotal = Gold.zero,
        penaltyTotal = Gold.zero,
        purchases = Vector.empty,
        history = Vector.empty
      )
    }

  /** Обробка однієї події. При помилці стан не змінюється. */
  def handle(state: PlayerState, event: GameEvent): Either[GameError, PlayerState] =
    transition(state, event).map(s => s.copy(history = s.history :+ event))

  private def transition(state: PlayerState, event: GameEvent): Either[GameError, PlayerState] =
    event match
      case LootReceived(monster, gold, items) =>
        for _ <- nonEmpty(monster, "monster")
        yield state.copy(
          gold = state.gold + gold,
          inventory = items.foldLeft(state.inventory)(addItem)
        )

      case ItemPurchased(merchant, item, price) =>
        for
          _ <- nonEmpty(merchant, "merchant")
          _ <- nonEmpty(item.name, "item")
          _ <- Either.cond(!price.isZero, (), FreeItemPurchase(item))
          rest <- (state.gold - price).toRight(NotEnoughGold(price.value, state.gold.value))
        yield state.copy(
          gold = rest,
          inventory = addItem(state.inventory, item),
          purchases = state.purchases :+ Purchase(merchant, item, price)
        )

      case QuestCompleted(quest, gold, xp) =>
        for
          _ <- nonEmpty(quest, "quest")
          _ <- Either.cond(xp >= 0, (), NegativeExperience(xp))
        yield state.copy(
          gold = state.gold + gold,
          xp = state.xp + xp,
          questGoldTotal = state.questGoldTotal + gold
        )

      case DefeatedAndRespawned =>
        val penalty = respawnPenalty(state.gold)
        // penalty <= gold завжди, тому віднімання безпечне; баланс не стає від'ємним
        val rest = (state.gold - penalty).getOrElse(Gold.zero)
        Right(state.copy(gold = rest, penaltyTotal = state.penaltyTotal + penalty))

  /** Відтворення стану з послідовності подій. Зупиняється на першій помилці. */
  def replay(initial: PlayerState, events: Seq[GameEvent]): Either[GameError, PlayerState] =
    events.foldLeft[Either[GameError, PlayerState]](Right(initial)) { (acc, e) =>
      acc.flatMap(handle(_, e))
    }

  def respawnPenalty(gold: Gold): Gold = gold.percent(RespawnPenaltyPercent)

  private def addItem(inv: Map[Item, Int], item: Item): Map[Item, Int] =
    inv.updated(item, inv.getOrElse(item, 0) + 1)

  private def nonEmpty(s: String, field: String): Either[GameError, String] =
    if s.trim.nonEmpty then Right(s.trim) else Left(EmptyName(field))
