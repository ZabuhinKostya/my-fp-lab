package rpg15

import DomainEvent.*
import BusinessError.*

/** Результат згортки журналу: стан + статистика відхилених бізнес-операцій. */
final case class FoldResult(
    state: WalletState,
    rejectedPurchases: Long,
    rejectionSamples: Vector[BusinessError]
)

/** Чиста бізнес-логіка гаманця. */
object Wallet:

  val DeathPenaltyPercent: Int = 10   // constants.deathPenaltyPercent з контракту
  private val MaxSamples = 5

  /** Одна подія. Invariant forbid_purchase_if_insufficient_gold:
    * покупка без достатнього золота => Left, стан не змінюється.
    */
  def applyEvent(s: WalletState, e: DomainEvent): Either[BusinessError, WalletState] =
    e match
      case Loot(gold) =>
        Right(s.copy(gold = s.gold + gold, lootTotal = s.lootTotal + gold))

      case ShopBuy(item, price) =>
        (s.gold - price) match
          case None => Left(InsufficientGold(item, price, s.gold))
          case Some(rest) =>
            val newMax =
              if s.mostExpensivePurchase.forall(_.price.cents < price.cents) then Some(Purchase(item, price))
              else s.mostExpensivePurchase
            Right(s.copy(
              gold = rest,
              spentTotal = s.spentTotal + price,
              inventory = s.inventory.updated(item, s.inventory.getOrElse(item, 0) + 1),
              purchases = s.purchases + 1,
              mostExpensivePurchase = newMax
            ))

      case QuestReward(gold, xp) =>
        Right(s.copy(
          gold = s.gold + gold,
          xp = s.xp + xp.value,
          questGoldTotal = s.questGoldTotal + gold
        ))

      case DeathPenalty =>
        val penalty = s.gold.percent(DeathPenaltyPercent)
        val rest = (s.gold - penalty).getOrElse(Gold.zero) // penalty <= gold завжди
        Right(s.copy(gold = rest, penaltyTotal = s.penaltyTotal + penalty))

  /** fold по валідних подіях. Заборонена покупка не зупиняє імпорт:
    * вона відкидається, рахується та (перші кілька) зберігається як приклад.
    */
  def fold(events: Seq[DomainEvent], initial: WalletState = WalletState.empty): FoldResult =
    events.foldLeft(FoldResult(initial, 0L, Vector.empty)) { (acc, e) =>
      applyEvent(acc.state, e) match
        case Right(next) => acc.copy(state = next)
        case Left(err) =>
          acc.copy(
            rejectedPurchases = acc.rejectedPurchases + 1,
            rejectionSamples =
              if acc.rejectionSamples.size < MaxSamples then acc.rejectionSamples :+ err
              else acc.rejectionSamples
          )
    }

/** Перевірки інваріантів на підсумковому стані. */
object Invariants:

  def check(s: WalletState): Either[String, Unit] =
    val expected =
      s.lootTotal.cents + s.questGoldTotal.cents - s.spentTotal.cents - s.penaltyTotal.cents
    if s.gold.cents < 0 then Left(s"Від'ємний баланс: ${s.gold.show}")
    else if s.gold.cents != expected then
      Left(s"Баланс ${s.gold.show} не дорівнює надходження - витрати - штрафи ($expected коп.)")
    else if s.inventory.values.sum.toLong != s.purchases then
      Left("Кількість предметів в інвентарі не збігається з кількістю покупок")
    else Right(())
