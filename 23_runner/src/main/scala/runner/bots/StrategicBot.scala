package runner.bots

import runner.*
import runner.bots.Physics.SliceView

/**
 * «Стратег горизонту» — граф досяжності на кілька зрізів уперед.
 *
 * Вершина графа — смуга героя перед зрізом k. Ребро — дія з Physics.allActions,
 * дозволена фізикою Engine (Move змінює смугу на 1 і ставить Running; змінити смугу
 * і стрибнути одночасно неможливо). Ребро існує, лише якщо на зрізі k немає зіткнення.
 *
 * Для кожної вершини рахуємо найкращий план Plan(survived, coins):
 *   1) спершу максимізуємо кількість зрізів, які вдається пройти (виживання),
 *   2) потім — суму монет на цьому шляху.
 * Під тиском часу (Backpressure) між 1) і 2) додається ще критерій «стійкості»:
 * скільки разів на шляху аварійний KeepRunning (його ставить Engine при таймауті)
 * теж був би безпечним. Так одиночний таймаут рідше вбиває героя.
 * Рахуємо з кінця горизонту до початку (foldRight) — це динамічне програмування:
 * O(глибина × 3 смуги × 5 дій) замість експоненційного перебору 5^глибина.
 *
 * Глибина залежить від observation.timeBudgetNanos (Backpressure).
 */
class StrategicBot(seed: Long = 303L) extends CyberBot:

  override def name: String = "StrategicBot"

  override def decide(observation: Observation): Action =
    val budget = observation.timeBudgetNanos
    StrategicBot.bestAction(
      observation.hero.lane,
      observation.upcoming.take(StrategicBot.depthFor(budget)),
      StrategicBot.underPressure(budget)
    )

object StrategicBot:

  /**
   * Оцінка шляху: скільки зрізів пройдено, на скількох із них аварійний KeepRunning
   * теж був би безпечним, і скільки монет зібрано.
   */
  final case class Plan(survived: Int, fallbacks: Int, coins: Int):
    /** Лексикографічне порівняння: виживання > (під тиском часу) стійкість > монети. */
    def better(that: Plan, robust: Boolean): Boolean =
      if survived != that.survived then survived > that.survived
      else if robust && fallbacks != that.fallbacks then fallbacks > that.fallbacks
      else coins > that.coins

  /** Найкращі плани для кожної з трьох смуг. */
  final case class LanePlans(left: Plan, center: Plan, right: Plan):
    def apply(lane: Lane): Plan = lane match
      case Lane.Left   => left
      case Lane.Center => center
      case Lane.Right  => right

  private val Dead = Plan(0, 0, 0)
  private val End  = LanePlans(Dead, Dead, Dead)

  /**
   * Backpressure: чим менше часу на тік, тим коротший горизонт.
   * Мінімум — 3 зрізи, щоб і далі бачити пастки t+1 -> t+2.
   */
  def depthFor(budgetNanos: Long): Int =
    if budgetNanos >= 2_000_000L then 9
    else if budgetNanos >= 300_000L then 6
    else 3

  /** Менше 5 мс на тік — вмикаємо критерій стійкості до таймаутів. */
  def underPressure(budgetNanos: Long): Boolean = budgetNanos < 5_000_000L

  /** Найкраща дія з поточної смуги. За рівності — перша в Physics.allActions. */
  def bestAction(lane: Lane, slices: List[TunnelSlice], robust: Boolean): Action =
    scoreActions(lane, slices, robust)
      .foldLeft(Option.empty[(Action, Plan)]) {
        case (None, candidate)                                               => Some(candidate)
        case (Some(best), candidate) if candidate._2.better(best._2, robust) => Some(candidate)
        case (keep, _)                                                       => keep
      }
      .map(_._1)
      .getOrElse(Action.KeepRunning)

  /** Оцінка кожної допустимої (в межах тунелю) дії з поточної смуги. */
  def scoreActions(lane: Lane, slices: List[TunnelSlice], robust: Boolean): List[(Action, Plan)] =
    slices.map(Physics.view) match
      case Nil => List(Action.KeepRunning -> Dead)
      case first :: rest =>
        val future = rest.foldRight(End)((view, next) => layer(view, next, robust))
        Physics.allActions
          .filter(a => Physics.outcome(a, lane).isDefined)
          .map(a => a -> step(a, lane, first, future))

  /** Один шар DP: найкращий план для кожної смуги перед зрізом `view`. */
  private def layer(view: SliceView, next: LanePlans, robust: Boolean): LanePlans =
    LanePlans(
      best(Lane.Left, view, next, robust),
      best(Lane.Center, view, next, robust),
      best(Lane.Right, view, next, robust)
    )

  private def best(lane: Lane, view: SliceView, next: LanePlans, robust: Boolean): Plan =
    Physics.allActions.foldLeft(Dead) { (acc, a) =>
      val p = step(a, lane, view, next)
      if p.better(acc, robust) then p else acc
    }

  /** Одне ребро графа: дія `action` зі смуги `lane` на зріз `view`. */
  private def step(action: Action, lane: Lane, view: SliceView, next: LanePlans): Plan =
    Physics.outcome(action, lane) match
      case Some((l, stance)) if view(l).safe(stance) =>
        val rest     = next(l)
        val fallback = if view(lane).runOk then 1 else 0 // чи врятував би KeepRunning на цьому зрізі
        Plan(rest.survived + 1, rest.fallbacks + fallback, rest.coins + view(l).coins(stance))
      case _ => Dead
