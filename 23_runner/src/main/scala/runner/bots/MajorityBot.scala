package runner.bots

import runner.*

/**
 * Ансамблевий автопілот MISD: один незмінний Observation -> три незалежні боти -> арбітр.
 *
 * Виправлено обидві пастки стартового шаблону (практика p06):
 *  1. Safety Veto ДО підрахунку голосів:
 *       а) відсіюємо дії, що гарантовано б'ють героя об перешкоду на найближчому зрізі;
 *       б) відсіюємо дії, після яких граф досяжності StrategicBot коротший за найкращий
 *          (зв'язані пастки t+1 -> t+2); під тиском часу — ще й дії, після яких
 *          аварійний KeepRunning (fallback Engine при таймауті) частіше вбиває героя.
 *     Голоси за заборонені дії просто не рахуються.
 *  2. Нічия 1 : 1 : 1 — вирішує не перший у списку (GreedyBot), а пріоритет безпеки:
 *     StrategicBot > ReflexBot > GreedyBot.
 *
 * Backpressure: при малому timeBudgetNanos опитування трьох ботів пропускаємо
 * і відповідаємо швидким стратегом на 3 зрізи.
 */
class MajorityBot(val bots: List[CyberBot]) extends CyberBot:

  def this(seed: Long = 2026L) = this(List(
    new GreedyBot(seed + 101L),
    new ReflexBot(seed + 202L),
    new StrategicBot(seed + 303L)
  ))

  override def name: String = "MajorityEnsembleBot"

  override def decide(observation: Observation): Action =
    val lane = observation.hero.lane

    if observation.timeBudgetNanos < MajorityBot.FastPathBudgetNanos then
      // Швидка евристика під тиском часу: без голосування, лише короткий граф досяжності
      StrategicBot.bestAction(lane, observation.upcoming.take(3), robust = true)
    else
      val allowed = MajorityBot.allowedActions(observation)

      // MISD: кожен бот отримує той самий незмінний observation
      val votes      = bots.map(bot => bot -> bot.decide(observation))
      val validVotes = votes.filter((_, action) => allowed.contains(action)) // вето до підрахунку

      val counts = validVotes.groupBy(_._2).view.mapValues(_.size).toMap

      counts.maxByOption(_._2) match
        case Some((winner, n)) if n >= 2 => winner // кворум 2 з 3 або 3 з 3
        case _ =>
          // Нічия 1:1:1 (або лише один допустимий голос): пріоритет безпечних ботів
          validVotes
            .sortBy((bot, _) => MajorityBot.priority(bot))
            .headOption
            .map(_._2)
            .getOrElse(allowed.headOption.getOrElse(Action.KeepRunning))

object MajorityBot:

  /** Нижче цього бюджету (400 мкс) голосування вимикається. */
  val FastPathBudgetNanos: Long = 400_000L

  /** Пріоритет у нічиїй: менше число — важливіший голос. */
  def priority(bot: CyberBot): Int =
    bot match
      case _: StrategicBot => 0
      case _: ReflexBot    => 1
      case _: GreedyBot    => 3
      case _               => 2

  /** Дії, які пройшли фільтр безпеки (вето). */
  def allowedActions(observation: Observation): List[Action] =
    val lane = observation.hero.lane
    observation.upcoming match
      case Nil => List(Action.KeepRunning)
      case next :: _ =>
        // а) вето на гарантоване зіткнення на найближчому зрізі
        val safe = Physics.allActions.filter(a => Physics.isSafeAction(next, lane, a))

        // б) вето на зв'язані пастки: лишаємо дії з найдовшим виживанням у графі досяжності;
        //    під тиском часу — ще й найстійкіші до таймауту (аварійного KeepRunning)
        val budget = observation.timeBudgetNanos
        val robust = StrategicBot.underPressure(budget)
        val scored = StrategicBot.scoreActions(lane, observation.upcoming.take(StrategicBot.depthFor(budget)), robust)
          .filter((a, _) => safe.contains(a))
        def key(plan: StrategicBot.Plan): (Int, Int) = (plan.survived, if robust then plan.fallbacks else 0)
        val best   = scored.map((_, plan) => key(plan)).maxOption
        val noTrap = scored.collect { case (a, plan) if best.contains(key(plan)) => a }

        if noTrap.nonEmpty then noTrap else safe
