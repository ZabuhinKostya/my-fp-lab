package runner.bots

import runner.*

/**
 * «Жадібний збирач» — O(K).
 *
 * Розглядає лише БЕЗПЕЧНІ на найближчому зрізі дії (без самогубства) і обирає ту,
 * що дає найбільше монет: монета, яку збираємо одразу, плюс монети, що лежать
 * далі у смузі, куди ми потрапимо (з меншою вагою, бо до них ще треба добігти).
 */
class GreedyBot(seed: Long = 101L) extends CyberBot:

  override def name: String = "GreedyBot"

  /** Скільки зрізів після найближчого враховує «нюх» на монети. */
  private val CoinHorizon = 3

  override def decide(observation: Observation): Action =
    val lane = observation.hero.lane
    observation.upcoming match
      case Nil => Action.KeepRunning
      case next :: rest =>
        val ahead = rest.take(CoinHorizon)
        val candidates =
          for
            action      <- Physics.allActions
            (l, stance) <- Physics.outcome(action, lane).toList
            if Physics.isSafe(next, l, stance)
          yield action -> (Physics.coins(next, l, stance) * 2 + laneCoins(ahead, l))

        candidates
          .maxByOption(_._2) // за рівності — перша в allActions, тобто KeepRunning
          .map(_._1)
          .getOrElse(Action.KeepRunning)

  /** Сума всіх монет у смузі на кількох наступних зрізах. */
  private def laneCoins(slices: List[TunnelSlice], lane: Lane): Int =
    slices.map(s => Height.values.toList.flatMap(h => s.coinAt(lane, h)).sum).sum
