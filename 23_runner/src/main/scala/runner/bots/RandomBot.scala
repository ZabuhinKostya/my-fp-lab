package runner.bots

import runner.*

/**
 * Демонстраційний «випадковий» бот без scala.util.Random і без стану.
 * Псевдовипадковість — чиста функція від (seed, дистанція): на тих самих вхідних
 * даних бот завжди повертає ту саму дію, тож забіг повністю відтворюваний.
 * Захищений від самогубних ударів об зовнішні стіни тунелю.
 */
class RandomBot(seed: Long = 42L) extends CyberBot:

  override def name: String = "RandomWalkerBot"

  override def decide(observation: Observation): Action =
    val hero = observation.hero
    val safeLateralActions = hero.lane match
      case Lane.Left   => List(Action.KeepRunning, Action.KeepRunning, Action.Jump, Action.Duck, Action.MoveRight)
      case Lane.Right  => List(Action.KeepRunning, Action.KeepRunning, Action.Jump, Action.Duck, Action.MoveLeft)
      case Lane.Center => List(Action.KeepRunning, Action.KeepRunning, Action.Jump, Action.Duck, Action.MoveLeft, Action.MoveRight)

    val hash = (seed * 6364136223846793005L + hero.distance.toLong * 1442695040888963407L) >>> 33
    safeLateralActions((hash % safeLateralActions.length).toInt)
