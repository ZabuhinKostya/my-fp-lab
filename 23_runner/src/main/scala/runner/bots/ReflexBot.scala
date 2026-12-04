package runner.bots

import runner.*

/**
 * «Охоронець рефлексів» — O(1).
 *
 * Дивиться лише на найближчий зріз `observation.upcoming.head`
 * (саме в ньому герой опиниться на наступному тіку) і рятує життя:
 *   Low                 -> Jump
 *   Mid                 -> Duck або Jump (обираємо ту стійку, де є монета)
 *   High                -> KeepRunning (стрибати заборонено)
 *   Low + Mid           -> Jump
 *   Mid + High          -> Duck
 *   Low + High / стіна  -> маневр на сусідню смугу, де можна бігти
 * Жодного стану: результат залежить лише від observation.
 */
class ReflexBot(seed: Long = 202L) extends CyberBot:

  override def name: String = "ReflexBot"

  override def decide(observation: Observation): Action =
    observation.upcoming.headOption match
      case None       => Action.KeepRunning
      case Some(next) => Physics.guard(react(next, observation.hero.lane), observation.hero.lane)

  private def react(next: TunnelSlice, lane: Lane): Action =
    val low  = next.hasObstacleAt(lane, Height.Low)
    val mid  = next.hasObstacleAt(lane, Height.Mid)
    val high = next.hasObstacleAt(lane, Height.High)

    if !low && !mid then Action.KeepRunning
    else if low && !high then Action.Jump
    else if mid && !low && !high then
      // Mid: рятують і Duck, і Jump — беремо ту, що збирає монету
      if Physics.coins(next, lane, Stance.Jumping) > Physics.coins(next, lane, Stance.Ducking) then Action.Jump
      else Action.Duck
    else if mid && !low then Action.Duck
    else changeLane(next, lane)

  /** Сусідня смуга, куди можна забігти (Move завжди дає Running: потрібні вільні Low і Mid). */
  private def changeLane(next: TunnelSlice, lane: Lane): Action =
    val left  = lane.left.filter(l => Physics.isSafe(next, l, Stance.Running)).map(_ => Action.MoveLeft)
    val right = lane.right.filter(l => Physics.isSafe(next, l, Stance.Running)).map(_ => Action.MoveRight)
    left.orElse(right).getOrElse(Action.KeepRunning)
