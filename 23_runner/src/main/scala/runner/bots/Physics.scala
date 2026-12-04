package runner.bots

import runner.*

/**
 * Чисте функціональне ядро фізики для всіх ботів.
 *
 * Тут продубльовано ЛИШЕ правила Engine.scala (зіткнення, збір монет, переходи),
 * але без жодного стану: кожна функція залежить тільки від своїх аргументів.
 */
object Physics:

  /** Порядок також задає пріоритет за рівності оцінок: спершу «нічого не роби». */
  val allActions: List[Action] =
    List(Action.KeepRunning, Action.Jump, Action.Duck, Action.MoveLeft, Action.MoveRight)

  /**
   * Перехід як у Engine: куди потрапить герой після дії.
   * MoveLeft/MoveRight зсувають на 1 смугу і ЗАВЖДИ ставлять Running.
   * None — рух за межі тунелю.
   */
  def outcome(action: Action, lane: Lane): Option[(Lane, Stance)] =
    action match
      case Action.MoveLeft    => lane.left.map(l => (l, Stance.Running))
      case Action.MoveRight   => lane.right.map(l => (l, Stance.Running))
      case Action.Jump        => Some((lane, Stance.Jumping))
      case Action.Duck        => Some((lane, Stance.Ducking))
      case Action.KeepRunning => Some((lane, Stance.Running))

  /** Правила зіткнень Engine: Running = Low+Mid, Jumping = High, Ducking = Low. */
  def isSafe(slice: TunnelSlice, lane: Lane, stance: Stance): Boolean =
    stance match
      case Stance.Running => !slice.hasObstacleAt(lane, Height.Low) && !slice.hasObstacleAt(lane, Height.Mid)
      case Stance.Jumping => !slice.hasObstacleAt(lane, Height.High)
      case Stance.Ducking => !slice.hasObstacleAt(lane, Height.Low)

  /** Скільки очок монет збере герой у цій смузі та стійці (як у Engine). */
  def coins(slice: TunnelSlice, lane: Lane, stance: Stance): Int =
    stance match
      case Stance.Running =>
        slice.coinAt(lane, Height.Low).getOrElse(0) + slice.coinAt(lane, Height.Mid).getOrElse(0)
      case Stance.Jumping => slice.coinAt(lane, Height.High).getOrElse(0)
      case Stance.Ducking => slice.coinAt(lane, Height.Low).getOrElse(0)

  /** Дія не веде до зіткнення на зрізі `slice`. */
  def isSafeAction(slice: TunnelSlice, lane: Lane, action: Action): Boolean =
    outcome(action, lane).exists((l, st) => isSafe(slice, l, st))

  /**
   * Компактний незмінний знімок однієї смуги зрізу: що можна і скільки монет.
   * Рахується один раз на зріз, щоб пошук не звертався до Map на кожному кроці.
   */
  final case class Cell(runOk: Boolean, jumpOk: Boolean, duckOk: Boolean,
                        runCoins: Int, jumpCoins: Int, duckCoins: Int):
    def safe(stance: Stance): Boolean = stance match
      case Stance.Running => runOk
      case Stance.Jumping => jumpOk
      case Stance.Ducking => duckOk
    def coins(stance: Stance): Int = stance match
      case Stance.Running => runCoins
      case Stance.Jumping => jumpCoins
      case Stance.Ducking => duckCoins

  /** Знімок усього зрізу: три смуги. */
  final case class SliceView(left: Cell, center: Cell, right: Cell):
    def apply(lane: Lane): Cell = lane match
      case Lane.Left   => left
      case Lane.Center => center
      case Lane.Right  => right

  def cell(slice: TunnelSlice, lane: Lane): Cell =
    // рівно три звернення до Map на смугу
    val low  = slice.itemAt(lane, Height.Low)
    val mid  = slice.itemAt(lane, Height.Mid)
    val high = slice.itemAt(lane, Height.High)
    def blocked(item: CellItem): Boolean = item == CellItem.Obstacle
    def value(item: CellItem): Int = item match
      case CellItem.Coin(v) => v
      case _                => 0
    Cell(
      runOk = !blocked(low) && !blocked(mid),
      jumpOk = !blocked(high),
      duckOk = !blocked(low),
      runCoins = value(low) + value(mid),
      jumpCoins = value(high),
      duckCoins = value(low)
    )

  def view(slice: TunnelSlice): SliceView =
    SliceView(cell(slice, Lane.Left), cell(slice, Lane.Center), cell(slice, Lane.Right))

  /** Межі тунелю: MoveLeft лише з Center/Right, MoveRight лише з Left/Center. */
  def guard(action: Action, lane: Lane): Action =
    (action, lane) match
      case (Action.MoveLeft, Lane.Center | Lane.Right) => Action.MoveLeft
      case (Action.MoveRight, Lane.Left | Lane.Center) => Action.MoveRight
      case (Action.MoveLeft | Action.MoveRight, _)      => Action.KeepRunning
      case (other, _)                                  => other
