package runner.bots

import runner.*

/**
 * ReflexBot — Етап 1 наскрізного проєкту.
 *
 * Рішення складається з двох шарів:
 *  1. Правила реакції на найближчий зріз `observation.upcoming.head`:
 *       Low  (0)        -> Jump
 *       Mid  (1)        -> Duck
 *       High (2)        -> KeepRunning (стрибати заборонено)
 *       Low + High / стіна -> маневр на сусідню безпечну смугу
 *  2. Страховка: короткий перебір дій на кілька зрізів уперед. Якщо дія за правилами
 *     через 2–3 тіки заводить у глухий кут, бот заздалегідь обирає іншу безпечну дію
 *     (найчастіше — перехід на смугу).
 *
 * Невалідні рухи за межі тунелю відсікаються: MoveLeft лише з Center/Right,
 * MoveRight лише з Left/Center, інакше — KeepRunning.
 */
class ReflexBot(seed: Long = 202L) extends CyberBot:

  override def name: String = "ReflexBot"

  /** На скільки зрізів уперед перевіряємо, що обрана дія не веде в глухий кут. */
  private val Horizon = 6

  override def decide(observation: Observation): Action =
    val lane     = observation.hero.lane
    val upcoming = observation.upcoming

    upcoming match
      case Nil => Action.KeepRunning
      case next :: rest =>
        val rule = ruleAction(next, lane, rest.headOption)

        // Спершу пробуємо дію за правилами, потім решту — за нічиєї виграє правило.
        val candidates =
          (rule :: List(Action.KeepRunning, Action.Jump, Action.Duck, Action.MoveLeft, Action.MoveRight)).distinct

        val best = candidates
          .flatMap(action => outcome(action, lane).map(result => action -> result))
          .maxByOption { case (_, (newLane, newStance)) =>
            if isSafe(next, newLane, newStance) then 1 + survive(newLane, rest, Horizon - 1)
            else 0
          }
          .map(_._1)
          .getOrElse(rule)

        guard(best, lane)

  // ---------------------------------------------------------------------------
  // 1. Правила реакції на найближчий зріз
  // ---------------------------------------------------------------------------

  private def ruleAction(next: TunnelSlice, lane: Lane, after: Option[TunnelSlice]): Action =
    val low  = next.hasObstacleAt(lane, Height.Low)
    val mid  = next.hasObstacleAt(lane, Height.Mid)
    val high = next.hasObstacleAt(lane, Height.High)

    if !low && !mid then Action.KeepRunning // порожньо або тільки High: біг проходить під балкою
    else if low && !high then Action.Jump   // Low (або Low + Mid): перестрибуємо
    else if mid && !low then Action.Duck    // Mid (або Mid + High): пригинаємось
    else changeLane(next, lane, after)      // Low + High або глуха стіна: лише маневр

  /** Сусідня смуга, куди можна забігти (вільні Low і Mid); краща та, що прохідна й на наступному зрізі. */
  private def changeLane(next: TunnelSlice, lane: Lane, after: Option[TunnelSlice]): Action =
    val options = List(
      lane.left.map(l => Action.MoveLeft -> l),
      lane.right.map(l => Action.MoveRight -> l)
    ).flatten.filter { case (_, l) => isSafe(next, l, Stance.Running) }

    def passableLater(l: Lane): Boolean =
      after.forall(slice => Stance.values.exists(st => isSafe(slice, l, st)))

    options
      .sortBy { case (_, l) => if passableLater(l) then 0 else 1 }
      .headOption
      .map(_._1)
      .getOrElse(Action.KeepRunning)

  // ---------------------------------------------------------------------------
  // 2. Модель фізики (як у Engine) та короткий пошук уперед
  // ---------------------------------------------------------------------------

  /** Куди потрапить герой після дії: нова смуга та стійка. None — рух за межі тунелю. */
  private def outcome(action: Action, lane: Lane): Option[(Lane, Stance)] =
    action match
      case Action.MoveLeft    => lane.left.map(l => (l, Stance.Running))
      case Action.MoveRight   => lane.right.map(l => (l, Stance.Running))
      case Action.Jump        => Some((lane, Stance.Jumping))
      case Action.Duck        => Some((lane, Stance.Ducking))
      case Action.KeepRunning => Some((lane, Stance.Running))

  /** Ті самі правила зіткнень, що й в Engine. */
  private def isSafe(slice: TunnelSlice, lane: Lane, stance: Stance): Boolean =
    val low  = slice.hasObstacleAt(lane, Height.Low)
    val mid  = slice.hasObstacleAt(lane, Height.Mid)
    val high = slice.hasObstacleAt(lane, Height.High)
    stance match
      case Stance.Running => !low && !mid // біг займає Low і Mid
      case Stance.Jumping => !high        // стрибок — лише High
      case Stance.Ducking => !low         // присід — лише Low

  /** Скільки наступних зрізів можна пройти, стартуючи зі смуги `lane` (не більше depth). */
  private def survive(lane: Lane, slices: List[TunnelSlice], depth: Int): Int =
    slices match
      case Nil => 0
      case _ if depth == 0 => 0
      case slice :: rest =>
        val results =
          for
            action             <- Action.values.toList
            (newLane, stance)  <- outcome(action, lane).toList
            if isSafe(slice, newLane, stance)
          yield 1 + survive(newLane, rest, depth - 1)
        results.maxOption.getOrElse(0)

  // ---------------------------------------------------------------------------
  // Захист від невалідних рухів за межі тунелю
  // ---------------------------------------------------------------------------

  private def guard(action: Action, lane: Lane): Action =
    (action, lane) match
      case (Action.MoveLeft, Lane.Center | Lane.Right) => Action.MoveLeft
      case (Action.MoveRight, Lane.Left | Lane.Center) => Action.MoveRight
      case (Action.MoveLeft | Action.MoveRight, _)      => Action.KeepRunning
      case (other, _)                                  => other
