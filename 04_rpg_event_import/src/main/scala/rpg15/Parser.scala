package rpg15

import ParseError.*
import DomainEvent.*

/** Railway-парсер: рядок CSV => Either[LineError, DomainEvent]. Без винятків. */
object Parser:

  val Header: String = "event,p1,p2,p3,p4"
  val Columns: Int = 5

  /** Один рядок. lineNo — номер рядка у файлі (для аудиту). */
  def parseLine(lineNo: Int, line: String): Either[LineError, DomainEvent] =
    parseRow(line).left.map(err => LineError(lineNo, line, err))

  /** Пакет рядків даних (без заголовка) за один прохід через partitionMap.
    * firstLineNo = 2, бо рядок 1 у файлі — заголовок.
    */
  def parseBatch(lines: Seq[String], firstLineNo: Int = 2): (Vector[LineError], Vector[DomainEvent]) =
    lines.toVector.zipWithIndex.partitionMap { (line, i) => parseLine(firstLineNo + i, line) }

  /** Весь файл: пропускає заголовок, якщо він є. */
  def parseFile(lines: Seq[String]): (Vector[LineError], Vector[DomainEvent]) =
    if lines.headOption.exists(_.stripSuffix("\r").trim == Header) then parseBatch(lines.drop(1), 2)
    else parseBatch(lines, 1)

  private def parseRow(line: String): Either[ParseError, DomainEvent] =
    val cols = line.stripSuffix("\r").split(",", -1).toVector
    if cols.size != Columns then Left(MalformedRow(Columns, cols.size))
    else parseEvent(cols.head.trim, cols.tail)

  // p — вектор з 4 колонок p1..p4
  private def parseEvent(code: String, p: Vector[String]): Either[ParseError, DomainEvent] =
    code match
      case "" => Left(EmptyEvent)

      case "LOOT" =>
        for
          _    <- unused(p, from = 1)
          gold <- Gold.parse("gold", p(0), Ranges.Loot)
        yield Loot(gold)

      case "SHOP_BUY" =>
        for
          _     <- unused(p, from = 2)
          item  <- ItemId.parse("item", p(0))
          price <- Gold.parse("gold", p(1), Ranges.ShopBuy)
        yield ShopBuy(item, price)

      case "QUEST_REWARD" =>
        for
          _    <- unused(p, from = 2)
          gold <- Gold.parse("gold", p(0), Ranges.QuestReward)
          xp   <- Xp.parse("xp", p(1))
        yield QuestReward(gold, xp)

      case "DEATH_PENALTY" =>
        unused(p, from = 0).map(_ => DeathPenalty)

      case other => Left(UnknownEvent(other))

  /** Колонки, яких немає в контракті події, мають бути порожні. */
  private def unused(p: Vector[String], from: Int): Either[ParseError, Unit] =
    p.zipWithIndex.drop(from).find((v, _) => v.trim.nonEmpty) match
      case Some((v, i)) => Left(UnexpectedValue(s"p${i + 1}", v))
      case None         => Right(())
