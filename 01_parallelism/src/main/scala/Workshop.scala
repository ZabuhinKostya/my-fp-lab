import scala.collection.parallel.CollectionConverters._

object Workshop:

  // --- 1. Рівні ризику ---
  sealed trait RiskLevel
  case object HighRisk   extends RiskLevel
  case object MediumRisk extends RiskLevel
  case object LowRisk    extends RiskLevel

  // Чиста функція: if-else як вираз, без var і без return
  def categorize(amount: Double): RiskLevel =
    if amount > 80.0 then HighRisk
    else if amount > 50.0 then MediumRisk
    else LowRisk

  // --- 2. Коефіцієнти ---
  def getMultiplier(level: RiskLevel): Double =
    if level == HighRisk then 1.5
    else if level == MediumRisk then 1.2
    else 1.0

  // --- 3a. Демонстрація race condition (НЕ використовувати в рішенні) ---
  // Кілька потоків одночасно читають і записують спільну змінну totalRisk.
  // Операція "+=" не атомарна (read -> add -> write), тому частина оновлень
  // губиться, і результат від запуску до запуску різний та неправильний.
  def racyTotal(data: Seq[Double]): Double =
    var totalRisk = 0.0
    data.par.foreach { amount =>
      if amount > 50.0 then
        totalRisk += amount * getMultiplier(categorize(amount))
    }
    totalRisk

  // --- 3b. Чисте рішення: filter -> map -> sum, без спільного стану ---
  def totalRisk(data: Seq[Double]): Double =
    data.par
      .filter(amount => amount > 50.0)
      .map(amount => amount * getMultiplier(categorize(amount)))
      .sum

  val data: Seq[Double] = (1 to 100).map(_.toDouble)

  @main def runWorkshop(): Unit =
    println("Race condition (5 запусків):")
    (1 to 5).foreach(i => println(f"  запуск $i: ${racyTotal(data)}%.1f"))
    println(f"Чистий pipeline: ${totalRisk(data)}%.1f")

  // Щоб працювало sbt "runMain Workshop"
  def main(args: Array[String]): Unit = runWorkshop()
