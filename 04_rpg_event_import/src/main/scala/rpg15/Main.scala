package rpg15

import scala.io.Source
import scala.util.Using

// Введення-виведення лише тут. Вся логіка — у чистих Parser / Wallet / Invariants.
@main def importLog(args: String*): Unit =
  val path = args.headOption.getOrElse("testdata/variant_15_rpg_wallet.csv")

  Using(Source.fromFile(path, "UTF-8"))(_.getLines().toVector) match
    case scala.util.Failure(e) =>
      println(s"Не вдалося прочитати файл $path: ${e.getMessage}")

    case scala.util.Success(lines) =>
      val t0 = System.nanoTime()
      val (errors, events) = Parser.parseFile(lines)
      val result = Wallet.fold(events)
      val ms = (System.nanoTime() - t0) / 1_000_000
      val s = result.state

      println(s"Файл: $path")
      println(s"Рядків даних: ${errors.size + events.size}, валідних: ${events.size}, відкинуто парсером: ${errors.size}")
      println(f"Частка зіпсованих рядків: ${errors.size * 100.0 / math.max(1, errors.size + events.size)}%.2f%%")
      println("Помилки за типами:")
      errors.groupMapReduce(_.error.kind)(_ => 1)(_ + _).toList.sortBy(-_._2)
        .foreach((k, n) => println(s"  $k: $n"))
      println("Приклади помилок:")
      errors.take(5).foreach(e => println(s"  рядок ${e.lineNo}: '${e.raw}' -> ${e.error}"))

      println()
      println(s"Поточний запас золота: ${s.gold.show}")
      println(s"Золото за всі квести: ${s.questGoldTotal.show}")
      println(s"Найдорожча покупка: ${s.mostExpensivePurchase.map(p => s"${p.item.value} (${p.price.show})").getOrElse("немає")}")
      println(s"Досвід: ${s.xp}")
      println(s"Успішних покупок: ${s.purchases}, втрачено на штрафах: ${s.penaltyTotal.show}")
      println(s"Заборонених покупок (не вистачало золота): ${result.rejectedPurchases}")
      println(s"Інваріант: ${Invariants.check(s).fold(err => s"ПОРУШЕНО — $err", _ => "OK")}")
      println(s"Час парсингу + згортки: $ms мс")
