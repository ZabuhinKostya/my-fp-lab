package rpg15

import org.scalatest.funsuite.AnyFunSuite
import scala.io.Source
import scala.util.Using
import ParseError.*
import DomainEvent.*
import BusinessError.*

class ImportSpec extends AnyFunSuite:

  private def gold(raw: String): Gold = Gold.parse("gold", raw, GoldRange(1, Long.MaxValue)).toOption.get
  private def item(raw: String): ItemId = ItemId.parse("item", raw).toOption.get
  private def err(line: String): ParseError = Parser.parseLine(1, line).left.toOption.get.error

  // ---------- 1. Сценарій на короткій послідовності ----------

  test("Сценарій: лут -> квест -> покупки -> смерть -> лут -> підсумкові розрахунки"):
    val lines = List(
      "event,p1,p2,p3,p4",
      "LOOT,50.00,,,",                    // 50.00
      "QUEST_REWARD,1000.00,500,,",       // 1050.00
      "SHOP_BUY,HealthPotion,120.50,,",   // 929.50
      "SHOP_BUY,ElixirOfStrength,300.00,,", // 629.50
      "DEATH_PENALTY,,,,",                // 629.50 - 62.95 = 566.55
      "LOOT,20.00,,,"                     // 586.55
    )
    val (errors, events) = Parser.parseFile(lines)
    assert(errors.isEmpty)
    assert(events.size == 6)

    val result = Wallet.fold(events)
    val s = result.state
    assert(s.gold.show == "586.55")
    assert(s.questGoldTotal.show == "1000.00")
    assert(s.penaltyTotal.show == "62.95")
    assert(s.xp == 500)
    assert(s.mostExpensivePurchase.map(_.item.value).contains("ElixirOfStrength"))
    assert(s.mostExpensivePurchase.map(_.price.show).contains("300.00"))
    assert(result.rejectedPurchases == 0)
    assert(Invariants.check(s) == Right(()))

  // ---------- 2. Граничні випадки: невалідні рядки ----------

  test("Невалідні рядки потрапляють у Left з правильним типом помилки"):
    assert(err("NOT_AN_EVENT,1.00,,,") == UnknownEvent("NOT_AN_EVENT"))
    assert(err(",50.00,,,") == EmptyEvent)
    assert(err("LOOT,50.00") == MalformedRow(5, 2))
    assert(err("LOOT,50.00,,,,EXTRA") == MalformedRow(5, 6))
    assert(err("LOOT,12,34,,") == UnexpectedValue("p2", "34"))
    assert(err("LOOT,0,,,") == InvalidAmount("gold", "0", "non-positive"))
    assert(err("LOOT,-0.01,,,") == InvalidAmount("gold", "-0.01", "non-positive"))
    assert(err("LOOT,NaN,,,") == InvalidAmount("gold", "NaN", "malformed"))
    assert(err("LOOT,1.2.3,,,") == InvalidAmount("gold", "1.2.3", "malformed"))
    assert(err("LOOT,1000.00,,,") == InvalidAmount("gold", "1000.00", "out of range"))
    assert(err("SHOP_BUY,bad token,100.00,,") == InvalidToken("item", "bad token"))
    assert(err("SHOP_BUY,,100.00,,") == InvalidToken("item", ""))
    assert(err("QUEST_REWARD,200.00,3.5,,") == InvalidXp("xp", "3.5", "malformed"))
    assert(err("QUEST_REWARD,200.00,1e3,,") == InvalidXp("xp", "1e3", "malformed"))
    assert(err("DEATH_PENALTY,5.00,,,") == UnexpectedValue("p1", "5.00"))

  test("Пакетна обробка: зіпсований рядок не зупиняє імпорт, номери рядків збережені"):
    val (errors, events) = Parser.parseFile(List(
      "event,p1,p2,p3,p4",
      "LOOT,10.00,,,",
      "NOT_AN_EVENT,10.00,,,",
      "LOOT,abc,,,",
      "DEATH_PENALTY,,,,"
    ))
    assert(events == Vector(Loot(gold("10.00")), DeathPenalty))
    assert(errors.map(_.lineNo) == Vector(3, 4))

  // ---------- 3. Граничний випадок: заборонена операція ----------

  test("Інваріант: покупка без достатнього золота заборонена, стан не змінюється"):
    val (_, events) = Parser.parseFile(List(
      "LOOT,30.00,,,",
      "SHOP_BUY,DragonArmor,100.00,,",   // не вистачає: 30.00 < 100.00
      "SHOP_BUY,SmallPotion,30.00,,"     // рівно на всі гроші — дозволено
    ))
    val afterLoot = Wallet.fold(events.take(1)).state
    assert(Wallet.applyEvent(afterLoot, events(1)) ==
      Left(InsufficientGold(item("DragonArmor"), gold("100.00"), gold("30.00"))))

    val result = Wallet.fold(events)
    assert(result.rejectedPurchases == 1)
    assert(result.state.gold == Gold.zero)
    assert(result.state.purchases == 1)
    assert(result.state.mostExpensivePurchase.map(_.item.value).contains("SmallPotion"))
    assert(Invariants.check(result.state) == Right(()))

  test("Штраф при смерті: 10% з округленням вниз до копійки"):
    val s = Wallet.fold(Vector(Loot(gold("10.05")), DeathPenalty)).state
    assert(s.penaltyTotal.show == "1.00")   // 10% від 10.05 = 1.005 -> 1.00
    assert(s.gold.show == "9.05")

  // ---------- 4. Реальний згенерований журнал ----------

  test("Реальний журнал variant_15_rpg_wallet.csv: ~5% відкинуто, інваріант виконується"):
    val path = "testdata/variant_15_rpg_wallet.csv"
    val lines = Using(Source.fromFile(path, "UTF-8"))(_.getLines().toVector)
      .getOrElse(fail(s"Немає файлу $path — згенеруйте його скриптом n04 (див. README.md)"))

    assert(lines.head == Parser.Header)
    val (errors, events) = Parser.parseFile(lines)
    val total = errors.size + events.size
    assert(total == lines.size - 1)

    val errorRate = errors.size.toDouble / total
    assert(errorRate > 0.03 && errorRate < 0.07, s"частка помилок $errorRate")

    val result = Wallet.fold(events)
    assert(Invariants.check(result.state) == Right(()))
    assert(result.state.questGoldTotal.cents > 0)
    assert(result.state.mostExpensivePurchase.isDefined)
