package rpg15

import GameEvent.*

// Демонстрація: введення-виведення лише тут, на краю програми.
@main def runRpgDemo(): Unit =
  val result =
    for
      g50  <- Gold.of(50)
      g100 <- Gold.of(100)
      g80  <- Gold.of(80)
      g300 <- Gold.of(300)
      g120 <- Gold.of(120)
      g30  <- Gold.of(30)
      hero <- Game.start("Aragorn")
      state <- Game.replay(hero, List(
        LootReceived("Wolf", g50, List(Item("Wolf Pelt"))),
        QuestCompleted("Save the Village", g100, 200),
        ItemPurchased("Alchemist", Item("Health Potion"), g80),
        QuestCompleted("Dragon Lair", g300, 500),
        ItemPurchased("Alchemist", Item("Elixir of Strength"), g120),
        DefeatedAndRespawned,
        LootReceived("Goblin", g30, Nil)
      ))
    yield state

  result match
    case Right(s) =>
      println(s"Гравець: ${s.name}")
      println(s"Баланс золота: ${s.gold.value}")
      println(s"Досвід: ${s.xp}")
      println(s"Золото з квестів: ${s.questGoldTotal.value}")
      println(s"Втрачено при відродженні: ${s.penaltyTotal.value}")
      println(s"Найдорожча покупка: ${s.mostExpensivePurchase.map(p => s"${p.item.name} (${p.price.value})").getOrElse("немає")}")
      println(s"Інвентар: ${s.inventory.map((i, n) => s"${i.name} x$n").mkString(", ")}")
    case Left(err) =>
      println(s"Помилка: $err")
