package rpg15

import org.scalatest.funsuite.AnyFunSuite
import GameEvent.*
import GameError.*

class GameSpec extends AnyFunSuite:

  private def g(n: Long): Gold = Gold.of(n).toOption.get
  private def hero: PlayerState = Game.start("Aragorn").toOption.get

  private val potion  = Item("Health Potion")
  private val elixir = Item("Elixir of Strength")
  private val pelt   = Item("Wolf Pelt")

  test("Сценарій: лут -> квест -> покупка -> квест -> покупка -> поразка -> лут"):
    val events = List(
      LootReceived("Wolf", g(50), List(pelt)),     // 50
      QuestCompleted("Save the Village", g(100), 200), // 150
      ItemPurchased("Alchemist", potion, g(80)),   // 70
      QuestCompleted("Dragon Lair", g(300), 500),  // 370
      ItemPurchased("Alchemist", elixir, g(120)),    // 250
      DefeatedAndRespawned,                        // 250 - 25 = 225
      LootReceived("Goblin", g(30), Nil)           // 255
    )
    val result = Game.replay(hero, events)
    assert(result.isRight)
    val s = result.toOption.get

    assert(s.gold == g(255))
    assert(s.xp == 700)
    assert(s.questGoldTotal == g(400))
    assert(s.penaltyTotal == g(25))
    assert(s.mostExpensivePurchase.map(_.item).contains(elixir))
    assert(s.mostExpensivePurchase.map(_.price).contains(g(120)))
    assert(s.itemCount(potion) == 1 && s.itemCount(elixir) == 1 && s.itemCount(pelt) == 1)
    assert(s.history.size == events.size)

  test("Граничний випадок: покупка без достатньої кількості золота відхиляється"):
    val rich = Game.handle(hero, LootReceived("Rat", g(40), Nil)).toOption.get
    val result = Game.handle(rich, ItemPurchased("Merchant", Item("Mithril Armor"), g(1000)))
    assert(result == Left(NotEnoughGold(1000, 40)))
    // стан не змінився
    assert(rich.gold == g(40))
    assert(rich.purchases.isEmpty)

  test("Покупка рівно на всі гроші дозволена, баланс стає 0"):
    val s = Game.replay(hero, List(
      LootReceived("Rat", g(80), Nil),
      ItemPurchased("Alchemist", potion, g(80))
    )).toOption.get
    assert(s.gold == Gold.zero)

  test("replay зупиняється на першій невалідній події"):
    val result = Game.replay(hero, List(
      QuestCompleted("Q1", g(10), 5),
      ItemPurchased("Alchemist", potion, g(80)), // не вистачає золота
      QuestCompleted("Q2", g(1000), 5)
    ))
    assert(result == Left(NotEnoughGold(80, 10)))

  test("Штраф при відродженні: 10% з округленням вниз, баланс не стає від'ємним"):
    assert(Game.respawnPenalty(g(15)) == g(1))
    val broke = Game.handle(hero, DefeatedAndRespawned).toOption.get
    assert(broke.gold == Gold.zero)

  test("Валідація вхідних даних"):
    assert(Gold.of(-5) == Left(NegativeAmount(-5)))
    assert(Game.start("  ") == Left(EmptyName("player")))
    assert(Game.handle(hero, QuestCompleted("Q", g(10), -1)) == Left(NegativeExperience(-1)))
    assert(Game.handle(hero, ItemPurchased("Merchant", potion, Gold.zero)) == Left(FreeItemPurchase(potion)))
    assert(Game.handle(hero, LootReceived("", g(10), Nil)) == Left(EmptyName("monster")))

  test("Без покупок найдорожчої покупки немає"):
    assert(hero.mostExpensivePurchase.isEmpty)
