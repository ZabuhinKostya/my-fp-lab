import org.scalatest.funsuite.AnyFunSuite

// Тестовий клас, який перевіряє логіку з Workshop.scala
class WorkshopSpec extends AnyFunSuite:

  // Запускається командою: sbt test

  test("Функція categorize повинна правильно визначати рівні ризику"):
    assert(Workshop.categorize(90.0) == Workshop.HighRisk)
    assert(Workshop.categorize(60.0) == Workshop.MediumRisk)
    assert(Workshop.categorize(10.0) == Workshop.LowRisk)
    // Граничні значення: межі строгі (> 80.0 та > 50.0)
    assert(Workshop.categorize(80.0) == Workshop.MediumRisk)
    assert(Workshop.categorize(50.0) == Workshop.LowRisk)

  test("Функція getMultiplier повинна повертати правильні коефіцієнти"):
    assert(Workshop.getMultiplier(Workshop.HighRisk) == 1.5)
    assert(Workshop.getMultiplier(Workshop.MediumRisk) == 1.2)
    assert(Workshop.getMultiplier(Workshop.LowRisk) == 1.0)

  test("Чистий pipeline повертає стабільний правильний результат"):
    // 51..80 -> сума 1965 * 1.2 = 2358; 81..100 -> сума 1810 * 1.5 = 2715
    val expected = 5073.0
    (1 to 10).foreach { _ =>
      assert(math.abs(Workshop.totalRisk(Workshop.data) - expected) < 1e-6)
    }
