# n04 — Імпорт журналу подій (Railway-Oriented Programming)

**Варіант 15. Гаманець та інвентар гравця в RPG**
Контракт: `rpg_wallet`, інваріант `forbid_purchase_if_insufficient_gold`
CSV: `testdata/variant_15_rpg_wallet.csv` (500 000 рядків)

## Генерація журналу

```bash
cd n04_state_event_logs/scripts
python3 generate_event_logs.py --variant 15 --rows 500000
# результат: n04_state_event_logs/generated/variant_15_rpg_wallet.csv
```

## Структура

| Файл | Що містить |
|---|---|
| `Domain.scala` | ADT помилок (`ParseError`, `BusinessError`), smart constructors `Gold`, `Xp`, `ItemId`, події `DomainEvent`, стан `WalletState` |
| `Parser.scala` | рядок CSV → `Either[LineError, DomainEvent]`, пакетна обробка через `partitionMap` |
| `Wallet.scala` | `fold` по валідних подіях, аналітика, інваріант заборони покупки без золота, `Invariants.check` |
| `Main.scala` | читання файлу та звіт (I/O лише тут) |

## Запуск

```bash
sbt test
sbt run                     # звіт по testdata/variant_15_rpg_wallet.csv
```
