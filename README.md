# ACE Data Mining

Анализ циклонической активности Северной Атлантики по данным ACE и ураганных дней за 1851–2022 гг. на Wolfram Language (Mathematica).

## Структура

- `Run.wl` - полный анализ данных.
- `Perf.wl` - хронометраж операций конвейера.
- `Запуск.nb` - ноутбук Mathematica с кнопками запуска анализа, хронометража и тестов из среды Wolfram Mathematica.
- `atlantic_ace.csv` - исходные данные.
- `wl/` - модули M1–M10 и вспомогательные эксперименты.
- `wl/tests/` - модульные и интеграционные тесты (`*.wlt`).

Результаты сохраняются в `wl/out/`, `sections/figures/` и `sections/tables/`; интерактивный отчёт - в `wl/Report.nb`.

## Запуск

### Из среды Wolfram Mathematica
Откройте `Запуск.nb` в Mathematica и нажмите нужную кнопку. Дождитесь Done или отчета запуска тестов.

### Терминал, вызов из других приложений
```bash
wolframscript -file Run.wl
wolframscript -file Perf.wl
```

## Тесты

Из корня репозитория в Mathematica:

```wl
report = TestReport[
  Sort[FileNames["*.wlt", "wl/tests"]],
  TimeConstraint -> 20
]
```

## Системные требования

Wolfram Language 15.0.1 (включая `wolframscript` для запуска из командной строки).
