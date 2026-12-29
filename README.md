# Домашние задания по статическому анализу

| Лекция | Теория | Практика на Scala | Разбор практики |
| --- | --- | --- | --- |
| L2. Типы | [Bool и Array](theory/L2-types.md) | [L2Types.scala](practice/solutions/L2Types.scala) | [Вывод типов и рекурсивный тип](practice/L2-types.md) |
| L3. Решётки | [Грани, высота и неподвижная точка](theory/L3-lattice.md) | [L3Lattice.scala](practice/solutions/L3Lattice.scala) | [Знаки и решётка подмножеств](practice/L3-lattice.md) |
| L4. Потоки данных | — | [L4Flow.scala](practice/solutions/L4Flow.scala) | [Живые переменные и достигающие определения](practice/L4-flow.md) |
| L5. Интервалы | [Выбор размера переменной](theory/L5-interval.md) | [L5Intervals.scala](practice/solutions/L5Intervals.scala) | [Расширение интервалов и размеры переменных](practice/L5-interval.md) |
| L6. Чувствительность к путям | [Открытие и закрытие файла](theory/L6-path.md) | — | — |
| L8. Межпроцедурный анализ | [Контексты вызовов](theory/L8-context.md) | — | — |

## Запуск

Команды выполняются из корня проекта. Нужны JDK, sbt и Make. Проверено на JDK 11 и sbt 1.10.7.

```sh
git submodule update --init
make -C practice build
make -C practice test
```

## Примеры

```sh
make -C practice run ARGS="-types tip/examples/rectype.tip"
make -C practice run ARGS="-sign tip/examples/signs.tip"
make -C practice run ARGS="-livevars -reaching tip/examples/liveness.tip"
make -C practice run ARGS="-interval tip/examples/interval3.tip"
make -C practice run ARGS="-varsize examples/varsize.tip"
```

Результаты появятся в `practice/build/out/`. Флаг `-varsize` также выводит типы в терминал. Для программ с приведениями вроде `(byte)(x)` запускайте его отдельно.

[Сборка](practice/build.sbt) подключает исходный [TIP](practice/tip) без правок. За запуск отвечает [Main.scala](practice/Main.scala), за проверку — [HomeworkTests.scala](practice/tests/HomeworkTests.scala).
