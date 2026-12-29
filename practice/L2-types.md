# L2. Вывод типов

В [L2Types.scala](solutions/L2Types.scala) метод `TypeAnalysis.visit` обходит дерево программы и составляет уравнения для типов. Из `p = &x` и `*p = 3` получаем `T(p) = &T(x) = &int`, значит, `x` имеет тип `int`.

В этой версии TIP сравнения дают `int` (0 или 1). Отдельный `Bool` вводим только в теоретической задаче.

В [rectype.tip](tip/examples/rectype.tip) присваивание `*p = p` даёт уравнение `T(p) = &T(p)`. Решатель допускает такой цикл. При выводе типа `TipTypeOps.close` записывает его как `μα.&α`. У `p` и `*p` один и тот же тип.

Из каталога `practice` запустите `make run ARGS="-types tip/examples/rectype.tip"`.
