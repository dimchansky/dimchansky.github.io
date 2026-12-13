---
title: pi-gen-go
description: "Бесконечный генератор цифр π на чистом Go: по одной цифре за шаг."
group: Библиотеки на Go
year: 2018
date: 2018-10-05
tags: go, алгоритмы, математика
repo: https://github.com/dimchansky/pi-gen-go
---

Простой генератор цифр числа π, который выдаёт их по одной, сколько угодно долго. В основе неограниченный «капельный» алгоритм Джереми Гиббонса из статьи [Unbounded Spigot Algorithms for the Digits of Pi](https://www.cs.ox.ac.uk/jeremy.gibbons/publications/spigot.pdf), вариант на ряде Госпера: каждый шаг даёт ровно одну следующую цифру.

Всё состояние генератора — четыре больших целых числа из `math/big`:

```go
g := pigen.New()
fmt.Print(g.NextDigit(), ".")
for {
	fmt.Print(g.NextDigit())
}
```

Числа растут с каждой цифрой, так что для рекордов это не годится, зато код короткий и понятный.
