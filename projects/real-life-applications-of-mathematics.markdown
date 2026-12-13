---
title: Real Life Applications of Mathematics
description: "Слайды моей лекции о том, как немного теории вероятностей решает практические задачи: от теоремы Байеса до фильтра спама."
group: Машинное обучение и ИИ
year: 2013
date: 2013-06-06
tags: математика, лекции, c#, javascript
demo: https://dimchansky.github.io/real-life-applications-of-mathematics/
repo: https://github.com/dimchansky/real-life-applications-of-mathematics
cover: /images/projects/real-life-applications-of-mathematics.jpg
---

Это слайды лекции, которую я читал в [Adform Academy](/posts/2013/07/09/real-life-applications-of-mathematics/) в 2013 году, а потом [в Каунасском технологическом университете](/posts/2014/12/31/real-life-applications-of-mathematics/). Слайды открываются прямо в браузере, листаются стрелками или пробелом, а на телефоне — касанием левого или правого края экрана.

[![Слайд с формулой Байеса](/images/projects/real-life-applications-of-mathematics.jpg)](https://dimchansky.github.io/real-life-applications-of-mathematics/#/step-14)

## О чём лекция

1. [Интуитивное объяснение теоремы Байеса](https://dimchansky.github.io/real-life-applications-of-mathematics/#/intuitive-bayes): вероятности как площади, условная вероятность, независимость и классическая задача про маммографию.
2. [Классификация текстов наивным байесовским классификатором](https://dimchansky.github.io/real-life-applications-of-mathematics/#/text-classification): оценка MAP, предположение об условной независимости, игрушечный фильтр спама, [сглаживание Лапласа](https://dimchansky.github.io/real-life-applications-of-mathematics/#/laplace-smoothing) и логарифмы против потери точности.
3. [Отбор признаков](https://dimchansky.github.io/real-life-applications-of-mathematics/#/improving-classification): матрица ошибок, точность, полнота, F-мера, энтропия и взаимная информация между словом и классом. Эту часть я добавил ко второй лекции.
4. [Исправление опечаток по теореме Байеса](https://dimchansky.github.io/real-life-applications-of-mathematics/#/spelling-correction): модель из статьи Питера Норвига [How to Write a Spelling Corrector](https://norvig.com/spell-correct.html).

## Код

В репозитории лежат примеры на C#, которые я показывал на лекции:

- небольшая библиотека наивного байесовского классификатора со сглаживанием Лапласа; вероятности в ней считаются точными дробями;
- скрипт для LINQPad, который повторяет пример со спамом со слайдов;
- порт корректора опечаток Норвига на C#.

Слайды сделаны на [impress.js](https://github.com/impress/impress.js), формулы набраны в MathJax. Сборки нет, это одна статическая страница.
