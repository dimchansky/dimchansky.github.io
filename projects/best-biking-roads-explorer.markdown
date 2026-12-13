---
title: Best Biking Roads Explorer
description: "Мотоциклетные дороги по стране, типу и оценке одним GPX-файлом для OsmAnd."
group: Дороги и навигация
year: 2024
date: 2024-12-08
tags: javascript, go, веб-приложение, навигация, геоданные, мотоцикл
repo: https://github.com/dimchansky/best-biking-roads-explorer
demo: https://dimchansky.github.io/best-biking-roads-explorer/
---

![Карта мотоциклетных дорог](/images/projects/best-biking-roads-explorer.jpg)

Мотоциклисты публикуют и оценивают интересные дороги на сайте [BestBikingRoads.com](https://www.bestbikingroads.com/). Мне хотелось быстро выбрать дороги в нужной стране, нужных категорий и с хорошими оценками и выгрузить их все одним GPX-файлом.

Этот файл я загружаю в [OsmAnd](https://osmand.net/) и сразу вижу, по каким дорогам уже ездил и какие советуют другие мотоциклисты. По ним удобно прокладывать маршрут прямо в навигаторе.

Данные берутся с BestBikingRoads.com небольшой утилитой на Go и обновляются раз в день через GitHub Actions.
