---
title: flipper-keystore-decrypt
description: "Приложение для Flipper Zero, которое расшифровывает файлы ключей SubGhz на самом устройстве."
group: Flipper Zero
year: 2026
tags: c, flipper-zero
repo: https://github.com/dimchansky/flipper-keystore-decrypt
published: false
---

Вместе с прошивкой Flipper Zero распространяются зашифрованные файлы ключей для SubGhz. Разработчики прошивки шифруют их так, что расшифровать файлы может только само устройство: ключом из его защищённой области.

Мне хотелось проверить, есть ли в этих файлах уже известные мне ключи, поэтому я написал небольшое приложение, которое расшифровывает нужные файлы прямо на Flipper.
