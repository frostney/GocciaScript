---
title: Dough by numbers
date: 2026-12-01
---
## Percentages

Bakers count the water as a share of the flour, so `350 / 500` is 70%.

```js
const dough = (flour) => ({ flour, water: flour * 0.7 });

const wet = (dough) => dough.water / dough.flour > 0.8;
```
