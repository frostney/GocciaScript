/*---
description: >
  The end of a module that awaited is seen by the engine only: no `then` a program
  gave Object.prototype is looked up on it (ES2027 §16.2.1.6.1.3.2 ExecuteAsyncModule,
  whose capability is resolved with undefined)
features: [top-level-await]
---*/

import { seen } from "./helpers/then-watched-at-module-end.js";

delete Object.prototype.then;

test("a module that awaited ends without a lookup of then", () => {
  expect(seen).toEqual([]);
});
