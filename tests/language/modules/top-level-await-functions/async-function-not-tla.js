/*---
description: An await inside an async function declaration does not mark its enclosing module as having top-level await
features: [top-level-await, defer-import-eval]
---*/

import defer * as asyncFn from "../helpers/tla-detect-non-tla-async-function.js";

const evaluatedBeforeAccess = [...(globalThis.__gocciaTLADetectFnLog || [])];

describe("async function declaration in a deferred module", () => {
  test("does not mark the module as having top-level await", async () => {
    expect(evaluatedBeforeAccess).toEqual([]);
    expect(await asyncFn.run()).toBe("async-function");
    expect(globalThis.__gocciaTLADetectFnLog).toEqual(["non-tla-async-function"]);
  });
});
