/*---
description: An await in the head of a loop that warning recovery skips does not mark the module as having top-level await
features: [top-level-await, defer-import-eval]
---*/

import defer * as skipped from "../helpers/tla-detect-non-tla-skipped-loop.js";
import defer * as awaitBefore from "../helpers/tla-detect-await-before-skipped-loop.js";

const evaluatedBeforeAccess = [...(globalThis.__gocciaTLADetectLoopLog || [])];

describe("a skipped loop in a deferred module", () => {
  test("only an await outside the skipped head evaluates the module eagerly", () => {
    expect(evaluatedBeforeAccess).toEqual(["await-before-loop"]);
    expect(awaitBefore.value).toBe("key");
    expect(skipped.value).toBe(0);
    expect(globalThis.__gocciaTLADetectLoopLog).toEqual(["await-before-loop", "skipped-loop"]);
  });
});
