/*---
description: An await using declaration in a traditional for head is top-level await, so a deferred import of the module evaluates it at once
features: [compat-traditional-for-loop, top-level-await, explicit-resource-management, defer-import-eval]
---*/

import defer * as loop from "./helpers/await-using-head.js";

const evaluatedBeforeAccess = globalThis.__gocciaAwaitUsingHead;

test("a module whose only await is a for head's await using evaluates eagerly", () => {
  expect(evaluatedBeforeAccess).toBe("evaluated");
  expect(loop.events).toEqual(["body", "disposed"]);
});
