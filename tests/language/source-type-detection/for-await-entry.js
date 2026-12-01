/*---
description: >
  A top-level for await is top-level await (ES2026 §14.7.5: for await is a
  ForInOfStatement[+Await] production, and a ScriptBody is [~Await]), so it
  selects Module for a detected entry, as a top-level await expression does
  (ADR 0140). The parse that settles the goal applies Module rules too:
  import.meta is available.
features: [for-of, async-await, top-level-await, modules]
---*/

const seen = [];
for await (const value of [Promise.resolve(1), 2]) {
  seen.push(value);
}
const topLevelThis = this;
const metaKind = typeof import.meta;

describe("a detected entry with only a top-level for await", () => {
  test("is a Module", () => {
    expect(topLevelThis).toBeUndefined();
    expect(metaKind).toBe("object");
  });

  test("runs its loop", () => {
    expect(seen).toEqual([1, 2]);
  });
});
