/*---
description: >
  A top-level await using declaration is [+Await] grammar only (ES2027
  §14.3.1: an AwaitUsingDeclaration is a LexicalDeclaration only with
  [+Await]), and a ScriptBody is [~Await] (§16.1), so it selects Module for a
  detected entry, as a top-level await expression and a top-level for await
  do (ADR 0140, ADR 0230). The parse that settles the goal applies Module
  rules too: import.meta is available.
features: [explicit-resource-management, top-level-await, modules]
---*/

const log = [];
await using resource = {
  [Symbol.asyncDispose]() {
    log.push("disposed");
  },
};
log.push("body");
const topLevelThis = this;
const metaKind = typeof import.meta;

describe("a detected entry with only a top-level await using", () => {
  test("is a Module", () => {
    expect(topLevelThis).toBeUndefined();
    expect(metaKind).toBe("object");
  });

  test("disposes its resource when the module body completes", () => {
    expect(log).toEqual(["body", "disposed"]);
  });
});
