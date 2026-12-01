/*---
description: >
  A top-level for (await using … of …) head is [+Await] grammar only (ES2027
  §14.7.5: the await using ForDeclaration needs [+Using, +Await]), and a
  ScriptBody is [~Await] (§16.1), so the head selects Module for a detected
  entry (ADR 0230); the await using declaration in the top-level block after
  it then runs in that Module.
features: [explicit-resource-management, top-level-await, modules]
---*/

const log = [];
const resource = (name) => ({
  [Symbol.asyncDispose]() {
    log.push(`dispose ${name}`);
  },
});

for (await using item of [resource("a"), resource("b")]) {
  log.push("body");
}
{
  await using block = resource("block");
  log.push("block body");
}
const topLevelThis = this;
const metaKind = typeof import.meta;

describe("a detected entry with a top-level for (await using ...) and a block's await using", () => {
  test("is a Module", () => {
    expect(topLevelThis).toBeUndefined();
    expect(metaKind).toBe("object");
  });

  test("disposes each resource when its scope ends", () => {
    expect(log).toEqual([
      "body",
      "dispose a",
      "body",
      "dispose b",
      "block body",
      "dispose block",
    ]);
  });
});
