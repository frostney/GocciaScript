/*---
description: Under ASI type-only exports that go on across line breaks add no name to what their module exports
features: [compat-asi, types-as-comments]
---*/

test("type-only exports that start on the line after export type export no name", async () => {
  const namespace = await import("./helpers/type-only-exports-across-lines.ts")

  expect(Object.keys(namespace)).toEqual(["first", "second"])
})
