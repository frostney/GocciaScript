/*---
description: Under ASI a module's type-only exports add no name to what it exports, across line breaks
features: [compat-asi, types-as-comments]
---*/

test("type-only exports that start on the line after export type export no name", async () => {
  const namespace = await import("./helpers/type-only-exports-across-lines.ts")

  expect(Object.keys(namespace)).toEqual(["first", "second"])
})

// The import attributes of a re-export may start on the line after its module
// path: ES2026 §16.2.3 has no line break rule before `with`. TypeScript reads
// a `with` statement there.
test("type-only exports whose import attributes start on the line after the module path export no name", async () => {
  const namespace = await import("./helpers/type-only-export-attributes-on-next-line.ts")

  expect(Object.keys(namespace)).toEqual(["first", "second"])
})
