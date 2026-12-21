/*---
description: Under ASI a module's type-only exports add no name to what it exports, across line breaks and at the end of the file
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

test("a type-only specifier list with no semicolon that ends the file exports no name", async () => {
  const namespace = await import("./helpers/type-only-export-list-ends-file.ts")

  expect(Object.keys(namespace)).toEqual(["kept"])
})

test("a type-only wildcard with no semicolon that ends the file exports no name", async () => {
  const namespace = await import("./helpers/type-only-export-wildcard-ends-file.ts")

  expect(Object.keys(namespace)).toEqual(["kept"])
})
