/*---
description: >
  A decorator is a name, names joined by ".", one call of that, or an
  expression in parentheses in a TypeScript file too, before annotated
  members.
features: [decorators, types-as-comments]
---*/

const seen: string[] = [];
const d = (value: unknown, context: { kind: string }) => { seen.push(context.kind); };
const ns = { inner: { d }, make: (tag: string) => (value: unknown, context: unknown) => { seen.push(tag); } };

describe("what a decorator may be in a TypeScript file", () => {
  test("names, a call and an expression in parentheses", () => {
    seen.length = 0;
    @ns.inner.d
    class C {
      @d m(a: number): number { return a; }
      @ns.make("tag") x: number = 1;
      @(ns.inner.d as typeof d) accessor y: string = "";
    }
    expect(seen).toEqual(["method", "tag", "accessor", "class"]);
  });
});
