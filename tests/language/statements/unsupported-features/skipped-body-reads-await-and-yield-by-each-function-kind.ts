/*---
description: >
  In a TypeScript body that warning mode skips, a function declared with
  `function` that has type parameters or a return type has a kind of its
  own, and `await` and `yield` read by it; in an async or generator method
  or arrow they are operators. A function type is no function. The code
  after the body runs.
features: [parser-warnings, unsupported-features, types-as-comments]
---*/

const hasGoccia = typeof Goccia !== "undefined";

describe.runIf(hasGoccia)("a skipped TypeScript body reads await and yield by each function's kind", () => {
  test("type parameters and return types before a nested body", () => {
    function f(): number {
      function* g<T>(x: T): Generator<T> { yield /{/; }
      async function h(): Promise<{ a: number }> { await /{/; return { a: 1 }; }
      async function i(): Promise<Map<string, Array<number>>> { await /{/; return new Map(); }
      const j = async <T,>(x: T): Promise<T> => { await /{/; return x; };
      async function k(): Promise<() => void> { await /{/; return () => {}; }
      class C {
        async m(): Promise<void> { await /{/ }
        *n<T>(x: T): Generator<T> { yield /{/ }
      }
      return 4 / 2;
    }
    const after: number = 8 / 4;
    expect(after).toBe(2);
  });

  test("a plain function with a return type inside an async one", () => {
    async function f(): Promise<number> {
      function g(): { n: number } {
        let await = 6;
        return { n: await / 2 };
      }
      function l(): () => number {
        let await = 6;
        const n = await / 2;
        return () => n;
      }
      return g().n + l()();
    }
    const after: number = 6 / 3;
    expect(after).toBe(2);
  });

  test("a function type in an annotation or in type arguments", () => {
    function f(s: string): void {
      async function g(): Promise<void> { const m: () => void = await /}/.exec(s); }
      async function h(): Promise<void> { f<() => void>(await /}/); }
    }
    const after: number = 9 / 3;
    expect(after).toBe(3);
  });
});
