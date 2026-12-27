/*---
description: In a .tsx file a '<<' opens a heritage type's, a call's and a value's type arguments where it opens a generic function type's head, as in a .ts file, and an element after them stays one
features: [jsx, types-as-comments, class]
---*/

// TypeScript 5.9.3 reads the first '<' of a '<<' alone where an expression's
// type arguments begin, and takes a heritage type's list before a `,` or a
// line break; before the body's `{` on the list's line it reads a shift and
// refuses the clause, which scripts/test-cli-parser.ts checks.

interface Holder<F> {
  fns?: F;
}
interface Plain {}
interface Größe<F> {}
class Base<F> {
  tag = "base";
}

declare class AmbientBase extends Base<<T>(x: T) => T>
{}

interface Next extends Holder<<T>(x: T) => T>
{}

const id = <F,>(f: F): F => f;
const pass = <T,>(x: T): T => x;
const createElement = (tag: string, props: unknown, ...children: unknown[]) => ({ tag, children });

describe("a generic function type first in type arguments in a .tsx file", () => {
  test("extends, with the body or implements on the next line", () => {
    class A extends Base<<T>(x: T) => T>
    {}
    class B extends Base<<T>(x: T) => T>
    implements Plain {}
    const C = class extends Base<<T>(x: T) => T>
    {};

    expect([new A().tag, new B().tag, new C().tag]).toEqual(["base", "base", "base"]);
  });

  test("implements with a ',', and names that are not ASCII or are escaped", () => {
    class A implements Größe<<É>(x: É) => É>, \u0050lain {}
    class B extends Base<<\u0054>(x: T) => T>
    {}

    expect([new A() instanceof A, new B().tag]).toEqual([true, "base"]);
  });

  test("a call, a value and an element after them", () => {
    const f = id<<T>(x: T) => T>(pass);
    const g = id<<T>(x: T) => T>;
    const element = <b>{f(1)}</b>;

    expect([g(pass)(2), element]).toEqual([2, { tag: "b", children: [1] }]);
  });

  test("a call whose list holds further generic function types", () => {
    const first = <A, B,>(a: A, b?: B): A => a;
    const nested = id<<U>(x: U) => <W>(y: W) => W>(pass);
    const two = first<<U>(x: U) => U, <W>(y: W) => W>(pass);

    expect([nested(3), two(4)]).toEqual([3, 4]);
  });
});
