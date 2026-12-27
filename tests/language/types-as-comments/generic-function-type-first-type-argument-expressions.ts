/*---
description: A '<<' opens the type arguments of a heritage type, a call, new, a value and a tagged template where it opens a generic function type's head and TypeScript reads its first '<' alone
features: [types-as-comments, class, template-literals]
---*/

// TypeScript 5.9.3 reads the type arguments of an expression with
// parseTypeArgumentsInExpression, which scans the first '<' of a '<<' on its
// own, and takes them only before a token that can follow them
// (canFollowTypeArgumentsInExpression): a `,` or a line break after a
// heritage type's list can, the body's `{` on the same line cannot. Those
// one-line forms stay a SyntaxError (scripts/test-cli-parser.ts).

interface Holder<F> {
  fns?: F;
}
interface Plain {}
interface Größe<F> {}
class Base<F> {
  tag = "base";
}

declare class AmbientList implements Holder<<T>(x: T) => T>, Plain {}

declare class AmbientNext implements Holder<<T>(x: T) => T>
{}

declare class AmbientBase extends Base<<T>(x: T) => T>
{}

declare class AmbientBoth extends Base<<T>(x: T) => T>
implements Plain {}

interface Both extends Holder<<T>(x: T) => T>, Plain {}

interface Next extends Holder<<T>(x: T) => T>
{}

const id = <F,>(f: F): F => f;
const pass = <T,>(x: T): T => x;
const tag = <F,>(strings: TemplateStringsArray): string => strings[0];

describe("a generic function type first in a heritage type's arguments", () => {
  test("implements, with a ',' after the list", () => {
    class A implements Holder<<T>(x: T) => T>, Plain {
      n = 1;
    }
    class B implements Größe<<T>(x: T) => T>, \u0050lain {
      n = 2;
    }

    expect(new A().n + new B().n).toBe(3);
  });

  test("implements and extends, with the body on the next line", () => {
    class A implements Holder<<T>(x: T) => T>
    {
      n = 1;
    }
    class B extends Base<<T>(x: T) => T>
    {
      n = 2;
    }
    class C extends Base<<T>(x: T) => T>
    implements Plain {
      n = 3;
    }
    const D = class extends Base<<T>(x: T) => T>
    {
      n = 4;
    };

    expect([new A().n, new B().tag, new C().n, new D().tag]).toEqual([1, "base", 3, "base"]);
  });

  test("a generic function type nested in it", () => {
    class A implements Holder<<T>(x: <U>(u: U) => U) => T>, Plain {
      n = 5;
    }

    expect(new A().n).toBe(5);
  });
});

describe("a generic function type first in an expression's type arguments", () => {
  test("a call, new and a value", () => {
    const f = id<<T>(x: T) => T>(pass);
    const b = new Base<<T>(x: T) => T>();
    const g = id<<T>(x: T) => T>;

    expect(f(1)).toBe(1);
    expect(b.tag).toBe("base");
    expect(g(pass)(2)).toBe(2);
  });

  test("a tagged template", () => {
    expect(tag<<T>(x: T) => T>`text`).toBe("text");
  });

  test("a '<<' that opens no generic function type's head still shifts", () => {
    const a = 1;
    const T = 2;

    expect(a << T > (0)).toBe(true);
    expect(a << T).toBe(4);
  });
});
