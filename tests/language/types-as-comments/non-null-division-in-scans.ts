/*---
description: Division after a non-null assertion and regular expressions after a logical not in TypeScript look-ahead scans
features: [types-as-comments, arrow-function, default-parameters, destructuring-binding, template-literals, conditional, regexp]
---*/

describe("division after a non-null assertion across speculative scans", () => {
  test("arrow parameter default with a second parameter", () => {
    const o: { n: number | null } = { n: 8 };
    const f = (a: number = o.n! / 2, b: number = 1) => a + b;

    expect(f()).toBe(5);
  });

  test("single arrow parameter default", () => {
    const o: { n: number | null } = { n: 8 };
    const f = (a: number = o.n! / 2) => a;

    expect(f()).toBe(4);
  });

  test("array destructuring parameter default", () => {
    const o: { n: number | null } = { n: 8 };
    const f = ([a = o.n! / 2, b = 1]: number[] = []) => a + b;

    expect(f()).toBe(5);
  });

  test("object destructuring parameter default", () => {
    const o: { n: number | null } = { n: 8 };
    const f = ({ a = o.n! / 2, b = 1 }: { a?: number; b?: number } = {}) => a + b;

    expect(f()).toBe(5);
  });

  test("template substitution inside an arrow parameter default", () => {
    const o: { n: number | null } = { n: 8 };
    const f = (a: string = `${o.n! / 2}`) => a;

    expect(f()).toBe("4");
  });

  test("second template substitution inside an arrow parameter default", () => {
    const o: { a: number; b: number | null } = { a: 4, b: 6 };
    const f = (s: string = `${o.a}-${o.b! / 3}`) => s;

    expect(f()).toBe("4-2");
  });

  test("object literal non-null division at the start of a template substitution", () => {
    const f = (s: string = `${{ valueOf() { return 8; } }! / 2}`) => s;

    expect(f()).toBe("4");
  });

  test("object literal non-null division at the start of a second template substitution", () => {
    const f = (s: string = `${1}-${{ valueOf() { return 8; } }! / 2}`) => s;

    expect(f()).toBe("1-4");
  });

  test("identifier named of as an operand in a for-of iterable inside an arrow default", () => {
    const of: number | null = 8;
    const f = (a: number = (() => {
      let total = 0;
      for (const x of of! / 2 > 0 ? [4] : [0]) total += x;
      return total;
    })()) => a;

    expect(f()).toBe(4);
  });

  test("return-typed arrow body in a conditional consequent", () => {
    const o: { n: number | null } = { n: 8 };
    const pick = (c: number) => (c ? (a: number): number => o.n! / 2 : () => 0);

    expect(pick(1)(0)).toBe(4);
    expect(pick(0)(0)).toBe(0);
  });

  test("return-typed arrow body in a conditional consequent with a line break before division", () => {
    const o: { n: number | null } = { n: 8 };
    const pick = (c: number) =>
      c
        ? (a: number): number =>
            o.n!
            / 2
        : () => 0;

    expect(pick(1)(0)).toBe(4);
  });

  test("object literal non-null division at the start of a nested conditional alternate", () => {
    const pick = (a: number, b: number) =>
      a
        ? b
          ? (x: number): number => x
          : { valueOf() { return 8; } }! / 2
        : 0;

    expect(pick(1, 0)).toBe(4);
  });
});

describe("complete operands before a non-null assertion followed by division", () => {
  test("identifier", () => {
    const n: number | null = 8;
    const f = (a: number = n! / 2) => a;

    expect(f()).toBe(4);
  });

  test("contextual keyword identifier named of", () => {
    const of: number | null = 8;
    const f = (a: number = of! / 2) => a;

    expect(f()).toBe(4);
  });

  test("contextual keyword identifier named from", () => {
    const from: number | null = 8;
    const f = (a: number = from! / 2) => a;

    expect(f()).toBe(4);
  });

  test("contextual keyword identifier named as", () => {
    const as: number | null = 8;
    const f = (a: number = as! / 2) => a;

    expect(f()).toBe(4);
  });

  test("this expression", () => {
    const box = {
      valueOf() {
        return 8;
      },
      compute() {
        const g = (a: number = this! / 2) => a;
        return g();
      },
    };

    expect(box.compute()).toBe(4);
  });

  test("numeric literal", () => {
    const f = (a: number = 8! / 2) => a;

    expect(f()).toBe(4);
  });

  test("bigint literal", () => {
    const f = (a: bigint = 8n! / 2n) => a;

    expect(f()).toBe(4n);
  });

  test("string literal", () => {
    const f = (a: number = "8"! / 2) => a;

    expect(f()).toBe(4);
  });

  test("boolean literal", () => {
    const f = (a: number = true! / 2) => a;

    expect(f()).toBe(0.5);
  });

  test("null literal", () => {
    const f = (a: number = null! / 2) => a;

    expect(f()).toBe(0);
  });

  test("regular expression literal", () => {
    const f = (a: number = /a/! / 2) => a;

    expect(Number.isNaN(f())).toBe(true);
  });

  test("parenthesized expression", () => {
    const o: { n: number | null } = { n: 8 };
    const f = (a: number = (o.n)! / 2) => a;

    expect(f()).toBe(4);
  });

  test("call expression", () => {
    const read = (): number | null => 8;
    const f = (a: number = read()! / 2) => a;

    expect(f()).toBe(4);
  });

  test("optional call expression", () => {
    const read: (() => number | null) | undefined = () => 8;
    const f = (a: number = read?.()! / 2) => a;

    expect(f()).toBe(4);
  });

  test("method call whose name is a statement keyword", () => {
    const o = {
      if(x: number): number | null {
        return x;
      },
    };
    const f = (a: number = o.if(8)! / 2) => a;

    expect(f()).toBe(4);
  });

  test("indexed member expression", () => {
    const items: Array<number | null> = [8];
    const f = (a: number = items[0]! / 2) => a;

    expect(f()).toBe(4);
  });

  test("array literal", () => {
    const f = (a: number = [8]! / 2) => a;

    expect(f()).toBe(4);
  });

  test("object literal at the start of a default", () => {
    const f = (a: number = { valueOf() { return 8; } }! / 2) => a;

    expect(f()).toBe(4);
  });

  test("object literal after return inside a default body", () => {
    const f = (a = () => {
      return { valueOf() { return 8; } }! / 2;
    }) => a();

    expect(f()).toBe(4);
  });

  test("object literal in a conditional alternate inside a block", () => {
    const f = (a = (flag: boolean) => {
      return flag ? 1 : { valueOf() { return 8; } }! / 2;
    }) => a(false);

    expect(f()).toBe(4);
  });

  test("nested object literal property value", () => {
    const f = (a: number = { k: { valueOf() { return 8; } }! / 2 }.k) => a;

    expect(f()).toBe(4);
  });

  test("plain template literal", () => {
    const f = (a: number = `8`! / 2) => a;

    expect(f()).toBe(4);
  });

  test("template literal with substitution", () => {
    const n = 8;
    const f = (a: number = `${n}`! / 2) => a;

    expect(f()).toBe(4);
  });

  test("keyword-named property after dot", () => {
    const o: { in: number | null } = { in: 8 };
    const f = (a: number = o.in! / 2) => a;

    expect(f()).toBe(4);
  });

  test("keyword-named property after optional chaining", () => {
    const o: { in: number | null } = { in: 8 };
    const f = (a: number = o?.in! / 2) => a;

    expect(f()).toBe(4);
  });

  test("await-named property after dot", () => {
    const o: { await: number | null } = { await: 8 };
    const f = (a: number = o.await! / 2) => a;

    expect(f()).toBe(4);
  });

  test("default-named property after dot", () => {
    const o: { default: number | null } = { default: 8 };
    const f = (a: number = o.default! / 2) => a;

    expect(f()).toBe(4);
  });

  test("private field", () => {
    class Holder {
      #n: number | null = 8;

      half() {
        const f = (a: number = this.#n! / 2) => a;
        return f();
      }
    }

    expect(new Holder().half()).toBe(4);
  });

  test("chained non-null assertions", () => {
    const n: number | null = 8;
    const f = (a: number = n!! / 2) => a;

    expect(f()).toBe(4);
  });

  test("non-null assertion inside an if condition followed by a logical not regex", () => {
    const read = (): number | null => 8;
    const f = (a = () => {
      if (read()! / 2 > 0)
        !/[)]/.test(")");
      return 1;
    }) => a();

    expect(f()).toBe(1);
  });
});

describe("logical not followed by a regular expression in TypeScript scans (guards)", () => {
  test("at the start of a parameter default (guard)", () => {
    const f = (a: boolean = !/[)]/.test(")")) => a;

    expect(f()).toBe(false);
  });

  test("after a binary operator (guard)", () => {
    const f = (a: number = 1 + Number(!/[)]/.test(")"))) => a;

    expect(f()).toBe(1);
  });

  test("after an opening parenthesis (guard)", () => {
    const f = (a: boolean = (!/[)]/.test(")"))) => a;

    expect(f()).toBe(false);
  });

  test("after an opening bracket (guard)", () => {
    const f = (a: boolean = [!/[)]/.test(")")][0]) => a;

    expect(f()).toBe(false);
  });

  test("after a colon in an object literal (guard)", () => {
    const f = (a: boolean = { k: !/[)]/.test(")") }.k) => a;

    expect(f()).toBe(false);
  });

  test("after a comma (guard)", () => {
    const f = (a: boolean = (1, !/[)]/.test(")"))) => a;

    expect(f()).toBe(false);
  });

  test("after return (guard)", () => {
    const f = (a = () => {
      return !/[)]/.test(")");
    }) => a();

    expect(f()).toBe(false);
  });

  test("after typeof (guard)", () => {
    const f = (a: string = typeof !/[)]/.test(")")) => a;

    expect(f()).toBe("boolean");
  });

  test("chained logical not (guard)", () => {
    const f = (a: boolean = !!/[)]/.test(")")) => a;

    expect(f()).toBe(true);
  });

  test("after an if head closing parenthesis (guard)", () => {
    const f = (a = () => {
      if (1) !/[)]/.test(")");
      return 1;
    }) => a();

    expect(f()).toBe(1);
  });

  test("after a for-of head closing parenthesis (guard)", () => {
    const f = (a = () => {
      let n = 0;
      for (const x of [1]) !/[)]/.test(")") || n++;
      return n;
    }) => a();

    expect(f()).toBe(1);
  });

  test("after a for-await-of head closing parenthesis (guard)", async () => {
    const f = (a = async () => {
      let n = 0;
      for await (const x of [1]) !/[)]/.test(")") || n++;
      return n;
    }) => a();

    expect(await f()).toBe(1);
  });

  test("after of inside a for-of head (guard)", () => {
    const f = (a = () => {
      let n = 0;
      for (const x of !/[)]/.test(")") ? [1] : [2, 3]) n += x;
      return n;
    }) => a();

    expect(f()).toBe(5);
  });

  test("after of following a const object destructuring pattern in a for-of head", () => {
    const s = "x";
    const f = (a: number = (() => {
      for (const { q } of !/[)]/.test(s) ? [{ q: 1 }] : [{ q: 2 }]) return q;
      return 0;
    })()) => a;

    expect(f()).toBe(1);
  });

  test("after of following a let object destructuring pattern in a for-of head", () => {
    const s = "x";
    const f = (a: number = (() => {
      for (let { q } of !/[)]/.test(s) ? [{ q: 1 }] : [{ q: 2 }]) return q;
      return 0;
    })()) => a;

    expect(f()).toBe(1);
  });

  test("after of following a const array destructuring pattern in a for-of head (guard)", () => {
    const s = "x";
    const f = (a: number = (() => {
      for (const [q] of !/[)]/.test(s) ? [[1]] : [[2]]) return q;
      return 0;
    })()) => a;

    expect(f()).toBe(1);
  });

  test("after of following a nested object destructuring pattern in a for-of head", () => {
    const s = "x";
    const f = (a: number = (() => {
      for (const { a: { b } } of !/[)]/.test(s) ? [{ a: { b: 1 } }] : [{ a: { b: 2 } }]) return b;
      return 0;
    })()) => a;

    expect(f()).toBe(1);
  });

  test("after of following a nested object-array destructuring pattern in a for-of head", () => {
    const s = "x";
    const f = (a: number = (() => {
      for (const { a: [q] } of !/[)]/.test(s) ? [{ a: [1] }] : [{ a: [2] }]) return q;
      return 0;
    })()) => a;

    expect(f()).toBe(1);
  });

  test("after of following a const object destructuring pattern in a for-await-of head", async () => {
    const s = "x";
    const f = (a = async () => {
      for await (const { q } of !/[)]/.test(s) ? [{ q: 1 }] : [{ q: 2 }]) return q;
      return 0;
    }) => a();

    expect(await f()).toBe(1);
  });

  test("after of following a let binding named of in a for-of head", () => {
    const s = "x";
    const f = (a: number = (() => {
      for (let of of !/[)]/.test(s) ? [1] : [2]) return of;
      return 0;
    })()) => a;

    expect(f()).toBe(1);
  });

  test("after of following an object-typed as assertion on a for-of target", () => {
    const s = "x";
    let target: any;
    const f = (a: number = (() => {
      for (target as { q: number } of !/[)]/.test(s) ? [{ q: 1 }] : [{ q: 2 }]) return target.q;
      return 0;
    })()) => a;

    expect(f()).toBe(1);
  });

  test("after of following a generic as assertion on a for-of target", () => {
    const s = "x";
    let target: any;
    const f = (a: number = (() => {
      for (target as Array<number> of !/[)]/.test(s) ? [[1]] : [[2]]) return target[0];
      return 0;
    })()) => a;

    expect(f()).toBe(1);
  });

  test("after of following a void as assertion on a for-of target", () => {
    const s = "x";
    let target: any;
    const f = (a: number = (() => {
      for (target as void of !/[)]/.test(s) ? [1] : [2]) return target;
      return 0;
    })()) => a;

    expect(f()).toBe(1);
  });

  test("after of following a typeof-of assertion on a for-of target (guard)", () => {
    const s = "x";
    const of = 1;
    let target: any;
    const f = (a: number = (() => {
      for (target as typeof of of !/[)]/.test(s) ? [1] : [2]) return target;
      return 0;
    })()) => a;

    expect(f()).toBe(1);
  });

  test("after of following a generic satisfies assertion on a for-of target", () => {
    const s = "x";
    let target: any;
    const f = (a: number = (() => {
      for (target satisfies Array<number> of !/[)]/.test(s) ? [[1]] : [[2]]) return target[0];
      return 0;
    })()) => a;

    expect(f()).toBe(1);
  });

  test("after a generic class declaration block", () => {
    const f = (a: number = (() => {
      let ran = 0;
      class A<T> {} !/}/.test("}") || (ran = 1);
      return ran;
    })()) => a;

    expect(f()).toBe(1);
  });

  test("after a class declaration extending a generic base", () => {
    class Base<T> { v: T; }
    const f = (a: number = (() => {
      let ran = 0;
      class C extends Base<number> {} !/}/.test("}") || (ran = 1);
      return ran;
    })()) => a;

    expect(f()).toBe(1);
  });

  test("after a class declaration extending a nested generic base ending in double angle bracket", () => {
    class Base<T> { v: T; }
    const f = (a: number = (() => {
      let ran = 0;
      class C extends Base<Array<number>> {} !/}/.test("}") || (ran = 1);
      return ran;
    })()) => a;

    expect(f()).toBe(1);
  });

  test("after a class declaration extending a triple-nested generic base ending in triple angle bracket", () => {
    type Box<T> = { v: T };
    class Base<T> { v: T; }
    const f = (a: number = (() => {
      let ran = 0;
      class C extends Base<Box<Array<number>>> {} !/}/.test("}") || (ran = 1);
      return ran;
    })()) => a;

    expect(f()).toBe(1);
  });

  test("after a generic interface declaration block", () => {
    const f = (a: number = (() => {
      let ran = 0;
      interface I<T> { a: T } !/}/.test("}") || (ran = 1);
      return ran;
    })()) => a;

    expect(f()).toBe(1);
  });

  test("after a standalone block closing brace (guard)", () => {
    const f = (a = () => {
      {} !/[)]/.test(")");
      return 1;
    }) => a();

    expect(f()).toBe(1);
  });

  test("after try-finally closing brace (guard)", () => {
    const f = (a = () => {
      try {} finally {} !/[)]/.test(")");
      return 1;
    }) => a();

    expect(f()).toBe(1);
  });

  test("after a switch case block closing brace (guard)", () => {
    const f = (a = (x: number) => {
      switch (x) {
        case 1: {} !/[)]/.test(")"); break;
      }
      return 1;
    }) => a(1);

    expect(f()).toBe(1);
  });

  test("after a block inside an object method (guard)", () => {
    const f = (a = {
      m(x: number) {
        {} !/[)]/.test(")");
        return x;
      },
    }) => a.m(1);

    expect(f()).toBe(1);
  });

  test("after await (guard)", async () => {
    const f = (a = async () => {
      return await !/[)]/.test(")");
    }) => a();

    expect(await f()).toBe(false);
  });

  test("after yield (guard)", () => {
    const f = (a = {
      *g() {
        yield !/,/.test(",");
      },
    }, b: number = 2) => b;

    expect(f()).toBe(2);
  });
});

describe("division after a non-null assertion on an operand that ends with a brace, inside an arrow function's parameter default", () => {
  test("after the body of a class expression", () => {
    const f = (a: any = class { static valueOf() { return 8; } }! / 2) => a;

    expect(f()).toBe(4);
  });

  test("after an object literal following >, >>, >>> and void", () => {
    const f = (a: any = 1 > { valueOf() { return 8; } }! / 2) => a;
    const g = (a: any = 1 >> { valueOf() { return 8; } }! / 2) => a;
    const h = (a: any = 1 >>> { valueOf() { return 8; } }! / 2) => a;
    const k = (a: any = void { valueOf() { return 8; } }! / 2) => a;

    expect(f()).toBe(false);
    expect(g()).toBe(0);
    expect(h()).toBe(0);
    expect(k()).toBe(NaN);
  });

  test("after an object literal following the await operator", async () => {
    const f = (a = (async () => await { valueOf() { return 8; } }! / 2)()) => a;

    expect(await f()).toBe(4);
  });

  test("after an object literal following the yield operator", () => {
    const f = (a = { *g() { yield { valueOf() { return 8; } }! / 2; } }) => a;

    expect(f().g().next().value).toBe(4);
  });

  test("after an object literal following the of of a for-of head", () => {
    const f = (a = () => {
      for (const x of { valueOf() { return 8; } }! / 2 > 0 ? [7] : [1]) return x;
      return 0;
    }) => a;

    expect(f()()).toBe(7);
  });
});

describe("a regular expression after a logical not that follows a declaration's body, inside an arrow function's parameter default", () => {
  test("after an interface's body", () => {
    const f = (a = () => {
      interface I { a: number }
      return !/[)]/.test(")");
    }) => a;
    const g = (a = () => {
      let n = 0;
      interface J { a: number } !/[}]/.test("}") || n++;
      return n;
    }) => a;

    expect(f()()).toBe(false);
    expect(g()()).toBe(1);
  });

  test("after a type alias and after a method whose return type ends with >", () => {
    const f = (a = () => {
      let n = 0;
      type T = { a: number }; !/[)]/.test(")") || n++;
      class K { m(): Array<number> { return []; } } !/[}]/.test("}") || n++;
      class L { m(): void {} } /[}]/.test("}") && n++;
      return n;
    }) => a;

    expect(f()()).toBe(3);
  });
});
