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
        const f = (a: number = (this as unknown as number)! / 2) => a;
        const g = (a: number = this! / 2) => a;
        return f() + g();
      },
    };

    expect(box.compute()).toBe(8);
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
