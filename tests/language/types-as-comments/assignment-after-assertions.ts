/*---
description: An assignment operator after an as or satisfies assertion ends the asserted type and assigns to the asserted target
features: [types-as-comments]
---*/

describe("a shift assignment after an as assertion", () => {
  test("'<<='", () => {
    let v = 12;
    v as number <<= 2;

    expect(v).toBe(48);
  });

  test("'>>='", () => {
    let v = 12;
    v as number >>= 2;

    expect(v).toBe(3);
  });

  test("'>>>='", () => {
    let v = -16;
    v as number >>>= 28;

    expect(v).toBe(15);
  });

  test("'>>=' written against a type argument list's '>'", () => {
    let v = 64;
    v as Array<number>>>= 1;

    expect(v).toBe(32);
  });

  test("'>>=' written against the '>>' of nested type argument lists", () => {
    let v = 64;
    v as Array<Array<number>>>>= 1;

    expect(v).toBe(32);
  });

  test("'>>>=' written against a type argument list's '>'", () => {
    let v = -64;
    v as Array<number>>>>= 28;

    expect(v).toBe(15);
  });

  test("to a member", () => {
    const counter = { n: 12 };
    counter.n as number <<= 1;

    expect(counter.n).toBe(24);
  });

  test("to a member of a call's result, which is called once", () => {
    let calls = 0;
    const counter = { n: 12 };
    const current = () => {
      calls += 1;
      return counter;
    };
    current().n as number <<= 1;

    expect(counter.n).toBe(24);
    expect(calls).toBe(1);
  });
});

describe("a bitwise assignment after an as assertion", () => {
  test("'&='", () => {
    let v = 12;
    v as number &= 10;

    expect(v).toBe(8);
  });

  test("'|='", () => {
    let v = 12;
    v as number |= 10;

    expect(v).toBe(14);
  });

  test("'^='", () => {
    let v = 12;
    v as number ^= 10;

    expect(v).toBe(6);
  });

  test("'|=' after a union type", () => {
    let v = 5;
    v as number | 1 |= 6;

    expect(v).toBe(7);
  });
});

describe("a shift or bitwise assignment after a satisfies assertion", () => {
  test("'>>='", () => {
    let v = 12;
    v satisfies number >>= 2;

    expect(v).toBe(3);
  });

  test("'&='", () => {
    let v = 12;
    v satisfies number &= 10;

    expect(v).toBe(8);
  });
});

describe("the other assignment operators after an as assertion", () => {
  test("'='", () => {
    let v = 12;
    v as number = 2;

    expect(v).toBe(2);
  });

  test("'+='", () => {
    let v = 12;
    v as number += 2;

    expect(v).toBe(14);
  });

  test("'/=' is a division, not the start of a regular expression", () => {
    let v = 12;
    v as number /= 2;

    expect(v).toBe(6);
  });

  test("'-='", () => {
    let v = 12;
    v as number -= 2;

    expect(v).toBe(10);
  });

  test("'*='", () => {
    let v = 12;
    v as number *= 2;

    expect(v).toBe(24);
  });

  test("'%='", () => {
    let v = 12;
    v as number %= 5;

    expect(v).toBe(2);
  });

  test("'**='", () => {
    let v = 3;
    v as number **= 2;

    expect(v).toBe(9);
  });

  test("'&&='", () => {
    let v = 1;
    v as number &&= 9;

    expect(v).toBe(9);
  });

  test("'||='", () => {
    let v = 0;
    v as number ||= 9;

    expect(v).toBe(9);
  });

  test("'??=' assigns to a nullish value", () => {
    let v = null;
    v as number | null ??= 2;

    expect(v).toBe(2);
  });

  test("unparenthesized as assertion on a destructuring target still infers default name", () => {
    let x: any;
    [x as any = () => {}] = [];

    expect(x.name).toBe("x");
  });
});
