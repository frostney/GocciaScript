/*---
description: Pattern matching guard patterns (draft IfPattern and same-line postfix guards)
features: [pattern-matching]
---*/

// The Stage 1 pattern-matching draft defines `IfPattern : if ( Expression )` as
// a pattern atom combined with `and`, `or` or `not`, or used standalone.
// GocciaScript also keeps its same-line postfix guard form.
describe("pattern matching guards", () => {
  test("and if guard succeeds when pattern and condition both match", () => {
    const value = 5;
    expect(value is 5 and if (value > 3)).toBe(true);
  });

  test("and if guard fails when condition is false", () => {
    const value = 5;
    expect(value is 5 and if (value > 10)).toBe(false);
  });

  test("and if guard short-circuits when the left pattern fails", () => {
    let evaluated = false;
    const value = 5;
    const matched = value is 4 and if ((evaluated = true));

    expect(matched).toBe(false);
    expect(evaluated).toBe(false);
  });

  test("standalone if pattern evaluates a truthy condition", () => {
    const value = 5;
    expect(value is if (value > 3)).toBe(true);
  });

  test("standalone if pattern evaluates a falsy condition", () => {
    const value = 5;
    expect(value is if (value > 10)).toBe(false);
  });

  test("standalone if pattern evaluates subject before guard expression", () => {
    const order = [];
    const readSubject = () => {
      order.push("subject");
      return 5;
    };
    const checkGuard = () => {
      order.push("guard");
      return true;
    };

    expect(readSubject() is if (checkGuard())).toBe(true);
    expect(order).toEqual(["subject", "guard"]);
  });

  test("and if guard reads bindings from the preceding pattern", () => {
    const value = { x: 4 };
    let result = 0;

    if (value is { x: const x } and if (x > 3)) {
      result = x;
    }

    expect(result).toBe(4);
  });

  test("and if guard does not leak bindings when condition fails", () => {
    const value = { x: 2 };
    let entered = false;

    if (value is { x: const leaked } and if (leaked > 3)) {
      entered = true;
    }

    expect(entered).toBe(false);
    expect(() => leaked).toThrow(ReferenceError);
  });

  test("and if guard combines with an as binding on the left pattern", () => {
    const value = { x: 4 };
    let result = 0;

    if (value is { x: const x } as const whole and if (x > 3)) {
      result = x + whole.x;
    }

    expect(result).toBe(8);
    expect(() => whole).toThrow(ReferenceError);
  });

  test("standalone if pattern accepts a same-line as binding", () => {
    let captured = 0;

    if (7 is if (true) as const matched) {
      captured = matched;
    }

    expect(captured).toBe(7);
  });

  test("not negates an if pattern", () => {
    const value = 5;
    expect(value is not if (value > 10)).toBe(true);
    expect(value is not if (value > 3)).toBe(false);
  });

  test("or combines a pattern with an if pattern", () => {
    const value = 5;
    expect(value is 1 or if (value > 3)).toBe(true);
    expect(value is 1 or if (value > 10)).toBe(false);
  });

  test("parenthesized if pattern matches", () => {
    const value = 5;
    expect(value is (if (value > 3))).toBe(true);
  });

  test("chained and if guards evaluate left to right", () => {
    const value = 5;
    expect(value is 5 and if (value > 3) and if (value < 10)).toBe(true);
    expect(value is 5 and if (value > 3) and if (value > 10)).toBe(false);
  });

  test("nested if pattern works inside an array pattern", () => {
    expect([4, 0] is [const x, if (x > 3)]).toBe(true);
    expect([2, 0] is [const x, if (x > 3)]).toBe(false);
  });

  test("nested if pattern works inside an object pattern", () => {
    expect({ a: 4, b: 0 } is { a: const a, b: if (a > 3) }).toBe(true);
    expect({ a: 2, b: 0 } is { a: const a, b: if (a > 3) }).toBe(false);
  });

  test("match arm accepts an and if guard", () => {
    const classify = (value) => match (value) {
      { x: const x } and if (x > 3): x * 2;
      { x: const x }: x;
      default: -1;
    };

    expect(classify({ x: 5 })).toBe(10);
    expect(classify({ x: 2 })).toBe(2);
  });

  test("match arm accepts a standalone if pattern", () => {
    const classify = (value) => match (value) {
      if (value > 10): "large";
      if (value > 3): "medium";
      default: "small";
    };

    expect(classify(12)).toBe("large");
    expect(classify(5)).toBe("medium");
    expect(classify(1)).toBe("small");
  });

  test("for-of pattern filter accepts an and if guard", () => {
    const seen = [];
    for (const item is { x: const x } and if (x > 2) of [{ x: 1 }, { x: 3 }, { y: 4 }, { x: 5 }]) {
      seen.push(x);
    }

    expect(seen).toEqual([3, 5]);
  });

  test("for-of pattern filter accepts a standalone if pattern", () => {
    const seen = [];
    for (const item is if (item > 2) of [1, 3, 2, 4]) {
      seen.push(item);
    }

    expect(seen).toEqual([3, 4]);
  });

  test("for-await-of pattern filter accepts an and if guard", async () => {
    const seen = [];
    const items = [Promise.resolve({ x: 1 }), Promise.resolve({ x: 4 })];
    for await (const item is { x: const x } and if (x > 2) of items) {
      seen.push(x);
    }

    expect(seen).toEqual([4]);
  });

  test("catch pattern accepts an and if guard", () => {
    let captured = 0;

    try {
      throw { code: 503 };
    } catch (error is { code: const code } and if (code >= 500)) {
      captured = code;
    }

    expect(captured).toBe(503);
  });

  test("catch pattern accepts a standalone if pattern", () => {
    let caught = false;

    try {
      throw { retryable: true };
    } catch (error is if (error.retryable)) {
      caught = true;
    }

    expect(caught).toBe(true);
  });

  test("and if guard spans a line break after and", () => {
    const value = 5;
    let entered = false;

    if (value is 5 and
      if (value > 3)) {
      entered = true;
    }

    expect(entered).toBe(true);
  });

  test("and if guard spans a line break before and", () => {
    const value = 5;
    let entered = false;

    if (value is 5
      and if (value > 3)) {
      entered = true;
    }

    expect(entered).toBe(true);
  });

  test("match arm and if guard spans a line break", () => {
    const value = 5;
    const result = match (value) {
      5
      and if (value > 3): "matched";
      default: "other";
    };

    expect(result).toBe("matched");
  });

  test("if guard condition allows the in operator", () => {
    const obj = { ok: true };
    expect(5 is 5 and if ("ok" in obj)).toBe(true);
  });

  // Guards for neighboring valid syntax that already passes on main.
  test("same-line postfix guard still matches", () => {
    const value = 5;
    expect(value is 5 if (value > 3)).toBe(true);
    expect(value is 5 if (value > 10)).toBe(false);
  });

  test("same-line postfix guard after as binding still matches", () => {
    const value = { x: 4 };
    let result = 0;

    if (value is { x: const x } as const whole if (x > 3)) {
      result = x + whole.x;
    }

    expect(result).toBe(8);
  });

  test("same-line postfix guard in a match arm still matches", () => {
    const value = 5;
    const result = match (value) {
      5 if (value > 3): "yes";
      default: "no";
    };

    expect(result).toBe("yes");
  });

  test("same-line postfix guard after a multiline object pattern still matches", () => {
    const value = { x: 4 };
    let result = 0;

    if (value is {
      x: const x
    } if (x > 3)) {
      result = x;
    }

    expect(result).toBe(4);
  });
});
