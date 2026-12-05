/*---
description: A type annotation with no initializer ends at the line break under ASI instead of running into the next statement
features: [automatic-semicolon-insertion, types-as-comments]
---*/

describe("ASI type annotations", () => {
  test("annotation without an initializer does not absorb the next statement", () => {
    let value: number
    value = 5

    expect(value).toBe(5);
  });

  test("the statement after an uninitialized annotation still runs", () => {
    let first: string
    let ran = false
    ran = true

    expect(first).toBeUndefined();
    expect(ran).toBe(true);
  });

  test("a statement in parentheses on the line after an annotation runs", () => {
    let ran = false
    let value: Shape
    (() => { ran = true })()

    expect(ran).toBe(true);
    expect(value).toBeUndefined();
  });

  test("a statement in parentheses on the line after an asserted type runs", () => {
    let ran = false
    const value = 1 as unknown
    (() => { ran = true })()

    expect(ran).toBe(true);
    expect(value).toBe(1);
  });

  test("a statement in parentheses on the line after a void annotation runs", () => {
    let count = 1
    let nothing: void
    (count = 5)

    expect(count).toBe(5);
    expect(nothing).toBeUndefined();
  });

  test("a call on the line after an asserted type runs", () => {
    const seen = []
    const value = 1 as unknown
    seen.push(value)

    expect(seen).toEqual([1]);
  });

  test("a statement on the line after an asserted array type runs", () => {
    let count = 0
    const value = 1 as unknown[]
    count++

    expect(count).toBe(1);
    expect(value).toBe(1);
  });

  test("a statement on the line after an asserted type argument list runs", () => {
    let count = 0
    const value = 1 as Array<unknown>
    count++

    expect(count).toBe(1);
    expect(value).toBe(1);
  });

  test("an assignment on the line after an array annotation runs", () => {
    let ran = false
    let values: number[]
    ran = true

    expect(ran).toBe(true);
    expect(values).toBeUndefined();
  });

  test("an if statement on the line after an asserted type runs", () => {
    let count = 0
    const value = 1 as unknown
    if (value === 1) { count = 2 }

    expect(count).toBe(2);
  });

  test("a declaration on the line after an asserted type runs", () => {
    const value = 1 as unknown
    const next = 2

    expect(value + next).toBe(3);
  });

  test("a template literal on the line after an annotation runs", () => {
    let count = 1
    let value: number
    `${count++}`

    expect(count).toBe(2);
    expect(value).toBeUndefined();
  });

  test("annotated declaration with an initializer is unchanged", () => {
    let value: number = 3
    const doubled = value * 2

    expect(doubled).toBe(6);
  });

  test("a union broken after the operator continues on the next line", () => {
    let value: string |
      number = "kept"

    expect(value).toBe("kept");
  });

  test("a union with each member's pipe leading its line continues", () => {
    let value:
      | string
      | number = "kept"

    expect(value).toBe("kept");
  });

  test("a leading-pipe union after an indexed type continues", () => {
    let value:
      | Array<string>["length"]
      | undefined = 3

    expect(value).toBe(3);
  });

  test("an annotation broken right after the colon continues", () => {
    let value:
      number = 4

    expect(value).toBe(4);
  });

  test("structured annotation spanning lines", () => {
    let config: {
      retries: number
    } = { retries: 2 }

    expect(config.retries).toBe(2);
  });

  test("a type query broken after typeof continues on the next line", () => {
    const source = "kept"
    let value: typeof
      source = source

    expect(value).toBe("kept");
  });

  test("a qualified name broken before its dot continues on the next line", () => {
    const shapes = { unit: 1 }
    let value: typeof shapes
      .unit = 2

    expect(value).toBe(2);
  });

  test("a qualified name broken after its dot continues on the next line", () => {
    const shapes = { unit: 1 }
    let unit = 0
    let value: typeof shapes.
      unit = 2

    expect(value).toBe(2);
    expect(unit).toBe(0);
  });

  test("a parameter's qualified name broken before its dot continues on the next line", () => {
    const shapes = { unit: 1 }
    const same = (a: typeof shapes
      .unit) => a

    expect(same(2)).toBe(2);
  });

  test("an arrow return type's qualified name broken before its dot continues on the next line", () => {
    const shapes = { unit: 1 }
    const four = (): typeof shapes
      .unit => 4

    expect(four()).toBe(4);
  });

  test("an import type's member broken before its dot continues on the next line", () => {
    let value: import("shapes")
      .Shape | number = 5

    expect(value).toBe(5);
  });

  test("an asserted type's qualified name broken before its dot continues on the next line", () => {
    const shapes = { unit: 1 }
    const value = 3 as typeof shapes
      .unit

    expect(value).toBe(3);
  });

  test("a dot that ends the line names no member when a declaration follows", () => {
    const shapes = { unit: 1 }
    let value: typeof shapes.
    let unit = 2

    expect(value).toBeUndefined();
    expect(unit).toBe(2);
  });

  test("an asserted type's dot that ends the line names no member when a declaration follows", () => {
    const shapes = { unit: 1 }
    const value = 3 as typeof shapes.
    let unit = 2

    expect(value).toBe(3);
    expect(unit).toBe(2);
  });

  test("a satisfied type's qualified name broken before its dot continues on the next line", () => {
    const shapes = { unit: 1 }
    const value = 3 satisfies typeof shapes
      .unit

    expect(value).toBe(3);
  });

  test("a namespace's member broken before its dot continues on the next line", () => {
    let format: Intl
      .NumberFormat | undefined = undefined

    expect(format).toBeUndefined();
  });

  test("a type query of this broken before its dot continues on the next line", () => {
    class Shape {
      unit = 1
      read() {
        let value: typeof this
          .unit = 2
        return value
      }
    }

    expect(new Shape().read()).toBe(2);
  });

  test("a bracket on the line after a qualified name starts a statement", () => {
    const shapes = { unit: [7] }
    let value: typeof shapes
      .unit
    [value] = shapes.unit

    expect(value).toBe(7);
  });

  test("a member call on the line after a conditional's alternate stays an expression", () => {
    const list = [1, 2]
    const pick = (flag) => flag ? (0) : list
      .map((n) => n * 2)

    expect(pick(false)).toEqual([2, 4]);
    expect(pick(true)).toBe(0);
  });
});
