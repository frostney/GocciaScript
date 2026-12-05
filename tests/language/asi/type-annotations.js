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
