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
});
