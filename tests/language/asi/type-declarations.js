/*---
description: Where a type declaration broken across lines ends under ASI
features: [automatic-semicolon-insertion, types-as-comments]
---*/

// `export` is only valid at module scope, so the exported form is declared
// here rather than inside its test.
export type ExportedGroupId =
  | "names"
  | "functions"

const exportedGroup = "functions"

const exportedShapes = { unit: 1 }

export type ExportedUnit = typeof exportedShapes
  .unit

const exportedUnit = exportedShapes.unit

// An import alias is only valid at module scope too.
import type AliasedUnit = exportedShapes
  .unit

const aliasedUnit = exportedShapes.unit

describe("ASI type declarations", () => {
  test("a union with leading pipes is erased whole", () => {
    type GroupId =
      | "names"
      | "functions"

    const group = "names"

    expect(group).toBe("names");
  });

  test("an exported union with leading pipes is erased whole", () => {
    expect(exportedGroup).toBe("functions");
  });

  test("a type body broken right after the '=' is erased whole", () => {
    type Named =
      MissingReferenceType

    const named = { id: 1 }

    expect(named.id).toBe(1);
  });

  test("an intersection with leading ampersands is erased whole", () => {
    type Combined =
      & { left: number }
      & { right: number }

    const combined = { left: 1, right: 2 }

    expect(combined.left + combined.right).toBe(3);
  });

  test("a function type broken before its arrow is erased whole", () => {
    type Handler = (value: number)
      => string

    const handler = (value) => `${value}`

    expect(handler(7)).toBe("7");
  });

  test("a conditional type broken before its branches is erased whole", () => {
    type Unwrap<T> = T extends Array<infer U>
      ? U
      : T

    const unwrapped = 5

    expect(unwrapped).toBe(5);
  });

  test("a qualified name broken before its dot is erased whole", () => {
    const shapes = { unit: 1 }

    type Unit = typeof shapes
      .unit

    const kept = shapes.unit

    expect(kept).toBe(1);
  });

  test("a qualified name broken after its dot is erased whole", () => {
    const shapes = { unit: 1 }

    type Unit = typeof shapes.
      unit

    const kept = shapes.unit

    expect(kept).toBe(1);
  });

  test("a dot that ends the line names no member when a declaration follows", () => {
    const shapes = { unit: 1 }

    type Unit = typeof shapes.
    const kept = shapes.unit

    expect(kept).toBe(1);
  });

  test("a dot that ends the line names no member when a parenthesized statement follows", () => {
    const shapes = { unit: 1 }
    let ran = false

    type Unit = typeof shapes.
    (ran = true)

    expect(ran).toBe(true);
  });

  test("a dot that ends the line names no member when an array literal follows", () => {
    const shapes = { unit: 1 }
    const seen = []

    type Unit = typeof shapes.
    [1, 2].forEach((n) => seen.push(n))

    expect(seen).toEqual([1, 2]);
  });

  test("an import type's member broken before its dot is erased whole", () => {
    let ran = false

    type Shape = import("shapes")
      .Shape

    ran = true

    expect(ran).toBe(true);
  });

  test("an exported qualified name broken before its dot is erased whole", () => {
    expect(exportedUnit).toBe(1);
  });

  test("an import alias broken before its dot is erased whole", () => {
    expect(aliasedUnit).toBe(1);
  });

  test("a declared constant's type query broken before its dot is erased whole", () => {
    const shapes = { unit: 1 }

    declare const declaredUnit: typeof shapes
      .unit

    const kept = shapes.unit

    expect(kept).toBe(1);
  });

  test("a type query of `this` broken before its dot is erased whole", () => {
    class Shapes {
      unit = 1

      read() {
        type Unit = typeof this
          .unit

        return this.unit
      }
    }

    expect(new Shapes().read()).toBe(1);
  });

  test("the statement after an erased multi-line type still runs", () => {
    let ran = false

    type Ignored =
      | "a"
      | "b"

    ran = true

    expect(ran).toBe(true);
  });

  // TypeScript reports a missing '=' here. The head is erased without an
  // error, and the next line is a statement of its own.
  test("an alias head with no '=' on the next line ends at its line break", () => {
    let ran = false

    type Unfinished
    ran = true

    expect(ran).toBe(true);
  });
});
