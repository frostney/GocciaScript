/*---
description: A generic class's or method's head ends at its body or its parameters, and what follows runs
features: [types-as-comments]
---*/

// A generic class's or method's head reads the token after its type
// parameters, or after the type arguments of its `extends` and `implements`
// clauses, as no expression's start: a `/` there is refused where the head
// stands (scripts/test-cli-parser.ts). What follows the head is read as before.
describe("the token after the type parameters of a class or a method", () => {
  test("a regular expression on the line after a generic class's body runs", () => {
    let matched = false;
    class Box<T> {}
    /x/.test("x") && (matched = true);
    expect(matched).toBe(true);
  });

  test("a generic class expression's body can be divided", () => {
    const quotient = class Box<T> {} / 2;
    expect(Number.isNaN(quotient)).toBe(true);
  });

  test("a generic method's parameter list follows its type parameters", () => {
    class Box {
      echo<T>(value: T): T {
        return value;
      }
    }
    expect(new Box().echo(5)).toBe(5);
  });

  test("a class whose extends and implements clauses have type arguments runs", () => {
    interface Named<T> { name: T }
    class Base<T> {
      value = 6;
    }
    class Box<T> extends Base<T> implements Named<string> {
      name = "box";
    }
    expect(new Box<number>().value).toBe(6);
  });

  test("regular expressions in field initializers, computed keys, default parameters and decorators stay regular expressions", () => {
    let decorated = false;
    const tag = (pattern: RegExp) => (value: unknown) => {
      decorated = pattern.test("x");
      return value;
    };
    @tag(/x/)
    class Box {
      field = /x/;
      accessor stored = /y/;
      static shared = /z/;
      [/x/.source](value: RegExp = /w/) {
        return this.field.test("x") && this.stored.test("y") && Box.shared.test("z") && value.test("w");
      }
    }
    const box = new Box();
    expect(decorated).toBe(true);
    expect(box.x()).toBe(true);
  });
});
