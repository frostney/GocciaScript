/*---
description: A '/' after type arguments or an asserted type divides in a type alias, an interface and a declare declaration, which are erased whole
features: [types-as-comments]
---*/

describe("a / after type syntax in a declaration that is erased whole", () => {
  // Nothing in an erased declaration runs, so each test shows that the code
  // after the declarations does.
  test("divides in a type alias", () => {
    type Key = { [new Box<number> / 2]: string };
    type Asserted = { [x as Array<number> / 2]: string };
    type Nested = { [(new Box<Map<string, number>> / 2)]: string } | [{ [`${x satisfies Array<number> / 2}`]: string }];
    type Default = (p: number = new Box<number> / 2, q: number = (x as Array<number> / 2)) => void;
    type Generic<T = { [new Box<number> / 2]: string }> = T;
    const ran = 6 / 2;
    expect(ran).toBe(3);
  });

  test("divides in an interface", () => {
    interface Members {
      [new Box<number> / 2]: string;
      [`${(x as Array<number> / 2)}`]: string;
      method(p?: { [new Box<number> / 2]: string }): { [x as Array<number> / 2]: string };
    }
    interface Heritage<T extends { [new Box<number> / 2]: string }> extends Base<{ [new Box<number> / 2]: T }> {}
    const ran = 6 / 2;
    expect(ran).toBe(3);
  });

  test("divides in the superclass of an ambient class", () => {
    declare class Tagged extends tag`${new Box<number> / 2}a${[x as Array<number> / 2]}` {}
    declare class Literal extends { k: new Box<number> / 2, m() { return x as Array<number> / 2; } } {}
    declare class Called extends call(new Box<number> / 2)<string> {
      name: string;
    }
    const ran = 6 / 2;
    expect(ran).toBe(3);
  });

  test("divides in the body of a namespace", () => {
    declare namespace Shapes {
      const y: { [new Box<number> / 2]: string };
      const half = x as Array<number> / 2;
      function area(p: { [(new Box<number> / 2)]: string }): void;
      namespace Inner {
        type Key = { [`${new Box<number> / 2}`]: string };
      }
    }
    const ran = 6 / 2;
    expect(ran).toBe(3);
  });

  test("keeps a regular expression where an operand is expected", () => {
    type Pattern = { [/[}\])]/.source]: string; [new Box<number> / /[}\])]/.lastIndex]: string };
    interface Patterns {
      [(/[}\])]/g as RegExp).source]: string;
    }
    const ran = /[}\])]/.test("}");
    expect(ran).toBe(true);
  });

  test("a regular expression on the line after a declaration stays one", () => {
    type Key = { [new Box<number> / 2]: string };
    /[}\])]/.test("}");
    interface Members { [new Box<number> / 2]: string }
    /[}\])]/.test("}");
    const ran = 6 / 2;
    expect(ran).toBe(3);
  });
});
