/*---
description: TypeScript's `abstract` on a class and its members is erased; abstract members without a body have no runtime presence
features: [types-as-comments]
---*/

abstract class Shape {
  abstract area(): number;
  abstract name: string;
  abstract readonly sides?: number;
  abstract get label(): string;
  abstract set label(value: string);
  abstract accessor scale: number;
  protected abstract resize(factor: number): void;
  public abstract override toString(): string;

  describe(): string {
    return "area " + this.area();
  }
}

class Square extends Shape {
  constructor(side: number) {
    super();
    this.side = side;
  }

  area(): number {
    return this.side * this.side;
  }
}

test("an abstract class is an ordinary class at run time", () => {
  const square = new Square(3);
  expect(square.describe()).toBe("area 9");
  expect(square instanceof Shape).toBe(true);
  expect(typeof Shape).toBe("function");
});

test("abstract members without a body or initializer are erased", () => {
  expect(Object.getOwnPropertyNames(Shape.prototype)).toEqual([
    "constructor",
    "describe",
  ]);
  const square = new Square(2);
  expect(Object.keys(square)).toEqual(["side"]);
  expect("name" in square).toBe(false);
  expect("sides" in square).toBe(false);
  expect("label" in Shape.prototype).toBe(false);
  expect("scale" in square).toBe(false);
});

test("constructing an abstract class is not checked at run time", () => {
  const shape = new Shape();
  expect(shape instanceof Shape).toBe(true);
  expect(typeof shape.area).toBe("undefined");
});

test("an abstract class's source text starts at class", () => {
  abstract class Named {}
  expect(Named.toString()).toBe("class Named {}");
});

test("abstract members with a body or an initializer keep it", () => {
  abstract class Kept {
    abstract method() {
      return 1;
    }
    abstract field = 2;
    abstract get value() {
      return 3;
    }
  }
  const kept = new Kept();
  expect(kept.method()).toBe(1);
  expect(kept.field).toBe(2);
  expect(kept.value).toBe(3);
});

test("a class field's type can end at the closing brace", () => {
  abstract class Last {
    abstract size: number
  }
  class Plain {
    count: number
  }
  expect(Object.keys(new Last())).toEqual([]);
  expect(Object.keys(new Plain())).toEqual(["count"]);
});

test("a modifier word before a name-only token names the member", () => {
  class Words {
    abstract = 1;
    readonly = 2;
    public;
    override: number;
    protected?: string;
    private() {
      return 3;
    }
  }
  const words = new Words();
  expect(words.abstract).toBe(1);
  expect(words.readonly).toBe(2);
  expect("public" in words).toBe(true);
  expect("override" in words).toBe(true);
  expect("protected" in words).toBe(true);
  expect(words.private()).toBe(3);
});

test("abstract stays an identifier when class does not follow it", () => {
  const abstract = 8;
  expect(abstract / 2).toBe(4);
  const table = { abstract: 1 };
  expect(table.abstract).toBe(1);
});

test("a decorated abstract class keeps its decorator", () => {
  const seen = [];
  const mark = (value, context) => {
    seen.push(context.name);
  };
  @mark
  abstract class Decorated {}
  expect(seen).toEqual(["Decorated"]);
  expect(typeof Decorated).toBe("function");
});
