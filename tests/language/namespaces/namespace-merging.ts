/*---
description: Namespaces of one name merge into one object, and a namespace merges with a function or class declared before it
features: [namespace-declaration]
---*/

namespace Settings {
  export const theme = "dark";
}

namespace Settings {
  export const fontSize = 14;
  export const describe = () => `${theme} ${fontSize}`;
}

test("a second namespace of the name adds to the first one's object", () => {
  expect(Settings.theme).toBe("dark");
  expect(Settings.fontSize).toBe(14);
});

test("a name another declaration of the namespace exports reads the object's property", () => {
  expect(Settings.describe()).toBe("dark 14");
  Settings.theme = "light";
  expect(Settings.describe()).toBe("light 14");
});

function greet(name: string) {
  return `Hello, ${name}${greet.punctuation}`;
}
namespace greet {
  export const punctuation = "!";
}

test("a namespace after a function of its name adds properties to the function", () => {
  expect(typeof greet).toBe("function");
  expect(greet("Ada")).toBe("Hello, Ada!");
});

class Point {
  x: number;
  y: number;
  constructor(x: number, y: number) {
    this.x = x;
    this.y = y;
  }
}
namespace Point {
  export const origin = () => new Point(0, 0);
}

test("a namespace after a class of its name adds static members to the class", () => {
  const origin = Point.origin();
  expect(origin instanceof Point).toBe(true);
  expect(origin.x).toBe(0);
});

namespace Types {
  interface Shape { sides: number }
  export type Name = string;
}

test("a namespace holding only types binds nothing", () => {
  expect(typeof Types).toBe("undefined");
});

enum Direction { Up, Down }
namespace Direction {
  export type Vertical = "Up" | "Down";
}

test("a namespace holding only types may share an enum's name", () => {
  expect(Direction.Down).toBe(1);
});

namespace Empty {}

test("an empty namespace binds nothing", () => {
  expect(typeof Empty).toBe("undefined");
});

namespace OnlyStatement {
  ;
}

test("a namespace with any statement is instantiated", () => {
  expect(typeof OnlyStatement).toBe("object");
});
