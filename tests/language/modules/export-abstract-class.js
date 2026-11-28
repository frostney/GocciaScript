/*---
description: an exported abstract class, named or default, exports the class with `abstract` erased
features: [modules, types-as-comments]
---*/

import Base, { Shape, localDefaultName } from "./helpers/abstract-classes.js";

test("export abstract class exports the class", () => {
  class Square extends Shape {
    area(): number {
      return 4;
    }
  }
  expect(new Square().describe()).toBe("area 4");
  expect(Object.getOwnPropertyNames(Shape.prototype)).toEqual([
    "constructor",
    "describe",
  ]);
});

test("export default abstract class exports and binds the class", () => {
  expect(Base.label()).toBe("abstract default class");
  expect(localDefaultName).toBe("Base");
  expect(Object.keys(new Base())).toEqual([]);
});
