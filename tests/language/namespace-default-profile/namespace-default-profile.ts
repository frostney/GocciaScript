/*---
description: A namespace runs under the default profile, with no compat flag
features: [namespace-declaration]
---*/

namespace Shapes {
  export let count = 0;
  const unit = 1;
  export const add = () => {
    count += unit;
    return count;
  };
  export namespace Square {
    export const sides = 4;
  }
}

namespace Shapes {
  export const twice = () => add() + add();
}

namespace Geometry.Units {
  export const cm = 0.01;
}

test("a namespace binds its object with no --compat-var or --compat-function", () => {
  expect(Shapes.add()).toBe(1);
  Shapes.count = 10;
  expect(Shapes.add()).toBe(11);
  expect(Shapes.twice()).toBe(25);
  expect(Shapes.Square.sides).toBe(4);
  expect(Geometry.Units.cm).toBe(0.01);
  expect("unit" in Shapes).toBe(false);
});
