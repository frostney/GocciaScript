/*---
description: In a parameter default, a constructor without arguments that ends a line leaves nothing to the next line, whose '<' is a comparison
features: [automatic-semicolon-insertion, types-as-comments, new-expression, default-parameters]
---*/

class Box {
  valueOf() {
    return 6;
  }
}
const two = 2;
class Maker {
  constructor() {
    return Box;
  }
}

describe("a constructor that ends at a line break, in a parameter default", () => {
  test("another constructor on the next line starts a count of its own", () => {
    const read = (run = () => {
      new Box
      const text = new Box() < two > /\)/;
      return text;
    }) => run();
    const bare = (run = () => {
      new Box
      new Box() < two > /\)/;
      return "ran";
    }) => run();
    expect(read()).toBe(false);
    expect(bare()).toBe("ran");
  });

  test("so does an operator, a group or a template after one", () => {
    const negated = (run = () => {
      new Box
      !(two) < two > /\)/;
      return "ran";
    }) => run();
    const nested = (run = () => {
      new new Maker
      !`${two}` < two > /\)/;
      return "ran";
    }) => run();
    expect(negated()).toBe("ran");
    expect(nested()).toBe("ran");
  });

  test("the constructor's own type arguments still divide", () => {
    const half = (run = () => {
      new Box
      return new Box<number> / 2;
    }) => run();
    const nested = (run = () => {
      const value = new
        Box<number> / 3
      return value
    }) => run();
    expect(half()).toBe(3);
    expect(nested()).toBe(2);
  });
});
