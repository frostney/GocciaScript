/*---
description: A type parameter list that starts the line after the function keyword or a function's name is read as type parameters, not as an element
features: [jsx, types-as-comments, compat-function]
---*/

const createElement = (tag: unknown, props: { id?: string } | null) => ({ tag, props });

// prettier-ignore
test("a function expression's type parameters on the line after the keyword", () => {
  const identity = function
  <T>(value: T): T {
    return value;
  };
  const named = function echo
  <T>(value: T): T {
    return value;
  };
  expect(identity("a")).toBe("a");
  expect(named("b")).toBe("b");
});

// prettier-ignore
test("a function declaration's type parameters on the line after its name", () => {
  function first
  <T>(values: T[]): T {
    return values[0];
  }
  async function later
  <T>(value: T): Promise<T> {
    return value;
  }
  expect(first([1, 2])).toBe(1);
  expect(later(2)).toBeInstanceOf(Promise);
});

// prettier-ignore
test("a generator's type parameters on the line after its name or star", () => {
  function* each
  <T>(value: T) {
    yield value;
  }
  const again = function*
  <T>(value: T) {
    yield value;
  };
  expect([...each("x"), ...again("y")]).toEqual(["x", "y"]);
});

// prettier-ignore
test("an element after a complete function is still an element", () => {
  function done() {}
  const element = <b id="after-function" />;
  expect(element.props.id).toBe("after-function");
});
