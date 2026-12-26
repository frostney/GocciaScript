/*---
description: In a JSX file, a type parameter list that starts the line after a declaration's or a method's name is read as type parameters, not as an element
features: [jsx, types-as-comments]
---*/

const createElement = (tag, props) => ({ tag, props });

// prettier-ignore
test("a class's, an interface's and a type alias's type parameters on the next line", () => {
  class Box
  <T> {
    value = "box";
  }
  interface Pair
  <A, B> {
    first: A;
    second: B;
  }
  type Wrap
  <T> = { inner: T };
  const wrapped: Wrap<number> = { inner: 2 };
  expect(new Box().value).toBe("box");
  expect(wrapped.inner).toBe(2);
});

// prettier-ignore
test("a method's type parameters on the line after its name", () => {
  class Methods {
    plain
    <T>(value: T): T {
      return value;
    }
    static shared
    <T>(value: T): T {
      return value;
    }
  }
  expect(new Methods().plain("a")).toBe("a");
  expect(Methods.shared("b")).toBe("b");
});

// prettier-ignore
test("an element after a complete class is still an element", () => {
  class Done {}
  const element = <b id="after-class" />;
  expect(element.props.id).toBe("after-class");
});
