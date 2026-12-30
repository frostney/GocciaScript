/*---
description: A method named like a keyword such as `return`, `typeof` or `else` takes a type parameter list in a class body, which is no element
features: [jsx, types-as-comments]
---*/

// prettier-ignore
test("keyword-named methods with type parameters", () => {
  class C {
    return<T>(t: T) { return t; }
    typeof<T>(t: T) { return typeof t; }
    else<T>(t: T) { return [t]; }
  }
  const c = new C();
  expect([c.return(1), c.typeof(1), c.else(1)]).toEqual([1, "number", [1]]);
});
