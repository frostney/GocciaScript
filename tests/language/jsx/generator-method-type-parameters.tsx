/*---
description: A `<` after a generator method's name in a class body is its type parameter list, whatever the name and modifiers, not an element
features: [jsx, types-as-comments]
---*/

// prettier-ignore
test("generator methods with type parameters", () => {
  class C {
    *return<T>(k: T) { yield k; }
    async *m<T>(k: T) { yield k; }
    static *g<T>(k: T) { yield k; }
    x = 1;
    *n<T>(k: T) { yield k; }
  }
  expect([new C().return(1).next().value, C.g(2).next().value]).toEqual([1, 2]);
});
