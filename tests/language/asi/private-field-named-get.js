/*---
description: Under ASI a private field named get or set ends at its line, because the # and its name are one token
features: [automatic-semicolon-insertion, classes, private-fields]
---*/

// ES2026 §12.7 and §12.10: `get` alone on a line starts an accessor, `#get`
// is the name of a field.

test("a method on the line after a private field named get", () => {
  class C {
    #get
    one() { return [this.#get, 1] }
  }
  expect(new C().one()).toEqual([undefined, 1]);
});

test("a method on the line after a private field named set", () => {
  class C {
    #set
    one() { return [this.#set, 1] }
  }
  expect(new C().one()).toEqual([undefined, 1]);
});
