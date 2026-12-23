/*---
description: A line break may stand on either side of the dot before a private name
features: [classes, private-fields, optional-chaining]
---*/

// ES2026 §13.3: MemberExpression . PrivateIdentifier, and in an optional chain
// ?. PrivateIdentifier, with a line terminator allowed between the tokens.

test("a line break around the dot", () => {
  class C {
    #a = 1;
    read() {
      return this
        .#a + this.
        #a + this
        ?.#a;
    }
  }
  expect(new C().read()).toBe(3);
});
