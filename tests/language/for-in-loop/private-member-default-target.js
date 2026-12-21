/*---
description: A for-in head destructures each key into a private member target with a default
features: [compat-for-in-loop, destructuring, class-fields-private]
---*/

test("destructures each key into a private member target, using the default for an empty key", () => {
  class Box {
    #x = 0;

    run() {
      const history = [];
      for ([this.#x = 3] in { ab: 1, "": 2 }) {
        history.push(this.#x);
      }
      return history;
    }
  }

  expect(new Box().run()).toEqual(["a", 3]);
});
