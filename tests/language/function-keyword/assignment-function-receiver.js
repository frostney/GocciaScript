/*---
description: Assignment to the prototype of a function made by the function keyword keeps the property's attributes, also at a store site that has added prototype to ordinary objects of the function's shape
features: [compat-function, generators, async-iteration, Object.defineProperty, Object.setPrototypeOf, Reflect]
---*/

// ES2026 §10.2.5 MakeConstructor gives a function made by a function
// declaration or expression an own prototype that is writable, not enumerable
// and not configurable from the start; a generator function and an async
// generator function get one with the same attributes (§15.5.4, §15.6.4).
// §10.1.9.2 OrdinarySetWithOwnDescriptor therefore writes only its value: the
// attributes stay. Before its first read such a function can have the same
// shape as an ordinary object with Function.prototype and the function's own
// length and name, so each store site below first adds prototype to such
// ordinary objects and then gets the function. "Warm" sites do so 2,000 times,
// enough for the engine's compiled tiers. The three tests of a describe block
// have a store site each. The three kinds of function below run the same
// block, so they share those three sites (closures of one function share its
// caches), and each case first gives the site ordinary objects of its own
// function's shape again.

const warm = (call) => {
  for (const [i] of Array.from({ length: 2000 }).entries()) call(i);
};

const lookalike = (target) => {
  const object = Object.create(Object.getPrototypeOf(target));
  for (const name of ["length", "name"]) {
    Object.defineProperty(object, name, Object.getOwnPropertyDescriptor(target, name));
  }
  return object;
};

const kept = (value) => ({
  value,
  writable: true,
  enumerable: false,
  configurable: false,
});

// %GeneratorFunction.prototype% and %AsyncGeneratorFunction.prototype% have a
// read-only prototype, which an ordinary object inheriting from them cannot
// take by assignment, so the generator functions here inherit from
// Function.prototype instead; their own prototype is unchanged.
const withFunctionPrototype = (target) => Object.setPrototypeOf(target, Function.prototype);

const kinds = {
  "a function expression": () => function () {},
  "a generator function": () => withFunctionPrototype(function* () {}),
  "an async generator function": () => withFunctionPrototype(async function* () {}),
};

for (const [label, make] of Object.entries(kinds)) {
  describe(`assignment to the prototype of ${label}`, () => {
    test("keeps its attributes after one ordinary object of its shape took the add", () => {
      const store = (o) => { o.prototype = 5; };
      store(lookalike(make()));
      const target = make();
      store(target);
      expect(Object.getOwnPropertyDescriptor(target, "prototype")).toEqual(kept(5));
    });

    test("keeps its attributes after two ordinary objects of its shape took the add", () => {
      const store = (o) => { o.prototype = 5; };
      store(lookalike(make()));
      store(lookalike(make()));
      const target = make();
      store(target);
      expect(Object.getOwnPropertyDescriptor(target, "prototype")).toEqual(kept(5));
    });

    test("keeps its attributes after 2,000 ordinary objects of its shape took the add", () => {
      const store = (o, x) => { o.prototype = x; return x * 2; };
      warm((i) => store(lookalike(make()), i));
      const target = make();
      store(target, 5);
      expect(Object.getOwnPropertyDescriptor(target, "prototype")).toEqual(kept(5));
    });
  });
}

test("a function declaration's prototype keeps its attributes after an ordinary object of its shape took the add", () => {
  function declared() {}
  const store = (o) => { o.prototype = 5; };
  store(lookalike(declared));
  store(declared);
  expect(Object.getOwnPropertyDescriptor(declared, "prototype")).toEqual(kept(5));
  expect(Reflect.deleteProperty(declared, "prototype")).toBe(false);
});

test("an arrow function takes prototype as an ordinary property after an ordinary object of its shape did", () => {
  const store = (o, x) => { o.prototype = x; return x * 2; };
  warm((i) => store(lookalike(() => 1), i));
  const target = () => 1;
  store(target, 5);
  expect(Object.getOwnPropertyDescriptor(target, "prototype")).toEqual({
    value: 5,
    writable: true,
    enumerable: true,
    configurable: true,
  });
});
