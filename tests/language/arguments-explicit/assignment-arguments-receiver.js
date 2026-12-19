/*---
description: Assignment to an unmapped arguments object's length keeps the property's attributes, also at a store site that has added length to ordinary objects of the arguments object's shape
features: [compat-function, compat-arguments-object, Symbol.iterator, Object.defineProperty]
---*/

// ES2026 §10.4.4.6 CreateUnmappedArgumentsObject gives the object an own
// length that is writable, not enumerable and configurable, so §10.1.9.2
// OrdinarySetWithOwnDescriptor writes only its value. An arguments object can
// have the same shape as an ordinary object with Object.prototype and the
// arguments object's own @@iterator and callee, so each store site below first
// adds length to such ordinary objects and then gets the arguments object.
// "Warm" sites do so 2,000 times, enough for the engine's compiled tiers. Each
// test has a store site of its own: closures of one function share its caches.

const warm = (call) => {
  for (const [i] of Array.from({ length: 2000 }).entries()) call(i);
};

function argumentsOf() {
  return arguments;
}

const lookalike = () => {
  const target = argumentsOf();
  const object = Object.create(Object.getPrototypeOf(target));
  for (const name of [Symbol.iterator, "callee"]) {
    Object.defineProperty(object, name, Object.getOwnPropertyDescriptor(target, name));
  }
  return object;
};

const expectLength = (args, value, indices) => {
  expect(Object.getOwnPropertyDescriptor(args, "length")).toEqual({
    value,
    writable: true,
    enumerable: false,
    configurable: true,
  });
  expect(Object.keys(args)).toEqual(indices);
};

test("an arguments object's length keeps its attributes after one ordinary object of its shape took the add", () => {
  const store = (o, x) => { o.length = x; };
  store(lookalike(), 0);
  const target = argumentsOf("a", "b");
  store(target, 1);
  expectLength(target, 1, ["0", "1"]);
});

test("an arguments object's length keeps its attributes after two ordinary objects of its shape took the add", () => {
  const store = (o, x) => { o.length = x; };
  store(lookalike(), 0);
  store(lookalike(), 0);
  const target = argumentsOf("a", "b");
  store(target, 0);
  expectLength(target, 0, ["0", "1"]);
});

test("an arguments object's length keeps its attributes after 2,000 ordinary objects of its shape took the add", () => {
  const store = (o, x) => { o.length = x; return x * 2; };
  warm((i) => store(lookalike(), i));
  const target = argumentsOf("a", "b");
  store(target, 1);
  expectLength(target, 1, ["0", "1"]);
});
