/*---
description: A store site that added a property stops adding it once a prototype has an accessor or a read-only property of that name, however often the site and the prototype change
features: [Object.defineProperty]
---*/

// ES2026 §10.1.9.2 OrdinarySetWithOwnDescriptor: an assignment to a property
// the receiver does not have asks its prototype chain first. A setter there
// takes the value and a read-only property there refuses it, so an engine that
// remembers a store site's add has to forget it when a prototype changes. Each
// test repeats the change, because a site that adds again afterwards has to be
// forgotten again. "Warm" sites store often enough for the compiled tiers.

const warm = (call) => {
  for (const [i] of Array.from({ length: 2000 }).entries()) call(i);
};

const addsUntilSetter = (store, prototype, taken) => {
  store(Object.create(prototype), 1);
  store(Object.create(prototype), 2);
  Object.defineProperty(prototype, "x", { set(value) { taken.push(value); }, configurable: true });
  const receiver = Object.create(prototype);
  store(receiver, 3);
  const isAdded = Object.hasOwn(receiver, "x");
  delete prototype.x;
  const later = Object.create(prototype);
  store(later, 4);
  return [isAdded, later.x];
};

test("a setter takes the value each time the prototype gets one", () => {
  const store = (o, value) => { o.x = value; };
  const taken = [];
  const prototype = {};
  for (const _ of Array.from({ length: 5 })) {
    expect(addsUntilSetter(store, prototype, taken)).toEqual([false, 4]);
  }
  expect(taken).toEqual([3, 3, 3, 3, 3]);
});

test("a setter takes the value at a warm store site each time the prototype gets one", () => {
  const store = (o, value) => { o.x = value; };
  const taken = [];
  const prototype = {};
  for (const _ of Array.from({ length: 3 })) {
    warm((i) => store(Object.create(prototype), i));
    expect(addsUntilSetter(store, prototype, taken)).toEqual([false, 4]);
  }
  expect(taken).toEqual([3, 3, 3]);
});

test("a site that wrote an own property between two adds is forgotten too", () => {
  const store = (o, value) => { o.x = value; };
  const taken = [];
  const prototype = {};
  for (const _ of Array.from({ length: 5 })) {
    store(Object.create(prototype), 1);
    const own = { x: 0 };
    store(own, 2);
    expect(own.x).toBe(2);
    expect(addsUntilSetter(store, prototype, taken)).toEqual([false, 4]);
  }
  expect(taken).toEqual([3, 3, 3, 3, 3]);
});

test("a read-only property refuses the value at every one of several store sites", () => {
  const names = ["a", "b", "c", "d", "e", "f"];
  const stores = [
    (o, value) => { o.a = value; },
    (o, value) => { o.b = value; },
    (o, value) => { o.c = value; },
    (o, value) => { o.d = value; },
    (o, value) => { o.e = value; },
    (o, value) => { o.f = value; },
  ];
  const prototype = {};
  for (const _ of Array.from({ length: 3 })) {
    for (const store of stores) store(Object.create(prototype), 1);
    for (const name of names) {
      Object.defineProperty(prototype, name, { value: 0, writable: false, configurable: true });
    }
    for (const store of stores) expect(() => store(Object.create(prototype), 2)).toThrow(TypeError);
    for (const name of names) delete prototype[name];
  }
});

test("a class field is defined on the instance whatever the prototype has", () => {
  const taken = [];
  class Base {}
  class Child extends Base {
    x = 1;
  }
  for (const _ of Array.from({ length: 3 })) {
    expect(new Child().x).toBe(1);
    Object.defineProperty(Base.prototype, "x", { set(value) { taken.push(value); }, configurable: true });
    expect(Object.hasOwn(new Child(), "x")).toBe(true);
    delete Base.prototype.x;
  }
  expect(taken).toEqual([]);
});
