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

test("a setter takes the value after the site wrote to an own property while the prototype changed", () => {
  const store = (o, value) => { o.x = value; };
  const taken = [];
  const prototype = {};
  const setter = { set(value) { taken.push(value); }, configurable: true };
  for (const _ of Array.from({ length: 3 })) {
    store(Object.create(prototype), 1);
    const own = { x: 0 };
    store(own, 2);
    Object.defineProperty(prototype, "x", setter);
    store(own, 3);
    expect(own.x).toBe(3);
    delete prototype.x;
    const added = Object.create(prototype);
    store(added, 4);
    expect(added.x).toBe(4);
    Object.defineProperty(prototype, "x", setter);
    const receiver = Object.create(prototype);
    store(receiver, 5);
    expect(Object.hasOwn(receiver, "x")).toBe(false);
    delete prototype.x;
  }
  expect(taken).toEqual([5, 5, 5]);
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
