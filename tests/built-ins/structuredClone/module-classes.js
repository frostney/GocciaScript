/*---
description: structuredClone copies an instance of a class a module exports as an ordinary object, its private fields left behind
features: [structuredClone, AsyncLocalStorage]
---*/

import { AsyncLocalStorage, AsyncResource } from "node:async_hooks";

// A class that node:async_hooks or the test API defines is an ordinary class,
// as a script's is: its private fields are [[PrivateElements]], which HTML's
// StructuredSerializeInternal does not refuse, so the copy is a new Object
// with the instance's own enumerable data (Node copies an AsyncLocalStorage
// as {} too).

const expectPlainCopy = (value, expected) => {
  const clone = structuredClone(value);
  expect(Object.getPrototypeOf(clone)).toBe(Object.prototype);
  expect(clone).toEqual(expected);
};

describe("an instance of a class node:async_hooks exports", () => {
  test("an AsyncLocalStorage clones as an empty object", () => {
    expectPlainCopy(new AsyncLocalStorage(), {});
  });

  test("an AsyncLocalStorage with a name clones as an empty object", () => {
    expectPlainCopy(new AsyncLocalStorage({ name: "requests" }), {});
  });

  test("an AsyncResource clones as an empty object", () => {
    expectPlainCopy(new AsyncResource("x"), {});
  });

  test("an AsyncLocalStorage with data of its own clones as that data", () => {
    const storage = new AsyncLocalStorage();
    storage.label = "requests";
    expectPlainCopy(storage, { label: "requests" });
  });
});

describe("an object the test API hands out", () => {
  test("an asymmetric matcher from expect.any clones as an empty object", () => {
    expectPlainCopy(expect.any(Number), {});
  });

  test("an asymmetric matcher from expect.objectContaining clones as an empty object", () => {
    expectPlainCopy(expect.objectContaining({ a: 1 }), {});
  });

  test("the object expect returns clones as an empty object", () => {
    expectPlainCopy(expect(1), {});
  });

  test("the object expect(...).resolves returns clones as an empty object", () => {
    expectPlainCopy(expect(Promise.resolve(1)).resolves, {});
  });
});
