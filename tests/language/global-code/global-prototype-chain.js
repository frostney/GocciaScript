/*---
description: >
  Global identifier lookups see own properties of objects on globalThis's prototype chain per
  ES2026 §9.1.1.4.1 HasBinding, and a bare assignment to such a name is the global object's [[Set]]
  (§9.1.1.2.5 SetMutableBinding), which the object that owns the property decides.
---*/

import * as ns from "./helpers/exported-value.js";

test("global scope lookup sees Array length on globalThis prototype chain", () => {
  const originalProto = Object.getPrototypeOf(globalThis);
  try {
    const arr = [1, 2];
    Object.setPrototypeOf(globalThis, arr);
    expect(typeof length).toBe("number");
    expect(length).toBe(2);
  } finally {
    Object.setPrototypeOf(globalThis, originalProto);
  }
});

test("global scope lookup sees String object length on globalThis prototype chain", () => {
  const originalProto = Object.getPrototypeOf(globalThis);
  try {
    const str = new String("abc");
    Object.setPrototypeOf(globalThis, str);
    expect(typeof length).toBe("number");
    expect(length).toBe(3);
  } finally {
    Object.setPrototypeOf(globalThis, originalProto);
  }
});

test("global scope lookup sees module namespace exports on globalThis prototype chain", () => {
  const originalProto = Object.getPrototypeOf(globalThis);
  try {
    Object.setPrototypeOf(globalThis, ns);
    expect(typeof exportedFromNamespace).toBe("number");
    expect(exportedFromNamespace).toBe(41);
  } finally {
    Object.setPrototypeOf(globalThis, originalProto);
  }
});

test("bare assignment to an Array's length on globalThis prototype chain adds a global property", () => {
  const originalProto = Object.getPrototypeOf(globalThis);
  try {
    const arr = [1, 2];
    Object.setPrototypeOf(globalThis, arr);
    length = 5;
    expect(Object.hasOwn(globalThis, "length")).toBe(true);
    expect(globalThis.length).toBe(5);
    expect(arr.length).toBe(2);
  } finally {
    delete globalThis.length;
    Object.setPrototypeOf(globalThis, originalProto);
  }
});

test("bare assignment to a String object's length on globalThis prototype chain throws", () => {
  const originalProto = Object.getPrototypeOf(globalThis);
  try {
    Object.setPrototypeOf(globalThis, new String("abc"));
    expect(() => {
      length = 5;
    }).toThrow(TypeError);
    expect(Object.hasOwn(globalThis, "length")).toBe(false);
    expect(length).toBe(3);
  } finally {
    delete globalThis.length;
    Object.setPrototypeOf(globalThis, originalProto);
  }
});

test("bare assignment to a frozen Array's length on globalThis prototype chain throws", () => {
  const originalProto = Object.getPrototypeOf(globalThis);
  try {
    Object.setPrototypeOf(globalThis, Object.freeze([1, 2]));
    expect(() => {
      length = 5;
    }).toThrow(TypeError);
    expect(Object.hasOwn(globalThis, "length")).toBe(false);
    expect(length).toBe(2);
  } finally {
    delete globalThis.length;
    Object.setPrototypeOf(globalThis, originalProto);
  }
});

test("bare assignment to a module namespace export on globalThis prototype chain throws", () => {
  const originalProto = Object.getPrototypeOf(globalThis);
  try {
    Object.setPrototypeOf(globalThis, ns);
    expect(() => {
      exportedFromNamespace = 1;
    }).toThrow(TypeError);
    expect(Object.hasOwn(globalThis, "exportedFromNamespace")).toBe(false);
    expect(exportedFromNamespace).toBe(41);
  } finally {
    delete globalThis.exportedFromNamespace;
    Object.setPrototypeOf(globalThis, originalProto);
  }
});
