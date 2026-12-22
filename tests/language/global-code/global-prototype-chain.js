/*---
description: Global identifier lookups see own properties of objects on globalThis's prototype chain per ES2026 §9.1.1.4.1 HasBinding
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
