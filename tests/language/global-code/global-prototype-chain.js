/*---
description: Global identifier lookups see own properties of objects on globalThis's prototype chain per ES2026 §9.1.1.2.1 HasBinding
---*/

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

test("global scope lookup sees an unread null-prototype generator method's prototype on globalThis prototype chain", () => {
  const originalProto = Object.getPrototypeOf(globalThis);
  try {
    const g = ({ *m() {} }).m;
    Object.setPrototypeOf(g, null);
    Object.setPrototypeOf(globalThis, g);
    expect(typeof prototype).toBe("object");
    expect(prototype).toBe(g.prototype);
  } finally {
    Object.setPrototypeOf(globalThis, originalProto);
  }
});
