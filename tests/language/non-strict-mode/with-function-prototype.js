/*---
description: with statements resolve an unread function's own prototype property per ES2026 §9.1.1.2.1 HasBinding
features: [compat-function, compat-non-strict-mode]
---*/

test("with resolves prototype on an unread function expression and declaration", () => {
  const expr = function () {};
  let exprType;
  let exprValue;
  with (expr) {
    exprType = typeof prototype;
    exprValue = prototype;
  }
  expect(exprType).toBe("object");
  expect(exprValue).toBe(expr.prototype);

  function decl() {}
  let declValue;
  with (decl) {
    declValue = prototype;
  }
  expect(declValue).toBe(decl.prototype);
});

test("with resolves inherited unread function prototype through Object.create", () => {
  const fn = function () {};
  const child = Object.create(fn);
  let value;
  with (child) {
    value = prototype;
  }
  expect(value).toBe(fn.prototype);
});

test("with resolves prototype on a null-prototype generator function before any read", () => {
  const gen = function* () {};
  Object.setPrototypeOf(gen, null);
  let value;
  with (gen) {
    value = prototype;
  }
  expect(value).toBe(gen.prototype);
});

test("with respects Symbol.unscopables for prototype and leaves arrow functions unbound", () => {
  const hidden = function () {};
  hidden[Symbol.unscopables] = { prototype: true };
  let hiddenType;
  with (hidden) {
    hiddenType = typeof prototype;
  }
  expect(hiddenType).toBe("undefined");

  const arrow = () => {};
  let arrowType;
  with (arrow) {
    arrowType = typeof prototype;
  }
  expect(arrowType).toBe("undefined");
});

test("with deletes and assigns prototype on an unread function", () => {
  const f = function () {};
  let deleted;
  with (f) {
    deleted = delete prototype;
  }
  expect(deleted).toBe(false);
  expect("prototype" in f).toBe(true);

  const g = function () {};
  with (g) {
    prototype = 7;
  }
  expect(g.prototype).toBe(7);
  expect(Object.hasOwn(globalThis, "prototype")).toBe(false);
});

describe.each([
  ["an arrow function", () => () => {}],
  ["an async arrow function", () => async () => {}],
  ["a method", () => ({ m() {} }).m],
  ["an async function", () => async function () {}],
  ["an async method", () => ({ async m() {} }).m],
  ["a getter", () => Object.getOwnPropertyDescriptor({ get x() {} }, "x").get],
  ["a setter", () => Object.getOwnPropertyDescriptor({ set x(_v) {} }, "x").set],
])("with on %s", (_name, makeFn) => {
  test("resolves an inherited prototype value", () => {
    const fn = makeFn();
    Object.setPrototypeOf(fn, { prototype: 42 });
    let value;
    with (fn) {
      value = prototype;
    }
    expect(value).toBe(42);
  });

  test("resolves it through an object that inherits from the function", () => {
    const fn = makeFn();
    Object.setPrototypeOf(fn, { prototype: 42 });
    let value;
    with (Object.create(fn)) {
      value = prototype;
    }
    expect(value).toBe(42);
  });

  test("calls an inherited prototype getter with the function as this", () => {
    const fn = makeFn();
    Object.setPrototypeOf(fn, {
      get prototype() {
        return this;
      },
    });
    let value;
    with (fn) {
      value = prototype;
    }
    expect(value).toBe(fn);
  });

  test("resolves the prototype an ordinary function has not created yet", () => {
    const fn = makeFn();
    const base = function () {};
    Object.setPrototypeOf(fn, base);
    let value;
    with (fn) {
      value = prototype;
    }
    expect(typeof value).toBe("object");
    expect(value).toBe(base.prototype);
  });
});

test("with assigns prototype on a function with earlier properties without changing key order", () => {
  const f = function () {};
  f.foo = 1;
  with (f) {
    prototype = 7;
  }
  expect(f.prototype).toBe(7);
  expect(Reflect.ownKeys(f)).toEqual(["length", "name", "prototype", "foo"]);
});
