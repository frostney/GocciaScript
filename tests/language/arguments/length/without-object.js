/*---
description: arguments.length is the number of arguments the call passed, whether or not the function makes an arguments object
features: [compat-function, compat-arguments-object, compat-non-strict-mode, compat-var, compat-traditional-for-loop]
---*/

// A strict function whose only use of arguments is arguments.length reads the call's argument count and makes no
// arguments object; any other use makes the object, and arguments.length then reads it. A non-strict function always
// makes it, as f.arguments reads it from outside the function. Each case runs often enough for the
// compiled tiers to take the function too.
const ROUNDS = 3000;
const each = (f) => {
  for (let i = 0; i < ROUNDS; i++) f(i);
};

describe("arguments.length", () => {
  test("counts the arguments of a non-strict function", () => {
    function count(a, b) {
      return arguments.length;
    }
    each((i) => {
      expect(count()).toBe(0);
      expect(count(i)).toBe(1);
      expect(count(i, i)).toBe(2);
      expect(count(i, i, i, i, i)).toBe(5);
      expect(count(undefined, undefined)).toBe(2);
    });
  });

  test("counts the arguments of a strict function", () => {
    function count(a) {
      "use strict";
      return arguments.length;
    }
    each((i) => {
      expect(count()).toBe(0);
      expect(count(i, i, i)).toBe(3);
    });
  });

  test("counts the arguments of a function that also reads arguments[0]", () => {
    function both(a) {
      return [arguments.length, arguments[0]];
    }
    function after(a) {
      const n = arguments.length;
      return [n, arguments[0]];
    }
    each((i) => {
      expect(both(i, 2)).toEqual([2, i]);
      expect(both()).toEqual([0, undefined]);
      expect(after(i, 2, 3)).toEqual([3, i]);
    });
  });

  test("counts the arguments of a spread call", () => {
    function count() {
      return arguments.length;
    }
    const none = [], three = [1, 2, 3];
    each((i) => {
      expect(count(...none)).toBe(0);
      expect(count(...three)).toBe(3);
      expect(count(i, ...three, i)).toBe(5);
    });
  });

  test("counts the arguments Function.prototype.call, apply and bind pass", () => {
    function count() {
      return arguments.length;
    }
    const bound = count.bind(null, 1, 2);
    each((i) => {
      expect(count.call(null)).toBe(0);
      expect(count.call(null, i, i)).toBe(2);
      expect(count.apply(null, [i, i, i])).toBe(3);
      expect(count.apply(null)).toBe(0);
      expect(bound()).toBe(2);
      expect(bound(i)).toBe(3);
      expect(Reflect.apply(count, null, [i])).toBe(1);
    });
  });

  test("counts the arguments of a construction", () => {
    function Counted() {
      this.n = arguments.length;
    }
    class Base {
      constructor() {
        this.n = arguments.length;
      }
    }
    class Derived extends Base {
      constructor() {
        super(1, 2, 3, 4);
        this.own = arguments.length;
      }
    }
    each((i) => {
      expect(new Counted(i, i).n).toBe(2);
      expect(new Base().n).toBe(0);
      expect(Reflect.construct(Counted, [i]).n).toBe(1);
      const d = new Derived(i);
      expect([d.n, d.own]).toEqual([4, 1]);
    });
  });

  test("counts the arguments of a method, a getter and a setter", () => {
    let seen;
    const o = {
      m() { return arguments.length; },
      get g() { return arguments.length; },
      set s(v) { seen = arguments.length; },
    };
    each((i) => {
      expect(o.m(i, i)).toBe(2);
      expect(o.g).toBe(0);
      o.s = i;
      expect(seen).toBe(1);
    });
  });

  test("counts a generator's arguments, before and after it yields", () => {
    function* gen(a) {
      const before = arguments.length;
      yield before;
      yield arguments.length;
    }
    each((i) => {
      expect([...gen(i, i, i)]).toEqual([3, 3]);
      expect([...gen()]).toEqual([0, 0]);
    });
  });

  test("counts an async function's arguments, before and after it awaits", async () => {
    async function count(a) {
      const before = arguments.length;
      await null;
      return [before, arguments.length];
    }
    for (let i = 0; i < 200; i++) {
      expect(await count(i, i)).toEqual([2, 2]);
      expect(await count()).toEqual([0, 0]);
    }
  });

  test("counts the arguments in a default parameter's initializer", () => {
    function count(a = arguments.length, b = arguments.length) {
      return [a, b, arguments.length];
    }
    each((i) => {
      expect(count()).toEqual([0, 0, 0]);
      expect(count(i)).toEqual([i, 1, 1]);
      expect(count(undefined, undefined, i)).toEqual([3, 3, 3]);
    });
  });

  test("an arrow's arguments.length is its function's", () => {
    function outer() {
      const inner = () => arguments.length;
      return [arguments.length, inner(9, 9, 9)];
    }
    function arrowOnly() {
      return (() => arguments.length)();
    }
    each((i) => {
      expect(outer(i, i)).toEqual([2, 2]);
      expect(arrowOnly(i)).toBe(1);
    });
  });

  test("a parameter or a variable named arguments is that binding, not the arguments object", () => {
    function param(arguments) {
      return arguments.length;
    }
    function variable() {
      var arguments = "four";
      return arguments.length;
    }
    function lexical() {
      {
        const arguments = [1, 2, 3, 4, 5, 6];
        return arguments.length;
      }
    }
    function declaredOnly() {
      var arguments;
      return arguments.length;
    }
    each((i) => {
      expect(param([1, 2, 3])).toBe(3);
      expect(param("ab", 1, 2, 3)).toBe(2);
      expect(variable(i)).toBe(4);
      expect(lexical()).toBe(6);
      expect(declaredOnly(i, i)).toBe(2);
    });
  });

  test("reads the object once the function writes arguments or its length", () => {
    function reassigned(a) {
      const before = arguments.length;
      arguments = { length: 7 };
      return [before, arguments.length];
    }
    function lengthWritten(a) {
      const before = arguments.length;
      arguments.length = 9;
      return [before, arguments.length];
    }
    function lengthWrittenFirst(a) {
      arguments.length = 4;
      return arguments.length;
    }
    function lengthDeleted(a) {
      const before = arguments.length;
      delete arguments.length;
      return [before, arguments.length];
    }
    function incremented() {
      arguments.length++;
      return arguments.length;
    }
    each((i) => {
      expect(reassigned(i, i)).toEqual([2, 7]);
      expect(lengthWritten(i)).toEqual([1, 9]);
      expect(lengthWrittenFirst()).toBe(4);
      expect(lengthDeleted(i, i, i)).toEqual([3, undefined]);
      expect(incremented(i, i)).toBe(3);
    });
  });

  test("reads the object when it escapes", () => {
    const keep = (args) => args;
    function escapes(a) {
      const n = arguments.length;
      const args = keep(arguments);
      args.length = 0;
      return [n, arguments.length];
    }
    function definedLength() {
      Object.defineProperty(arguments, "length", { value: 11 });
      return arguments.length;
    }
    each((i) => {
      expect(escapes(i, i)).toEqual([2, 0]);
      expect(definedLength(i)).toBe(11);
    });
  });

  test("a non-strict function's arguments, read through f.arguments from its callee, hold every argument", () => {
    function f(a) {
      const n = arguments.length;
      return `${n}:${g()}`;
    }
    function g() {
      return `${f.arguments.length},${f.arguments[2]}`;
    }
    each((i) => {
      expect(f(1, 2, i)).toBe(`3:3,${i}`);
      expect(f()).toBe("0:0,undefined");
    });
  });

  test("a with object's arguments property is that property", () => {
    function viaWith(a) {
      with ({ arguments: { length: 42 } }) {
        return arguments.length;
      }
    }
    function outsideWith(a) {
      with ({}) {
        return arguments.length;
      }
    }
    each((i) => {
      expect(viaWith(i)).toBe(42);
      expect(outsideWith(i, i)).toBe(2);
    });
  });

  test("a function with a direct eval's call site reads the object", () => {
    // The CLI host has no eval, so the call never runs; the compiler still treats the site as a direct eval that may
    // read or replace arguments, and makes the object
    function count(a) {
      if (a === "eval") return eval("arguments.length");
      return arguments.length;
    }
    each((i) => {
      expect(count(i, i)).toBe(2);
      expect(count()).toBe(0);
    });
  });

  test("arguments.length in an optional chain and a computed key", () => {
    function chained() {
      return [arguments?.length, arguments["length"], `${arguments.length}`];
    }
    each((i) => {
      expect(chained(i, i)).toEqual([2, 2, "2"]);
    });
  });

  test("counts the arguments of a deep tail call", () => {
    function down(n) {
      "use strict";
      if (n === 0) return arguments.length;
      return down(n - 1, n, n);
    }
    expect(down(3000)).toBe(3);
    expect(down(0)).toBe(1);
  });
});
