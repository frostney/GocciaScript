/*---
description: In strict code, arguments.length reads the call's argument count, and any other use of arguments turns the read back to the object
features: [compat-function, compat-arguments-object, compat-traditional-for-loop]
---*/

// Every function here is strict, so each one whose only use of arguments is arguments.length takes the compiler's
// fast path and makes no object, except a generator or an async function, which keeps it; the others make it and
// read its length. Each case runs often enough for the
// compiled tiers to take the function too.
const ROUNDS = 3000;
const each = (f) => {
  for (let i = 0; i < ROUNDS; i++) f(i);
};

describe("arguments.length in strict code", () => {
  test("counts the arguments of a plain call", () => {
    function count(a, b) {
      return arguments.length;
    }
    each((i) => {
      expect(count()).toBe(0);
      expect(count(i)).toBe(1);
      expect(count(i, i, i, i, i)).toBe(5);
      expect(count(undefined, undefined)).toBe(2);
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
    each((i) => {
      expect(new Counted(i, i).n).toBe(2);
      expect(Reflect.construct(Counted, [i]).n).toBe(1);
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

  test("counts a generator's and an async function's arguments across a resume", async () => {
    function* gen(a) {
      const before = arguments.length;
      yield before;
      yield arguments.length;
    }
    async function count(a) {
      const before = arguments.length;
      await null;
      return [before, arguments.length];
    }
    each((i) => {
      expect([...gen(i, i, i)]).toEqual([3, 3]);
    });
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

  test("counts the arguments with an indexed read or an arrow that reads them", () => {
    function both(a) {
      return [arguments.length, arguments[0]];
    }
    function outer() {
      const inner = () => arguments.length;
      return [arguments.length, inner(9, 9, 9)];
    }
    each((i) => {
      expect(both(i, 2)).toEqual([2, i]);
      expect(both()).toEqual([0, undefined]);
      expect(outer(i, i)).toEqual([2, 2]);
    });
  });

  test("reads the object once the function writes, deletes or increments its length", () => {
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
    function passedOn() {
      return [arguments.length, Array.prototype.slice.call(arguments).length];
    }
    each((i) => {
      expect(escapes(i, i)).toEqual([2, 0]);
      expect(definedLength(i)).toBe(11);
      expect(passedOn(i, i, i)).toEqual([3, 3]);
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
});
