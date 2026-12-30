/*---
description: arguments.length is the number of arguments the call passed, whether or not the function makes an arguments object
features: [compat-function, compat-arguments-object, compat-non-strict-mode, compat-var, compat-traditional-for-loop]
---*/

// A strict function whose only use of arguments is arguments.length reads the call's argument count and makes no
// arguments object; any other use makes the object, and arguments.length then reads it. A non-strict function always
// makes it, as f.arguments reads it from outside the function. Each case runs often enough for the
// compiled tiers to take the function too.
const ROUNDS = 3000;
// a result against the expected one, whose arrays have no holes: every() would pass over a hole in the result
const same = (a, b) =>
  Array.isArray(a) && Array.isArray(b)
    ? a.length === b.length && b.every((v, k) => same(a[k], v))
    : Object.is(a, b);
// f(i) gives [actual, expected] pairs; the first pair of any round that differs is the one expectation, so a run
// that checks every value it observes makes one check per case, not one per round
const firstWrong = (rounds, f) => {
  for (let i = 0; i < rounds; i++) {
    const pairs = f(i);
    for (let k = 0; k < pairs.length; k++)
      if (!same(pairs[k][0], pairs[k][1])) return { round: i, pair: k, got: pairs[k][0], want: pairs[k][1] };
  }
  return null;
};
const each = (f) => {
  expect(firstWrong(ROUNDS, f)).toBe(null);
};

describe("arguments.length", () => {
  test("counts the arguments of a non-strict function", () => {
    function count(a, b) {
      return arguments.length;
    }
    each((i) => [
      [count(), 0],
      [count(i), 1],
      [count(i, i), 2],
      [count(i, i, i, i, i), 5],
      [count(undefined, undefined), 2],
    ]);
  });

  test("counts the arguments of a strict function", () => {
    function count(a) {
      "use strict";
      return arguments.length;
    }
    each((i) => [
      [count(), 0],
      [count(i, i, i), 3],
    ]);
  });

  test("counts the arguments of a function that also reads arguments[0]", () => {
    function both(a) {
      return [arguments.length, arguments[0]];
    }
    function after(a) {
      const n = arguments.length;
      return [n, arguments[0]];
    }
    each((i) => [
      [both(i, 2), [2, i]],
      [both(), [0, undefined]],
      [after(i, 2, 3), [3, i]],
    ]);
  });

  test("counts the arguments of a spread call", () => {
    function count() {
      return arguments.length;
    }
    const none = [], three = [1, 2, 3];
    each((i) => [
      [count(...none), 0],
      [count(...three), 3],
      [count(i, ...three, i), 5],
    ]);
  });

  test("counts the arguments Function.prototype.call, apply and bind pass", () => {
    function count() {
      return arguments.length;
    }
    const bound = count.bind(null, 1, 2);
    each((i) => [
      [count.call(null), 0],
      [count.call(null, i, i), 2],
      [count.apply(null, [i, i, i]), 3],
      [count.apply(null), 0],
      [bound(), 2],
      [bound(i), 3],
      [Reflect.apply(count, null, [i]), 1],
    ]);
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
    const derived = (i) => {
      const d = new Derived(i);
      return [d.n, d.own];
    };
    each((i) => [
      [new Counted(i, i).n, 2],
      [new Base().n, 0],
      [Reflect.construct(Counted, [i]).n, 1],
      [derived(i), [4, 1]],
    ]);
  });

  test("counts the arguments of a method, a getter and a setter", () => {
    let seen;
    const o = {
      m() { return arguments.length; },
      get g() { return arguments.length; },
      set s(v) { seen = arguments.length; },
    };
    each((i) => [
      [o.m(i, i), 2],
      [o.g, 0],
      [(o.s = i, seen), 1],
    ]);
  });

  test("counts a generator's arguments, before and after it yields", () => {
    function* gen(a) {
      const before = arguments.length;
      yield before;
      yield arguments.length;
    }
    each((i) => [
      [[...gen(i, i, i)], [3, 3]],
      [[...gen()], [0, 0]],
    ]);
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
    each((i) => [
      [count(), [0, 0, 0]],
      [count(i), [i, 1, 1]],
      [count(undefined, undefined, i), [3, 3, 3]],
    ]);
  });

  test("an arrow's arguments.length is its function's", () => {
    function outer() {
      const inner = () => arguments.length;
      return [arguments.length, inner(9, 9, 9)];
    }
    function arrowOnly() {
      return (() => arguments.length)();
    }
    each((i) => [
      [outer(i, i), [2, 2]],
      [arrowOnly(i), 1],
    ]);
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
    each((i) => [
      [param([1, 2, 3]), 3],
      [param("ab", 1, 2, 3), 2],
      [variable(i), 4],
      [lexical(), 6],
      [declaredOnly(i, i), 2],
    ]);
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
    each((i) => [
      [reassigned(i, i), [2, 7]],
      [lengthWritten(i), [1, 9]],
      [lengthWrittenFirst(), 4],
      [lengthDeleted(i, i, i), [3, undefined]],
      [incremented(i, i), 3],
    ]);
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
    each((i) => [
      [escapes(i, i), [2, 0]],
      [definedLength(i), 11],
    ]);
  });

  test("a non-strict function's arguments, read through f.arguments from its callee, hold every argument", () => {
    function f(a) {
      const n = arguments.length;
      return `${n}:${g()}`;
    }
    function g() {
      return `${f.arguments.length},${f.arguments[2]}`;
    }
    each((i) => [
      [f(1, 2, i), `3:3,${i}`],
      [f(), "0:0,undefined"],
    ]);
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
    each((i) => [
      [viaWith(i), 42],
      [outsideWith(i, i), 2],
    ]);
  });

  test("a function with a direct eval's call site reads the object", () => {
    // The CLI host has no eval, so the call never runs; the compiler still treats the site as a direct eval that may
    // read or replace arguments, and makes the object
    function count(a) {
      if (a === "eval") return eval("arguments.length");
      return arguments.length;
    }
    each((i) => [
      [count(i, i), 2],
      [count(), 0],
    ]);
  });

  test("arguments.length in an optional chain and a computed key", () => {
    function chained() {
      return [arguments?.length, arguments["length"], `${arguments.length}`];
    }
    each((i) => [
      [chained(i, i), [2, 2, "2"]],
    ]);
  });

  test("counts the arguments after a collection during the call", () => {
    function strict(collect) {
      "use strict";
      if (collect) Goccia.gc();
      return arguments.length;
    }
    // f.arguments makes the arguments object from outside: of the running function, and of one further down
    const lengthOf = (f) => f.arguments.length;
    function legacy(collect) {
      if (collect) Goccia.gc();
      return [legacy.arguments.length, lengthOf(legacy)];
    }
    each((i) => {
      const collect = i % 100 === 99;
      return [
        [strict(collect), 1],
        [strict(collect, i, i), 3],
        [legacy(collect), [1, 1]],
        [legacy(collect, i, i, i), [4, 4]],
      ];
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
