/*---
description: In strict code, arguments.length reads the call's argument count, and any other use of arguments turns the read back to the object
features: [compat-function, compat-arguments-object, compat-traditional-for-loop]
---*/

// Every function here is strict, so each one whose only use of arguments is arguments.length takes the compiler's
// fast path and makes no object, except a generator or an async function, which keeps it; the others make it and
// read its length. Each case runs often enough for the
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

describe("arguments.length in strict code", () => {
  test("counts the arguments of a plain call", () => {
    function count(a, b) {
      return arguments.length;
    }
    each((i) => [
      [count(), 0],
      [count(i), 1],
      [count(i, i, i, i, i), 5],
      [count(undefined, undefined), 2],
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
    each((i) => [
      [new Counted(i, i).n, 2],
      [Reflect.construct(Counted, [i]).n, 1],
    ]);
  });

  test("counts the arguments of a method, a getter and a setter", () => {
    let seen;
    const o = {
      m() { return arguments.length; },
      get g() { return arguments.length; },
      set s(v) { seen = arguments.length; },
    };
    each((i) => {
      const method = o.m(i, i), getter = o.g;
      o.s = i;
      return [[method, 2], [getter, 0], [seen, 1]];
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
    each((i) => [
      [[...gen(i, i, i)], [3, 3]],
    ]);
    const resumed = [];
    for (let i = 0; i < 200; i++) resumed.push([await count(i, i), await count()]);
    expect(firstWrong(200, (i) => [[resumed[i][0], [2, 2]], [resumed[i][1], [0, 0]]])).toBe(null);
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

  test("counts the arguments with an indexed read or an arrow that reads them", () => {
    function both(a) {
      return [arguments.length, arguments[0]];
    }
    function outer() {
      const inner = () => arguments.length;
      return [arguments.length, inner(9, 9, 9)];
    }
    each((i) => [
      [both(i, 2), [2, i]],
      [both(), [0, undefined]],
      [outer(i, i), [2, 2]],
    ]);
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
    each((i) => [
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
    function passedOn() {
      return [arguments.length, Array.prototype.slice.call(arguments).length];
    }
    each((i) => [
      [escapes(i, i), [2, 0]],
      [definedLength(i), 11],
      [passedOn(i, i, i), [3, 3]],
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
});
