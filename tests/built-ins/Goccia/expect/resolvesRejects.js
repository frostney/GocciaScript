/*---
description: .resolves and .rejects settle a Promise by its own state, whatever a script put on Promise.prototype.constructor or Promise[Symbol.species], adopt a thenable, and fail with Vitest 4.1.10's messages
features: [Goccia]
---*/

import { outcome, Forged } from "./helpers/promise-species.js";

const PromiseCtor = Promise;
// what the assertion make() returns settled with, made and settled while the named property of target is value
const settledWith = async (target, key, descriptor, make) => {
  const saved = Object.getOwnPropertyDescriptor(target, key);
  Object.defineProperty(target, key, descriptor);
  try {
    return await outcome(make());
  } finally {
    Object.defineProperty(target, key, saved);
  }
};
// ... while Promise.prototype.constructor is { [Symbol.species]: Forged }
const underForgedConstructor = (make) =>
  settledWith(PromiseCtor.prototype, "constructor", { value: { [Symbol.species]: Forged }, writable: true, configurable: true }, make);
const rejected = (message) => {
  const p = PromiseCtor.reject(new Error(message));
  p.catch(() => {});
  return p;
};

// the forged constructor stays until the assertion has settled, so a species read at any turn would decide it
describe("a species on Promise.prototype.constructor", () => {
  test("leaves a failing .resolves failing", async () => {
    expect(await underForgedConstructor(() => expect(PromiseCtor.resolve(2)).resolves.toBe(1))).toBe("Expected 2 to be 1");
  });

  test("leaves a passing .resolves passing", async () => {
    expect(await underForgedConstructor(() => expect(PromiseCtor.resolve(2)).resolves.toBe(2))).toBe("passed");
  });

  test("leaves a failing .rejects failing", async () => {
    expect(await underForgedConstructor(() => expect(rejected("no")).rejects.toThrow("yes"))).toBe("Expected the rejected promise to throw yes but it threw: Error: no");
  });

  test("leaves .rejects on a resolved Promise failing", async () => {
    expect(await underForgedConstructor(() => expect(PromiseCtor.resolve(2)).rejects.toBe(2))).toBe('promise resolved "2" instead of rejecting');
  });

  test("leaves .resolves on a rejected Promise failing", async () => {
    expect(await underForgedConstructor(() => expect(rejected("no")).resolves.toBe(2))).toBe('promise rejected "Error: no" instead of resolving');
  });
});

test("a Promise[Symbol.species] a script replaced leaves a failing .resolves failing", async () => {
  const assertion = () => expect(PromiseCtor.resolve(2)).resolves.toBe(1);
  expect(await settledWith(PromiseCtor, Symbol.species, { get: () => Forged, configurable: true }, assertion)).toBe(
    "Expected 2 to be 1",
  );
});

// the assertion is a Promise of the realm's, not of the subclass, so awaiting it builds no second one
test("a subclass of Promise settles by its state, its species constructed once, for the then", async () => {
  let made = 0;
  class Counted extends PromiseCtor {
    constructor(executor) {
      super(executor);
      made++;
    }
  }
  const p = Counted.resolve(2);
  const before = made;
  expect(await outcome(expect(p).resolves.toBe(1))).toBe("Expected 2 to be 1");
  expect(made - before).toBe(1);
  expect(await outcome(expect(p).resolves.toBe(2))).toBe("passed");
});

test("a thenable is settled through its then, as Promise.resolve adopts it", async () => {
  expect(await outcome(expect({ then: (resolve) => resolve(1) }).resolves.toBe(1))).toBe("passed");
  expect(await outcome(expect({ then: (resolve, reject) => reject(2) }).rejects.toBe(2))).toBe("passed");
  expect(await outcome(expect({ then: (resolve) => resolve(1) }).rejects.toBe(1))).toBe(
    'promise resolved "1" instead of rejecting',
  );
});

test("reading .resolves or .rejects of a value whose then is not a function throws a TypeError", () => {
  expect(() => expect(1).resolves).toThrow(
    new TypeError("You must provide a Promise to expect() when using .resolves, not 'number'."),
  );
  expect(() => expect(null).rejects).toThrow(
    new TypeError("You must provide a Promise to expect() when using .rejects, not 'object'."),
  );
  expect(() => expect({ then: 1 }).not.resolves).toThrow(
    new TypeError("You must provide a Promise to expect() when using .resolves, not 'object'."),
  );
  expect(() => expect.soft("text").resolves).toThrow(
    new TypeError("You must provide a Promise to expect() when using .resolves, not 'string'."),
  );
});

test(".rejects calls no function it is given", () => {
  let called = false;
  expect(() => expect(() => { called = true; }).rejects).toThrow(
    new TypeError("You must provide a Promise to expect() when using .rejects, not 'function'."),
  );
  expect(called).toBe(false);
});

test("an object that only inherits Promise.prototype is adopted through its then, which rejects", async () => {
  const assertion = expect(Object.create(PromiseCtor.prototype)).resolves.toBe(1);
  expect(await outcome(assertion)).toEqual(expect.stringMatching(/^promise rejected "TypeError: .*" instead of resolving$/));
});

test(".resolves on a rejected Promise fails with an AssertionError whose cause is the reason", async () => {
  const reason = new Error("rejected");
  let error;
  try {
    const p = PromiseCtor.reject(reason);
    p.catch(() => {});
    await expect(p).resolves.toBe(1);
  } catch (e) {
    error = e;
  }
  expect(error.name).toBe("AssertionError");
  expect(error.message).toBe('promise rejected "Error: rejected" instead of resolving');
  expect(error.cause).toBe(reason);
});

test("a reason or value is printed as chai's inspect prints it, cut at 40 characters", async () => {
  const long = { alpha: 1, beta: "two", gamma: [3, 4, 5], delta: { epsilon: 6 } };
  expect(await outcome(expect(PromiseCtor.resolve(long)).rejects.toBe(1))).toBe(
    "promise resolved \"{ alpha: 1, beta: 'two', …(2) }\" instead of rejecting",
  );
  expect(await outcome(expect(PromiseCtor.resolve("text")).rejects.toBe(1))).toBe(
    "promise resolved \"'text'\" instead of rejecting",
  );
});

test(".not and an expect.extend matcher fail the same way when the Promise settles the other way", async () => {
  expect.extend({
    toBeOne(received) {
      return { pass: received === 1, message: () => "expected one" };
    },
  });
  expect(await outcome(expect(rejected("no")).not.resolves.toBe(2))).toBe('promise rejected "Error: no" instead of resolving');
  expect(await outcome(expect(rejected("no")).resolves.toBeOne())).toBe('promise rejected "Error: no" instead of resolving');
  expect(await outcome(expect(PromiseCtor.resolve(1)).rejects.toBeOne())).toBe('promise resolved "1" instead of rejecting');
  expect(await outcome(expect(PromiseCtor.resolve(1)).resolves.toBeOne())).toBe("passed");
});

test("a Promise that never settles leaves the assertion pending", async () => {
  let settled = false;
  expect(new PromiseCtor(() => {})).resolves.toBe(1).then(() => (settled = true), () => (settled = true));
  for (const turn of [1, 2, 3, 4, 5]) await turn;
  expect(settled).toBe(false);
});

test("the matcher runs in the turn the Promise's own reactions run in, before a then registered after it", async () => {
  const order = [];
  const p = PromiseCtor.resolve(1);
  const assertion = expect(p).resolves.toSatisfy(() => {
    order.push("matcher");
    return true;
  });
  p.then(() => order.push("then"));
  await assertion;
  expect(order).toEqual(["matcher", "then"]);
});

test("each .resolves and .rejects counts as one assertion", async () => {
  expect.assertions(3);
  await expect(PromiseCtor.resolve(1)).resolves.toBe(1);
  await expect(rejected("no")).rejects.toThrow("no");
  await expect(PromiseCtor.resolve(1)).resolves.not.toBe(2);
});

test("a getter of a fulfilled Promise's that throws fails .rejects with its own error", async () => {
  const p = PromiseCtor.resolve(1);
  Object.defineProperty(p, "constructor", { get() { throw new Error("ctor"); } });
  let thrown;
  try { await expect(p).rejects.toThrow("ctor"); } catch (e) { thrown = e; }
  expect(thrown && thrown.message).toBe("ctor");

  const q = PromiseCtor.resolve(1);
  const own = Object.getOwnPropertyDescriptor(PromiseCtor.prototype, "constructor");
  Object.defineProperty(PromiseCtor.prototype, "constructor", {
    configurable: true,
    get() { if (this === q) throw new Error("odd"); return PromiseCtor; },
  });
  let thrownToo;
  try { await expect(q).rejects.toThrow(); } catch (e) { thrownToo = e; } finally {
    Object.defineProperty(PromiseCtor.prototype, "constructor", own);
  }
  expect(thrownToo && thrownToo.message).toBe("odd");
});

test("a constructor getter that throws only when first read still fails the assertion with its error", async () => {
  const p = PromiseCtor.resolve(1);
  let reads = 0;
  Object.defineProperty(p, "constructor", {
    get() {
      if (reads++ === 0) throw new Error("boom");
      return Object;
    },
  });
  let thrown;
  try { await expect(p).resolves.toBe(1); } catch (e) { thrown = e; }
  expect(thrown && thrown.message).toBe("boom");
});

test("the message reads the value's getters, and one that throws fails the assertion with its error (ADR 0386)", async () => {
  let reads = 0;
  const lazy = {
    get a() {
      reads++;
      return 5;
    },
  };
  expect(await outcome(expect(PromiseCtor.resolve(lazy)).rejects.toBe(1))).toBe(
    'promise resolved "{ a: 5 }" instead of rejecting',
  );
  expect(reads).toBe(1);
  const throwing = {
    get a() {
      throw new Error("GET");
    },
  };
  expect(await outcome(expect(PromiseCtor.resolve(throwing)).rejects.toBe(1))).toBe("GET");
});
