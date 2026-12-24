/*---
description: .resolves and .rejects settle a Promise by its own state, whatever a script put on Promise.prototype.constructor or Promise[Symbol.species]
features: [Goccia]
---*/

const PromiseCtor = Promise;
// what a pending assertion settled with: its message when it rejected, "passed" otherwise
const outcome = async (assertion) => {
  try {
    await assertion;
    return "passed";
  } catch (e) {
    return e.message;
  }
};
// a species whose Promises answer "forged" to every then, and never settle
class Forged {
  constructor(executor) {
    executor(() => {}, () => {});
  }
  then(onFulfilled) {
    onFulfilled("forged");
  }
}
// the assertions make(...) returns, made while Promise.prototype.constructor is { [Symbol.species]: Forged }
const underForgedConstructor = (make) => {
  const saved = Object.getOwnPropertyDescriptor(PromiseCtor.prototype, "constructor");
  Object.defineProperty(PromiseCtor.prototype, "constructor", {
    value: { [Symbol.species]: Forged }, writable: true, configurable: true,
  });
  try {
    return make();
  } finally {
    Object.defineProperty(PromiseCtor.prototype, "constructor", saved);
  }
};
const rejected = (message) => {
  const p = PromiseCtor.reject(new Error(message));
  p.catch(() => {});
  return p;
};

describe("a species on Promise.prototype.constructor", () => {
  test("leaves a failing .resolves failing", async () => {
    const assertion = underForgedConstructor(() => expect(PromiseCtor.resolve(2)).resolves.toBe(1));
    expect(await outcome(assertion)).toBe("Expected 2 to be 1");
  });

  test("leaves a passing .resolves passing", async () => {
    const assertion = underForgedConstructor(() => expect(PromiseCtor.resolve(2)).resolves.toBe(2));
    expect(await outcome(assertion)).toBe("passed");
  });

  test("leaves a failing .rejects failing", async () => {
    const assertion = underForgedConstructor(() => expect(rejected("no")).rejects.toThrow("yes"));
    expect(await outcome(assertion)).toBe("Expected the rejected promise to throw yes but it threw: Error: no");
  });

  test("leaves .rejects on a resolved Promise failing", async () => {
    const assertion = underForgedConstructor(() => expect(PromiseCtor.resolve(2)).rejects.toBe(2));
    expect(await outcome(assertion)).toBe("Expected Promise to reject but it resolved with: 2");
  });

  test("leaves .resolves on a rejected Promise failing", async () => {
    const assertion = underForgedConstructor(() => expect(rejected("no")).resolves.toBe(2));
    expect(await outcome(assertion)).toBe("Expected Promise to resolve but it rejected with: Error: no");
  });
});

test("a Promise[Symbol.species] a script replaced leaves a failing .resolves failing", async () => {
  const saved = Object.getOwnPropertyDescriptor(PromiseCtor, Symbol.species);
  Object.defineProperty(PromiseCtor, Symbol.species, { get: () => Forged, configurable: true });
  let assertion;
  try {
    assertion = expect(PromiseCtor.resolve(2)).resolves.toBe(1);
  } finally {
    Object.defineProperty(PromiseCtor, Symbol.species, saved);
  }
  expect(await outcome(assertion)).toBe("Expected 2 to be 1");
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

test("a thenable is no Promise", async () => {
  expect(await outcome(expect({ then: (resolve) => resolve(1) }).resolves.toBe(1))).toEqual(
    expect.stringMatching(/^Expected a Promise but received /),
  );
});

test("a value that is no Promise fails .rejects", async () => {
  expect(await outcome(expect(1).rejects.toBe(1))).toBe("Expected a Promise but received 1");
});

test("an object that only inherits Promise.prototype throws at once", () => {
  expect(() => expect(Object.create(PromiseCtor.prototype)).resolves.toBe(1)).toThrow(TypeError);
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
