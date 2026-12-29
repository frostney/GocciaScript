/*---
description: >
  A loop, array pattern or spread over a generator that is inside yield*
  steps the inner iterator's own result object: it reads done, then value. A
  read that throws leaves the generator suspended, without a call of
  return().
features: [generators, for-of, destructuring-binding]
---*/

// the log of consume(generator), whose yield* steps an iterator with results result(0), result(1), ...
// limit ends a step that goes on where it should have stopped
const logOf = (result, consume, limit = 5) => {
  const log = [];
  let steps = 0;
  const inner = {
    [Symbol.iterator]() { return this; },
    next() { if (steps > limit) throw new Error("still running"); log.push("next"); return result(steps++, log); },
    return() { log.push("return"); return {}; },
  };
  const source = { *values() { yield* inner; } };
  try { log.push(consume(source.values())); } catch (error) { log.push(error.message); }
  return log;
};

const consumers = [
  ["for...of", (generator) => { const seen = []; for (const value of generator) seen.push(value); return seen; }],
  ["an array pattern with a rest element", (generator) => { const [...seen] = generator; return seen; }],
  ["spread", (generator) => [...generator]],
];

describe("the inner result of yield*", () => {
  test.each(consumers)("%s reads done twice, then value, at each step", (_, consume) => {
    const result = (step, log) => ({
      get done() { log.push("done"); return step === 1; },
      get value() { log.push("value"); return step; },
    });
    // yield* reads done once and the consumer once more; the last value is that of yield* itself
    expect(logOf(result, consume)).toEqual(["next", "done", "done", "value", "next", "done", "value", [0]]);
  });

  test.each(consumers)("%s stops when its own read of done gives true", (_, consume) => {
    const result = () => { let reads = 0; return { get done() { return reads++ > 0; }, value: 1 }; };
    expect(logOf(result, consume)).toEqual(["next", []]);
  });

  test.each(consumers)("%s does not close the generator when the read of value throws", (_, consume) => {
    const result = () => ({ done: false, get value() { throw new Error("no value"); } });
    expect(logOf(result, consume)).toEqual(["next", "no value"]);
  });

  test.each(consumers)("%s does not close the generator when its own read of done throws", (_, consume) => {
    const result = () => {
      let reads = 0;
      return { get done() { if (reads++ > 0) throw new Error("no done"); return false; }, value: 1 };
    };
    expect(logOf(result, consume)).toEqual(["next", "no done"]);
  });

  test("a break closes the inner iterator", () => {
    const result = (step) => ({ done: false, value: step });
    expect(logOf(result, (generator) => { for (const value of generator) if (value === 1) break; return "left"; }))
      .toEqual(["next", "next", "return", "left"]);
  });

  test("a generator whose step threw goes on with the next result", () => {
    const result = (step) => ({ done: step === 2, get value() { if (step === 0) throw new Error("no value"); return step; } });
    const consume = (generator) => {
      try { for (const value of generator) return value; } catch {}
      return [...generator];
    };
    expect(logOf(result, consume)).toEqual(["next", "next", "next", [1]]);
  });

  test("a loop that runs often stops at the true done", () => {
    const result = (step) => { let reads = 0; return { get done() { return reads++ > 0 && step === 3000; }, value: 1 }; };
    let sum = 0;
    logOf(result, (generator) => { for (const value of generator) sum += value; }, 3000);
    expect(sum).toBe(3000);
  });
});
