/*---
description: >
  An async generator's yield* that receives a return completion ends with the
  delegate's done return() result's value without awaiting it (ES2026 15.5.5
  step 7.c); without a return method, the received value is awaited first.
features: [async-generators]
---*/

const tick = (log, count) => {
  let p = Promise.resolve();
  for (const n of Array.from({ length: count }, (_, i) => i + 1)) {
    p = p.then(() => { log.push("t" + n); });
  }
  return p;
};

describe("yield* receiving a return completion", () => {
  test("a done return() result ends yield* without awaiting its value", async () => {
    const log = [];
    const gens = {
      async *inner() {
        try {
          yield 1;
          yield 2;
        } finally {
          log.push("fin");
        }
      },
      async *outer(d) {
        const r = yield* d;
        log.push("after:" + r);
      },
    };
    const g = gens.outer(gens.inner());
    await g.next();
    log.push("ret");
    const ticks = tick(log, 8);
    const steps = g.return(2).then((r) => { log.push("done:" + r.value + ":" + r.done); });
    await Promise.all([ticks, steps]);
    expect(log).toEqual(["ret", "t1", "t2", "fin", "t3", "t4", "done:2:true", "t5", "t6", "t7", "t8"]);
  });

  test("a done return() result's thenable value is returned as it is", async () => {
    const thenable = { then(resolve) { resolve("unwrapped"); } };
    const delegate = {
      [Symbol.asyncIterator]() { return this; },
      next() { return { value: 1, done: false }; },
      return() { return { value: thenable, done: true }; },
    };
    const g = ({ async *g() { yield* delegate; } }).g();
    await g.next();
    const result = await g.return(0);
    expect(result.value).toBe(thenable);
    expect(result.done).toBe(true);
  });

  test("without a return method, the received value is awaited before the return", async () => {
    const log = [];
    const delegate = {
      [Symbol.asyncIterator]() { return this; },
      next() { return { value: 1, done: false }; },
    };
    const g = ({ async *g() { yield* delegate; } }).g();
    await g.next();
    log.push("ret");
    const ticks = tick(log, 6);
    const steps = g.return(2).then((r) => { log.push("done:" + r.value + ":" + r.done); });
    await Promise.all([ticks, steps]);
    expect(log).toEqual(["ret", "t1", "t2", "t3", "done:2:true", "t4", "t5", "t6"]);
  });
});
