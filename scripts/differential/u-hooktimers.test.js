// Differential suite U — the timers of hooks, suites and the file. Vitest is
// the oracle for what a teardown or a later test can still wait for: an
// interval goes on ticking until its owner's teardown has run, and a timeout
// that a hook sets as a watchdog, for the teardown to clear, does not fire
// because the test ended early.
//
// Vitest's clock is the real one and GocciaScript's jumps, so a case records
// only what holds on both: that a tick came, not how many did.
//
// EXCLUDED — what happens once the owner is over. Vitest lets every timer go on
// to the end of the file, GocciaScript ends it with its owner (ADR 0433), which
// tests/built-ins/Goccia/hookTimers.js covers.

const wait = (ms) => new Promise((resolve) => setTimeout(resolve, ms));

// something that ticks: tick() is settled by the next one
const ticking = (start) => {
  let waiting = [];
  const state = { ticks: 0, tick: () => new Promise((resolve) => waiting.push(resolve)) };
  state.stop = start(() => {
    state.ticks++;
    for (const resolve of waiting.splice(0)) resolve();
  });
  return state;
};
const heartbeat = (ms) => ticking((beat) => {
  const id = setInterval(beat, ms);
  return () => clearInterval(id);
});
const poller = (ms) => ticking((beat) => {
  let id;
  const step = () => { beat(); id = setTimeout(step, ms); };
  id = setTimeout(step, ms);
  return () => clearTimeout(id);
});

const barks = [];
const watchdog = (name) => {
  const id = setTimeout(() => { barks.push(name); throw new Error(`${name} took too long`); }, 4000);
  return () => clearTimeout(id);
};

const fileBeat = heartbeat(3);
const eachOrder = [];
const allOrder = [];
const ownOrder = [];
const failedOrder = [];
const closed = [];

describe("a beforeEach hook's timers", () => {
  let beat, poll, unwatch;
  beforeEach(() => {
    beat = heartbeat(5);
    poll = poller(4);
    unwatch = watchdog("beforeEach");
    const returned = watchdog("its cleanup");
    return async () => {
      await beat.tick();
      eachOrder.push("cleanup");
      returned();
      beat.stop();
    };
  });
  afterEach(async () => {
    await beat.tick();
    await poll.tick();
    eachOrder.push("afterEach");
    poll.stop();
    unwatch();
  });

  test("does nothing", () => {});
  test("waits for something else", async () => { await wait(8); });
  test("waits for a tick", async () => { await beat.tick(); });
  test("has a callback that waits for a tick of beforeAll's or the file's", () => {
    onTestFinished(async () => { await fileBeat.tick(); eachOrder.push("finished"); });
  });
  test("fails", () => { throw new Error("test boom"); });
});

describe("a beforeAll hook's timers", () => {
  let beat, poll, unwatch;
  beforeAll(() => {
    beat = heartbeat(5);
    poll = poller(4);
    unwatch = watchdog("beforeAll");
  });
  afterAll(async () => {
    await beat.tick();
    await poll.tick();
    allOrder.push("afterAll");
    beat.stop();
    poll.stop();
    unwatch();
  });

  test("the first test does nothing", () => {});
  test("the second waits for a tick", async () => { await beat.tick(); allOrder.push("second"); });
  test("the third waits for a poll", async () => { await poll.tick(); allOrder.push("third"); });

  describe("in a nested suite", () => {
    let inner;
    beforeAll(async () => { inner = heartbeat(2); await beat.tick(); });
    afterAll(async () => { await inner.tick(); await beat.tick(); allOrder.push("inner afterAll"); inner.stop(); });
    test("waits for both", async () => { await inner.tick(); await beat.tick(); allOrder.push("nested"); });
  });
  test("one after the nested suite waits for a tick", async () => { await beat.tick(); allOrder.push("last"); });
});

describe("a describe function's timers", () => {
  const beat = heartbeat(5);
  afterAll(() => beat.stop());
  test("the first test waits for a tick", async () => { await beat.tick(); });
  test("the second waits for a tick", async () => { await beat.tick(); });
});

describe("a test's own interval", () => {
  let beat;
  afterEach(async () => { await beat.tick(); ownOrder.push("afterEach"); });
  test("ticks for its teardown", async () => {
    beat = heartbeat(5);
    onTestFinished(async () => { await beat.tick(); ownOrder.push("finished"); beat.stop(); });
    await beat.tick();
  });
  test("ticks for it when the test fails", () => {
    beat = heartbeat(5);
    onTestFinished(() => { beat.stop(); });
    throw new Error("own boom");
  });
});

describe("timers of the hooks around one that fails", () => {
  let beat, unwatch;
  beforeAll(() => { beat = heartbeat(5); unwatch = watchdog("around"); });
  afterAll(async () => { await beat.tick(); failedOrder.push("outer afterAll"); beat.stop(); unwatch(); });
  describe("a beforeAll that fails", () => {
    let own;
    beforeAll(() => { own = heartbeat(5); throw new Error("inner boom"); });
    afterAll(async () => { await own.tick(); await beat.tick(); failedOrder.push("inner afterAll"); own.stop(); });
    test("is skipped", () => { failedOrder.push("body"); });
  });
  describe("a beforeEach that fails", () => {
    let own;
    beforeEach(() => { own = heartbeat(5); });
    beforeEach(() => { throw new Error("each boom"); });
    afterEach(async () => { await own.tick(); await beat.tick(); failedOrder.push("afterEach"); own.stop(); });
    test("fails", () => { failedOrder.push("body"); });
  });
  test("a sibling waits for a tick", async () => { await beat.tick(); failedOrder.push("sibling"); });
});

describe("a timeout that a hook starts for its teardown", () => {
  let whole, each;
  beforeAll(() => { whole = wait(60).then(() => { closed.push("all"); }); });
  beforeEach(() => { each = wait(30).then(() => { closed.push("each"); }); });
  afterEach(async () => { closed.push("afterEach"); await each; });
  afterAll(async () => { await whole; closed.push("afterAll"); });
  test("is not run before it", () => { closed.push("test"); });
});

describe("observation", () => {
  test("every teardown got its tick", () => {
    expect(eachOrder).toEqual([
      "afterEach", "cleanup",
      "afterEach", "cleanup",
      "afterEach", "cleanup",
      "afterEach", "cleanup", "finished",
      "afterEach", "cleanup",
    ]);
    expect(allOrder).toEqual(["second", "third", "nested", "inner afterAll", "last", "afterAll"]);
    expect(ownOrder).toEqual(["afterEach", "finished", "afterEach"]);
    expect(failedOrder).toEqual(["inner afterAll", "afterEach", "sibling", "outer afterAll"]);
  });
  test("no watchdog fired", () => { expect(barks).toEqual([]); });
  test("a hook's timeout ran in its teardown", () => {
    expect(closed).toEqual(["test", "afterEach", "each", "all", "afterAll"]);
  });
  test("the file's interval still ticks", async () => { await fileBeat.tick(); fileBeat.stop(); });
});
