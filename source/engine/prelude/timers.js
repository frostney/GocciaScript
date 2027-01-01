// setTimeout, setInterval, clearTimeout and clearInterval over GocciaScript's deterministic virtual timer queue,
// and the goccia:timers control surface (docs/adr/0113-deterministic-virtual-timer-queue.md). In a run no timer waits
// on wall time: a timer has a due time on a virtual clock, and fires only when something moves that clock. While the
// host runs the engine's pending work in steps, the same clock follows the monotonic one (paced, below). The script's
// own clocks (Date, performance.now) go on with it where the host asks for that (n.passTime, ADR 0426).
//
// Real timers: the clock jumps to the next due timer whenever the engine runs out of work (Goccia.HostAPI's event loop
// calls shared.timers.fireNext once the microtasks drain), and the test runner drains a test's timers when its body
// and its hooks end. Fake timers: the clock moves only when the suite moves it (advanceTimersByTime and the rest),
// with the semantics probed against Vitest 4.1.10's fake timers that the ADR tabulates.
//
// Called once per realm with the global object, the host's natives (n) and the preludes' shared internals
// (reads shared.webGlobal, toDOMString and exposeTimers; sets shared.timers and shared.hostModules['goccia:timers']).
(function (G, n, shared) {
  'use strict';
  // what the functions below call, captured before any script runs: a script that replaces a prototype method or a
  // global does not reach into the timers
  const { TypeError, RangeError, Error, Number, Map, Promise } = G;
  const NumberIsFinite = Number.isFinite, NumberIsNaN = Number.isNaN, MathAbs = Math.abs, MathTrunc = Math.trunc;
  const ReflectApply = Reflect.apply, defineProperty = Object.defineProperty;
  const uncurryThis = Function.prototype.bind.bind(Function.prototype.call);
  const MapPrototypeSet = uncurryThis(Map.prototype.set), MapPrototypeDelete = uncurryThis(Map.prototype.delete);
  const MapPrototypeGet = uncurryThis(Map.prototype.get);
  const MapPrototypeClear = uncurryThis(Map.prototype.clear), MapPrototypeForEach = uncurryThis(Map.prototype.forEach);
  const MapPrototypeGetSize = uncurryThis(Object.getOwnPropertyDescriptor(Map.prototype, 'size').get);
  const ArrayPrototypeShift = uncurryThis(Array.prototype.shift);
  // an own element past the end, whatever a script put on Array.prototype
  function append(list, value) { defineProperty(list, list.length, { __proto__: null, value, writable: true, enumerable: true, configurable: true }); }
  const webGlobal = shared.webGlobal, toDOMString = shared.toDOMString;
  const LOOP_LIMIT = 10000;
  // how often the drain after a test body waits for fetch tasks, which a response's own handlers can queue for good
  const FETCH_WAITS = 10000;
  // one advance may fire a great many timers (a 10ms interval over an hour fires 360000); the bound only stops a
  // zero-period interval, which re-arms at the instant it ran so the clock cannot move past it
  const ADVANCE_LIMIT = 1000000;
  const ADVANCE_LIMIT_MESSAGE = `Aborting after firing ${ADVANCE_LIMIT} timers in a single advance: a timer keeps ` +
    'rescheduling itself at the current instant, so the clock cannot move past it. A setInterval with a period of 0 does this.';
  const NON_FINITE = 'The system time must be a finite number of milliseconds or a valid Date.';
  // the mocked clock is published as an Int64 nanosecond count: the largest whole milliseconds that fit
  const MAX_CLOCK = 9223372036854;
  const OUT_OF_RANGE = 'The resulting time is too large to represent as a nanosecond clock.';
  function requireFinite(v) { if (!NumberIsFinite(v)) throw new TypeError(NON_FINITE); }
  function requireInRange(ms) { if (!(MathAbs(ms) <= MAX_CLOCK)) throw new RangeError(OUT_OF_RANGE); }
  // HTML "report an exception" (events.js): an exception no error listener cancels is thrown on
  const reportOrThrow = shared.reportOrThrow !== undefined ? shared.reportOrThrow : (e) => { throw e; };
  const NOT_MOCKED = 'A function to advance timers was called but the timers APIs are not mocked. Call `vi.useFakeTimers()` in the test file first.';

  // ---------------- the queue ----------------
  // id -> { id, callAt, createdAt, order, fn, args, interval, host, nesting, armed, root }. root is its own id, or the
  // root of the timer whose callback started it. A host timer (AbortSignal.timeout's) is not one of the timers fake
  // timers replace, as in Vitest: it stays on the real clock while they are installed (ADR 0258)
  const queue = new Map();
  let nextId = 1;
  // real timers: the order timers were started in. An interval is started again once its callback and the
  // microtasks it queued have run (HTML "timer initialization steps" after Web IDL's script cleanup): it waits in
  // rearmed until the event loop, having drained those microtasks, calls settle, before any other host job runs
  let nextOrder = 1;
  const rearmed = [];
  function settle() {
    for (let i = 0; i < rearmed.length; i++) {
      const t = rearmed[i];
      t.order = nextOrder++;
      t.armed = true;
      if (heaped && MapPrototypeGet(queue, t.id) === t) place(t);
    }
    rearmed.length = 0;
  }
  // real timers: the armed timers of the queue, the intervals apart from the others, each a binary heap by due time and
  // then the order they were started in, so finding the next timer does not look at all that wait. A cleared timer
  // stays until it comes up, or until the heaps, once most of what they hold is cleared, are built again. Fake timers
  // are ordered and moved in ways of their own and are looked for in the queue
  const oneShots = [], intervals = [];
  let heaped = true;         // false: to be built from the queue, after fake timers
  function before(a, b) { return a.callAt < b.callAt || (a.callAt === b.callAt && a.order < b.order); }
  function place(t) {
    const heap = t.interval < 0 ? oneShots : intervals;
    let i = heap.length;
    append(heap, t);
    for (; i > 0;) {
      const parent = (i - 1) >> 1;
      if (!before(t, heap[parent])) break;
      heap[i] = heap[parent];
      i = parent;
    }
    heap[i] = t;
  }
  function removeFirst(heap) {
    const size = heap.length - 1, t = heap[size];
    heap.length = size;
    if (size === 0) return;
    let i = 0;
    for (;;) {
      let child = 2 * i + 1;
      if (child >= size) break;
      if (child + 1 < size && before(heap[child + 1], heap[child])) child++;
      if (!before(heap[child], t)) break;
      heap[i] = heap[child];
      i = child;
    }
    heap[i] = t;
  }
  function first(heap) {
    for (; heap.length > 0;) {
      if (MapPrototypeGet(queue, heap[0].id) === heap[0]) return heap[0];
      removeFirst(heap);
    }
    return undefined;
  }
  function emptyHeaps() { oneShots.length = 0; intervals.length = 0; }
  function buildHeaps() {
    if (heaped && oneShots.length + intervals.length <= 2 * MapPrototypeGetSize(queue)) return;
    emptyHeaps();
    MapPrototypeForEach(queue, (t) => { if (t.armed) place(t); });
    heaped = true;
  }
  function dropAll() { MapPrototypeClear(queue); emptyHeaps(); }
  let fake = false;
  let now = 0;               // the clock: virtual ms under real timers, epoch ms under fake timers
  let realNow = 0;           // fake timers: the real timers' virtual clock, which the host timers keep
  let installedAt = 0;       // fake timers: the clock when installed (performance.now counts from it)
  let installOrigin = 0;     // fake timers: the instant they were installed at, which clearAllTimers rewinds to
  let frozenDate = null;     // setSystemTime without fake timers: the frozen epoch ms
  // the host runs pending work in steps (ADR 0359): the real timers' clock is the monotonic clock plus origin, which goes
  // on from where the clock stood, and is read into it before a timer is added and before one is looked for
  let paced = false, origin = 0;
  function pace() {
    const at = n.monotonicNow() + origin;
    if (!fake) { if (at > now) now = at; }
    else if (at > realNow) realNow = at;
  }
  let ticking = 0;           // > 0 while an advance runs (a zero delay is then due at now + 1)
  // real timers: the timer nesting level of the task running now (HTML "timer initialization steps"), 0 outside a
  // timer's callback. It ends when the callback returns: HTML's microtask checkpoint runs each microtask as the
  // running task, so a microtask the callback queued, like a host task, is not a timer's task
  let taskNesting = 0;
  const active = [];         // real timers: those whose callbacks run now, an outer one first
  // real timers, while a test runner attributes what a callback throws: a unit of the test file (its load, a hook list,
  // a test) starts with begin, and owns the timers started while it runs and those their callbacks start, except those
  // an earlier unit's timer starts (ADR 0353)
  let unitFrom = 1;          // the first timer id of the unit that runs now
  let parked = null;         // the first exception a timer of that unit threw
  const strays = [];         // the first exception each timer of a unit that has ended threw: { error, root }
  let banked = 0;            // fake timers: the fraction of a millisecond the advances have not yet moved
  const hostTasks = [];      // resolvers of the async advances' yields, run once the microtasks drain

  function syncClocks() {
    if (fake) n.setClock(now, now - installedAt);
    else if (frozenDate !== null) n.setClock(frozenDate, NaN);
    else n.setClock(NaN, NaN);
  }

  // Web IDL long: ToNumber, which unary plus is (a BigInt or a Symbol is a TypeError), then ToInt32, which is the long
  // conversion (truncated, then taken modulo 2^32 into the signed range, NaN and the infinities 0)
  function toLong(v) { return (typeof v === 'number' ? v : +v) | 0; }
  // a timeout: converted by ToNumber as a long is, then negative and NaN are 0, and past the 32-bit range it is 1, as
  // Node, Bun and Vitest's fake timers have it (Infinity: Node and Bun only), where a long would wrap modulo 2^32
  // (ADR 0384)
  function delayOf(ms) {
    let d = typeof ms === 'number' ? ms : +ms;
    if (!(d > 0)) d = 0;   // NaN, negative and -0 alike
    if (d > 2147483647) d = 1;   // past the 32-bit range: as Node, almost at once
    return MathTrunc(d);
  }
  // HTML "timer initialization steps": under real timers a timer started from a task nested more than 5 timers deep
  // waits at least 4ms, so a zero-delay chain or interval lets the clock move on to the timers due after it
  const MAX_NESTING = 5, NESTED_MIN_DELAY = 4;
  function clamped(delay, nesting) { return !fake && nesting > MAX_NESTING && delay < NESTED_MIN_DELAY ? NESTED_MIN_DELAY : delay; }
  // host: the host's own timer (AbortSignal.timeout's), HTML "run steps after a timeout", which has no nesting level:
  // it is not clamped, and its task is not a timer task, so a timer started from it starts at nesting level 0
  // A host timer's ms is already a whole number of milliseconds, of any size (AbortSignal.timeout's unsigned long long).
  // Otherwise Web IDL converts the handler, then the timeout: a handler that is not a function is a DOMString (a Symbol
  // is a TypeError), which GocciaScript does not compile as code, so it is a TypeError once both have converted
  function add(handler, ms, args, repeat, host = false) {
    if (!host && typeof handler !== 'function') toDOMString(handler);
    // a host timer's delay is capped at the clock's range (about 292 years): past it the virtual clock would lose the
    // precision to step by a millisecond, and the timers after it would never come due
    const timeout = host ? (ms > MAX_CLOCK ? MAX_CLOCK : ms) : delayOf(ms);
    if (typeof handler !== 'function') throw new TypeError('The "callback" argument must be of type function');
    if (paced) pace();
    const id = nextId++, ctx = n.asyncGet(), owner = ownerOf(ctx);
    // (code that a failed hook left behind: its timers are given up, whenever it starts them, and on whichever clock)
    if (owner !== undefined && owner.gone) return id;
    let delay = host ? timeout : clamped(timeout, taskNesting);
    const at = host && fake ? realNow : now;
    if (delay === 0 && ticking > 0 && !(host && fake)) delay = 1;
    const t = { id, callAt: at + delay, createdAt: at, order: nextOrder++, fn: handler, args, interval: repeat ? timeout : -1,
      ctx, host, nesting: host ? 0 : taskNesting + 1, armed: true,
      root: active.length > 0 ? active[active.length - 1].root : id };
    MapPrototypeSet(queue, id, t);
    if (!fake && heaped) place(t);
    return id;
  }
  // the timers fake timers replace: all of them under real timers
  function faked(t) { return !t.host; }
  function fakedCount() {
    let count = 0;
    MapPrototypeForEach(queue, (t) => { if (faked(t)) count++; });
    return count;
  }
  // fake timers installed or removed: the timers they replace are dropped, the host timers kept
  function dropFaked() { MapPrototypeForEach(queue, (t) => { if (faked(t)) MapPrototypeDelete(queue, t.id); }); }
  // id: a Web IDL long (clearTimeout's and clearInterval's argument), converted once; but once the realm has started
  // 2^31 timers its ids are past a long's range, and such an id clears the timer it was given to
  function clear(id) {
    const v = typeof id === 'number' ? id : +id;
    MapPrototypeDelete(queue, v > 2147483647 && v < nextId ? v : toLong(v));
    if (!fake) buildHeaps();
  }
  // the earliest timer due at or before limit (all of them without one), by due time and then: under real timers the
  // order they were started in (HTML's "run steps after a timeout"); under fake timers creation time and id, as
  // Vitest's fake timers order them (ADR 0113)
  // hostOnly: under fake timers, the host timers on the real clock (the fake members see only the faked ones)
  function earliest(limit = Infinity, repeating = true, hostOnly = false) {
    settle();
    let best;
    if (!fake) {
      buildHeaps();
      best = first(oneShots);
      const interval = repeating ? first(intervals) : undefined;
      if (best === undefined || (interval !== undefined && before(interval, best))) best = interval;
      return best !== undefined && best.callAt <= limit ? best : undefined;
    }
    MapPrototypeForEach(queue, (t) => {
      if (t.callAt > limit || (!repeating && t.interval >= 0)) return;
      if (hostOnly ? faked(t) : !faked(t)) return;
      if (best === undefined || t.callAt < best.callAt || (t.callAt === best.callAt &&
        (t.createdAt < best.createdAt || (t.createdAt === best.createdAt && t.id < best.id)))) best = t;
    });
    return best;
  }
  // runs timer t, which earliest just found, at its due time; an interval is rescheduled first, so it does not drift
  function run(t) {
    if (fake && !faked(t)) { if (t.callAt > realNow) { n.passTime(t.callAt - realNow); realNow = t.callAt; } }
    else if (t.callAt > now) { if (!fake) n.passTime(t.callAt - now); now = t.callAt; }
    // the level of the code that ran it (0, unless a callback advanced fake timers), back when the callback returns
    const outer = taskNesting, depth = active.length;
    if (!fake) {
      append(active, t);
      taskNesting = t.nesting;
      removeFirst(t.interval < 0 ? oneShots : intervals);
      t.armed = false;
    }
    // an interval is started again from its own task, one level deeper. When the host paces the timers (and stalled) or
    // the clocks follow them (and a nested run took long), one that fell a whole period behind is due a period from now:
    // the turns it missed do not run in a burst
    if (t.interval >= 0) {
      const period = clamped(t.interval, t.nesting);
      t.callAt += period;
      if (!fake) {
        if (paced) pace();   // the timers before it in this turn took time
        if (t.callAt <= now && (paced || n.clocksFollowTimers())) t.callAt = now + period;
      }
      t.nesting++;
    }
    else MapPrototypeDelete(queue, t.id);
    syncClocks();
    // in the async context it was scheduled in
    const saved = n.asyncGet();
    n.asyncSet(t.ctx);
    // a real timer's callback is invoked with "report" (HTML): an exception no error listener cancels is thrown on;
    // a fake timer's is rethrown at the advance, as Vitest's are (ADR 0260). The error a test's skip throws is reported
    // nowhere (Goccia.HostAPI Work_MarkNoFailure)
    try {
      if (fake) ReflectApply(t.fn, undefined, t.args);
      else try { ReflectApply(t.fn, undefined, t.args); }
      catch (e) { if (shared.work === undefined || !shared.work.isNoFailure(e)) reportOrThrow(e); }
    } finally {
      n.asyncSet(saved);
      taskNesting = outer;
      active.length = depth;
      if (t.interval >= 0 && !fake) append(rearmed, t);
    }
  }

  // ---------------- real timers: the event loop and the runner ----------------
  // whether a timer that is not an interval is pending: until none is, the drains run the intervals too, in due order
  // with the other timers, so an uncleared interval cannot keep a drain going once nothing else is left
  function oneShotPending() {
    buildHeaps();
    return first(oneShots) !== undefined;
  }
  // No time passes between virtual timers, so timers that keep starting timers would never let a run end: a run may fire
  // LOOP_LIMIT of the timers started, or intervals started again, since its first one fired. What already waited then is
  // finite and costs nothing, however many timers a script left (an AbortSignal.timeout for each request, say)
  let budget = LOOP_LIMIT;
  let budgetFrom = 0;        // the first order that costs, 0 until a run's first timer fires
  function refill() { budget = LOOP_LIMIT; budgetFrom = 0; }
  function spend(t) {
    if (budgetFrom === 0) budgetFrom = nextOrder;
    if (t.order < budgetFrom) return true;
    if (budget === 0) return false;
    budget--;
    return true;
  }
  // the next host task, else under real timers the next timer (intervals too when asked, or while a timer that is not
  // an interval is pending); false when neither runs, and LOOP_LIMIT when the run's budget does not cover that timer,
  // which stays queued: Goccia.HostAPI's TimerBudgetSpent decides what follows.
  // dueOnly: only a timer due at the current virtual time, so the clock does not jump while real work is pending.
  // park: a test runner attributes the work's errors to the unit that left it (Goccia.Promise's JobErrorsToHost), so
  // a callback's exception is kept; otherwise it propagates out of the event loop and fails the run as
  // an uncaught error, as a throwing queued callback does and as Node treats an exception that reaches its event loop.
  // final: the test report is done, so the intervals wait while other timers run (ADR 0259)
  // starts: the first call of a run, which has its whole budget
  function fireNext(repeating, dueOnly, park, final = false, starts = false) {
    if (starts) { refill(); active.length = 0; }   // (a run that was stopped in a callback left it there)
    if (hostTasks.length > 0) { ArrayPrototypeShift(hostTasks)(); return true; }
    if (MapPrototypeGetSize(queue) === 0) return false;
    // under fake timers only the host timers run here, on the real clock
    const t = earliest(dueOnly ? (fake ? realNow : now) : Infinity, repeating || fake || (!final && oneShotPending()), fake);
    if (t === undefined) return false;
    if (!spend(t)) return LOOP_LIMIT;
    if (!park) { run(t); return true; }
    try { run(t); } catch (e) { keep(t, e); }
    return true;
  }
  // owner: a test's, under which its function's timers are known (enter); none for any other unit
  let testOwner = undefined;
  function begin(owner = undefined) { unitFrom = nextId; testOwner = owner; }
  function keep(t, error) {
    if (t.root >= unitFrom) { if (parked === null) parked = { error }; return; }
    for (let i = 0; i < strays.length; i++) if (strays[i].root === t.root) return;
    append(strays, { error, root: t.root });
  }
  // what a timer of the unit that ends threw, or null
  function takeError() { const p = parked; parked = null; return p; }
  // ---------------- real timers in steps (Goccia.HostAPI's RunTurn) ----------------
  // the clock follows the monotonic one from here on, or stands still again for a run, whose timers move it
  function setPaced(on) {
    if (paced) pace();
    else if (on) origin = (fake ? realNow : now) - n.monotonicNow();
    paced = on;
  }
  // one turn fires what was due and waiting when it started, each timer in a call of its own; what its callbacks start
  // waits for the next turn, so a turn ends whatever they do, and needs no budget
  let turnAt = 0, turnOrder = 0, turnTasks = 0;
  function nextOfTurn() {
    if (MapPrototypeGetSize(queue) === 0) return undefined;
    const t = earliest(turnAt, true, fake);
    return t !== undefined && t.order < turnOrder ? t : undefined;
  }
  // before anything else of the turn runs; whether fireDue has something to run in it
  function startTurn() {
    settle();
    if (paced) pace();
    turnAt = fake ? realNow : now;
    turnOrder = nextOrder;
    turnTasks = hostTasks.length;
    return turnTasks > 0 || nextOfTurn() !== undefined;
  }
  function fireDue() {
    if (turnTasks > 0 && hostTasks.length > 0) { turnTasks--; ArrayPrototypeShift(hostTasks)(); return true; }
    const t = nextOfTurn();
    if (t === undefined) return false;
    run(t);
    return true;
  }
  // the milliseconds until a turn has something to run: 0 when it has now, -1 when no timer waits
  function untilDue() {
    if (hostTasks.length > 0) return 0;
    if (MapPrototypeGetSize(queue) === 0) return -1;
    if (paced) pace();
    const t = earliest(Infinity, true, fake);
    if (t === undefined) return -1;
    const left = t.callAt - (fake ? realNow : now);
    return left > 0 ? left : 0;
  }
  // a deterministic engine's wait: its clock is moved, no time passes
  function pass(ms) { n.passTime(ms); if (fake) realNow += ms; else now += ms; }
  // a nested sandbox run has ended whose timers waited ms: that time passed here too, and the script's clocks have it
  function passed(ms) { origin += ms; if (fake) realNow += ms; else now += ms; }
  // the test runner, after a test's function, after its hooks and after a nested suite's afterAll: the fetch tasks (a
  // data: URL's response, ADR 0284) and timers, the fetch tasks first as the event loop runs them. owners: what ends
  // there (a test's function, its hooks, a suite's), whose timers the drain runs, its intervals while another timer is
  // waited for, and then drops. What others started stays (ADR 0433), and runs only when it is due before a timeout
  // that was queued when the drain began, or already: a timeout that a hook set for its teardown to clear does not fire
  // because the clock jumps. The timeouts that callbacks start later run as long as nobody else's comes first; a chain
  // that has to stop there goes on when the clock does. body: the owner is a test's function, whose intervals are left
  // to the test's hooks. Under fake timers, installed before the drain or by one of its callbacks, it runs only the host
  // timers, which the fake members do not reach: the faked ones are the fake timers' API's to run. It has a budget of
  // its own, and so have the hooks that run after it; once that is spent, nothing of what ends there stays
  // without owners: a drain while the suites are collected (ADR 0392), which waits for every timer that is not an
  // interval, spends what is left of the budget and leaves it so, for one limit across the load and every pass of the
  // collection (the test runner refills it once the collection ends): a chain the load stopped at the limit is not
  // started again before the tests, and timers that keep registering suites cannot keep the collection going. What is
  // left once nothing else runs stays queued, an interval the file started say
  async function drainTest(owners = undefined, body = false) {
    const collected = owners === undefined;
    if (!collected) { refill(); end(owners); }
    let begun = false, spent = false, bound, last;
    for (let waits = 0; ;) {
      const tasks = shared.fetchTasks;
      if (tasks !== undefined && tasks.pending()) {
        if (++waits > FETCH_WAITS) break;
        await tasks.settled();
        continue;
      }
      if (MapPrototypeGetSize(queue) === 0) break;
      let t;
      if (collected) t = earliest(Infinity, fake || oneShotPending(), fake);
      else {
        if (!begun) { begun = true; bound = last = lastEnded(); }
        else if (last !== undefined && MapPrototypeGet(queue, last.id) !== last) last = lastEnded(bound);
        if (last === undefined) {
          t = earliest(fake ? realNow : now, false, fake);
          if (t === undefined) {
            const next = earliest(Infinity, false, fake);
            if (next === undefined || !ended(next)) break;
          }
        }
        if (t === undefined) t = earliest(Infinity, true, fake);
      }
      if (t === undefined) break;
      if (!spend(t)) { spent = true; break; }
      try { run(t); } catch (e) { keep(t, e); }
      await yieldTask();
    }
    const p = takeError();
    if (!collected) {
      if (spent) dropEnded();
      else if (MapPrototypeGetSize(queue) > 0) MapPrototypeForEach(queue, (t) => {
        if (!ended(t)) return;
        if (t.interval < 0) ownerOf(t.ctx).late = true;
        else if (!body) MapPrototypeDelete(queue, t.id);
      });
      refill();
    }
    return p;
  }
  // owners' work is over: what is left of their timers, and any they still start, goes with the drains
  function end(owners) { for (let i = 0; i < owners.length; i++) owners[i].over = true; }
  function ended(t) {
    const owner = ownerOf(t.ctx);
    return owner !== undefined && owner.over && (!fake || !faked(t));
  }
  // the last timeout a drain waits for, one due no later than bound when that is given. late: an owner whose timeouts an
  // earlier drain left behind somebody else's, for which none waits
  function lastEnded(bound = undefined) {
    let last;
    MapPrototypeForEach(queue, (t) => {
      if (t.interval < 0 && (bound === undefined || t.callAt <= bound.callAt) && (last === undefined || before(last, t)) &&
        ended(t) && !ownerOf(t.ctx).late) last = t;
    });
    return last;
  }
  function dropEnded() { MapPrototypeForEach(queue, (t) => { if (ended(t)) MapPrototypeDelete(queue, t.id); }); }
  function yieldTask() { return new Promise((resolve) => { append(hostTasks, resolve); }); }

  // ---------------- fake timers ----------------
  function requireFake() { if (!fake) throw new Error(NOT_MOCKED); }
  function useFakeTimers(start = undefined) {
    let at;
    if (start !== undefined && !NumberIsNaN(Number(start))) at = Number(start);
    else if (fake) at = now;
    else if (frozenDate !== null) at = frozenDate;
    else at = n.realNow();
    requireFinite(at);
    requireInRange(at);
    dropFaked();
    if (!fake) { realNow = now; emptyHeaps(); heaped = false; }
    banked = 0;
    fake = true;
    now = at;
    installedAt = at;
    installOrigin = at;
    frozenDate = null;
    syncClocks();
  }
  function useRealTimers() {
    if (fake) { dropFaked(); now = realNow; }
    fake = false;
    frozenDate = null;
    syncClocks();
  }
  function setSystemTime(ms = undefined) {
    let t = ms === undefined ? n.realNow() : Number(ms);
    requireFinite(t);
    requireInRange(t);
    t = MathTrunc(t);
    if (fake) {
      const delta = t - now;
      now = t;
      MapPrototypeForEach(queue, (e) => { if (faked(e)) { e.callAt += delta; e.createdAt += delta; } });
      installedAt += delta;   // performance.now is not moved by setSystemTime
    } else frozenDate = t;
    syncClocks();
  }
  // moves the clock by ms: every timer due by then, no microtasks between (async: drained before the first and
  // after each); the first exception recorded and rethrown at the end
  // the advance's target: whole milliseconds move the clock, the fraction is banked; checked before anything moves
  function tickTarget(ms) {
    requireFake();
    const d = Number(ms);
    requireFinite(d);
    if (d < 0) throw new TypeError('Negative ticks are not supported');
    let target = now + MathTrunc(d);
    let bank = banked + (d - MathTrunc(d));
    if (bank >= 1 - 1e-9) { target += 1; bank -= 1; }
    requireInRange(target);
    requireInRange(target - installedAt);
    banked = bank;
    return target;
  }
  function tickSync(ms) {
    const target = tickTarget(ms);
    let error = null, count = 0;
    ticking++;
    try {
      for (;;) {
        const t = earliest(target);
        if (t === undefined) break;
        if (++count > ADVANCE_LIMIT) throw new Error(ADVANCE_LIMIT_MESSAGE);
        try { run(t); } catch (e) { if (error === null) error = { e }; }
      }
    } finally { ticking--; }
    if (target > now) now = target;
    syncClocks();
    if (error !== null) throw error.e;
  }
  async function tickAsync(ms) {
    const target = tickTarget(ms);
    let error = null, count = 0;
    await yieldTask();
    for (;;) {
      const t = earliest(target);
      if (t === undefined) break;
      if (++count > ADVANCE_LIMIT) throw new Error(ADVANCE_LIMIT_MESSAGE);
      ticking++;
      try { run(t); } catch (e) { if (error === null) error = { e }; } finally { ticking--; }
      await yieldTask();
    }
    if (target > now) now = target;
    syncClocks();
    if (error !== null) throw error.e;
  }
  // the next timer, refused before it fires when its due time is past what the clock can hold
  function nextChecked() {
    const t = earliest();
    if (t !== undefined) { requireInRange(t.callAt); requireInRange(t.callAt - installedAt); }
    return t;
  }
  function next() {
    requireFake();
    const t = nextChecked();
    if (t === undefined) return;
    ticking++;
    try { run(t); } finally { ticking--; }
    tickSync(0);
  }
  async function nextAsync() {
    requireFake();
    await yieldTask();
    const t = nextChecked();
    if (t === undefined) return;
    ticking++;
    try { run(t); } finally { ticking--; }
    await tickAsync(0);
  }
  function runAll() {
    requireFake();
    for (let i = 0; i < LOOP_LIMIT; i++) {
      const t = nextChecked();
      if (t === undefined) return;
      ticking++;
      try { run(t); } finally { ticking--; }
    }
    if (fakedCount() > 0) throw new Error(`Aborting after running ${LOOP_LIMIT} timers, assuming an infinite loop!`);
  }
  async function runAllAsync() {
    requireFake();
    await yieldTask();
    for (let i = 0; i < LOOP_LIMIT; i++) {
      const t = nextChecked();
      if (t === undefined) return;
      ticking++;
      try { run(t); } finally { ticking--; }
      await yieldTask();
    }
    if (fakedCount() > 0) throw new Error(`Aborting after running ${LOOP_LIMIT} timers, assuming an infinite loop!`);
  }
  function lastPendingDue() {
    let last = now;
    MapPrototypeForEach(queue, (t) => { if (faked(t) && t.callAt > last) last = t.callAt; });
    return last;
  }
  function runOnlyPending() { requireFake(); tickSync(lastPendingDue() - now); }
  async function runOnlyPendingAsync() { requireFake(); await tickAsync(lastPendingDue() - now); }

  // ---------------- the globals and goccia:timers ----------------
  // methods: an operation of Web IDL is not a constructor and has no prototype
  const { setTimeout, setInterval, clearTimeout, clearInterval } = {
    setTimeout(handler, timeout = 0, ...args) { return add(handler, timeout, args, false); },
    setInterval(handler, timeout = 0, ...args) { return add(handler, timeout, args, true); },
    clearTimeout(id = undefined) { clear(id); },
    clearInterval(id = undefined) { clear(id); }
  };
  // a host without timers (GocciaRunner without --virtual-timers) keeps the queue for its own users (AbortSignal.timeout) but exposes
  // neither the globals nor goccia:timers
  const exposed = shared.exposeTimers !== false;
  if (exposed) {
    webGlobal(G, 'setTimeout', setTimeout);
    webGlobal(G, 'setInterval', setInterval);
    webGlobal(G, 'clearTimeout', clearTimeout);
    webGlobal(G, 'clearInterval', clearInterval);
  }

  const timersModule = {
    useFakeTimers(now = undefined) { useFakeTimers(now); },
    useRealTimers() { useRealTimers(); },
    isFakeTimers() { return fake; },
    setSystemTime(ms = undefined) { setSystemTime(ms); },
    getMockedSystemTime() { return fake ? now : frozenDate; },
    getRealSystemTime() { return n.realNow(); },
    advanceTimersByTime(ms = 0) { tickSync(ms); },
    advanceTimersByTimeAsync(ms = 0) { return tickAsync(ms); },
    advanceTimersToNextTimer(steps = 1) { for (let i = 0; i < steps; i++) next(); },
    async advanceTimersToNextTimerAsync(steps = 1) { for (let i = 0; i < steps; i++) await nextAsync(); },
    runAllTimers() { runAll(); },
    runAllTimersAsync() { return runAllAsync(); },
    runOnlyPendingTimers() { runOnlyPending(); },
    runOnlyPendingTimersAsync() { return runOnlyPendingAsync(); },
    clearAllTimers() {
      // the fake clock's reset: nothing pending, and the clock back at the instant fake timers were installed
      if (fake) { dropFaked(); now = installOrigin; installedAt = installOrigin; banked = 0; syncClocks(); }
      else dropAll();
    },
    getTimerCount() { requireFake(); return fakedCount(); }
  };
  if (exposed) shared.hostModules['goccia:timers'] = () => timersModule;
  // the host: what is left on the real timers does not run (fake timers are the suite's), after the tests or a run that
  // failed. keepError: when the timers spent the limit inside a unit (ADR 0347), whose exception is kept for it to report
  // with the limit's error; a test's own timers go then, and its hooks' stay for its teardown
  function discard(keepError = false) {
    if (!keepError) parked = null;
    else if (testOwner !== undefined) { end([testOwner]); dropEnded(); return; }
    if (!fake) dropAll();
    else MapPrototypeForEach(queue, (t) => { if (!faked(t)) MapPrototypeDelete(queue, t.id); });
  }
  // the test runner, after a test's function whose wait it ended or whose deadline expired: with the function's timers
  // goes what waited for a turn of the event loop, its drain say, which would go on inside the next test
  function abandonTest() {
    parked = null;
    end([testOwner]);
    dropEnded();
    hostTasks.length = 0;
  }
  // the test runner's hooks and tests: what is called between enter and leave has owner in the async context, which what
  // it starts keeps, whenever it starts it (Goccia.Promise). A context it entered (enterWith) stays, with the owner from
  // before
  const OWNER = {};
  function ownerOf(ctx) { return ctx === undefined ? undefined : MapPrototypeGet(ctx, OWNER); }
  // ctx with owner as its owner, without one when owner is undefined
  function ownedBy(ctx, owner) {
    const next = new Map();
    if (ctx !== undefined) MapPrototypeForEach(ctx, (v, k) => { if (k !== OWNER) MapPrototypeSet(next, k, v); });
    if (owner !== undefined) MapPrototypeSet(next, OWNER, owner);
    return next;
  }
  function enter(owner) {
    const saved = n.asyncGet(), own = ownedBy(saved, owner);
    n.asyncSet(own);
    return { __proto__: null, saved, own };
  }
  function leave(entered) {
    const left = n.asyncGet(), owner = ownerOf(entered.saved);
    n.asyncSet(left === entered.own ? entered.saved : left === undefined && owner === undefined ? left : ownedBy(left, owner));
  }
  function callOwned(owner, fn, args) {
    const entered = enter(owner);
    try { return ReflectApply(fn, undefined, args); } finally { leave(entered); }
  }
  // a test run, which is its own whoever starts it, a hook of an earlier run say: what its describe bodies start is theirs
  function unowned(fn) { return ownerOf(n.asyncGet()) === undefined ? fn() : callOwned(undefined, fn, []); }
  // node:async_hooks, where a script runs a function in a context it captured (AsyncResource, AsyncLocalStorage.bind and
  // snapshot): that context with the owner of the code that runs now. What the function starts is that code's, a hook's
  // say, whoever captured the context: neither another hook's, which may have failed, nor nobody's
  function restored(ctx) {
    const owner = ownerOf(n.asyncGet());
    return ownerOf(ctx) === owner ? ctx : ownedBy(ctx, owner);
  }
  // the test runner, after hooks that failed, once nothing follows them: the real timers that an owner marked failed
  // started do not run, and neither do those that code it left behind starts later (add)
  function abandonFailed(owners) {
    for (let i = 0; i < owners.length; i++) if (owners[i].failed) owners[i].gone = true;
    MapPrototypeForEach(queue, (t) => {
      const owner = ownerOf(t.ctx);
      if (owner !== undefined && owner.failed && (!fake || !faked(t))) MapPrototypeDelete(queue, t.id);
    });
  }
  // the test runner, after a suite's callback whose wait it ended: the real timers the callback started, and those their
  // callbacks started, go with what waited for a turn, so none of it fires in the next suite's time or spends its limit;
  // the timers of the units before it, an interval the file's own code started among them, stay
  function abandonOwn() {
    parked = null;
    MapPrototypeForEach(queue, (t) => { if (t.root >= unitFrom && (!fake || !faked(t))) MapPrototypeDelete(queue, t.id); });
    hostTasks.length = 0;
  }
  // a test's or a describe's own deadline stopped its code wherever it was, a callback's or the queue's here: what that
  // left half done is put right, with the timers that wait kept. outer: what running() gave before that code ran, since
  // a callback or an advance that called describe goes on
  function running() { return { nesting: taskNesting, ticks: ticking, depth: active.length }; }
  function interrupted(outer) {
    taskNesting = outer.nesting;
    ticking = outer.ticks;
    active.length = outer.depth;
    emptyHeaps();
    heaped = false;
    settle();
    // an interval waits for its callback's end only while that callback goes on
    MapPrototypeForEach(queue, (t) => { t.armed = true; });
    for (let i = 0; i < active.length; i++) active[i].armed = false;
  }
  // the host, after a limit or a stop request ended an entry, whose timers it dropped
  function stopped() { interrupted({ nesting: 0, ticks: 0, depth: 0 }); }
  shared.timers = { fireNext, setPaced, stopped, startTurn, fireDue, untilDue, pass, passed, drainTest, begin, takeError, strays, refill, add, clear, discard, abandonTest, abandonOwn, enter, leave, callOwned, unowned, restored, abandonFailed, running, interrupted, count: () => MapPrototypeGetSize(queue),
    queue, oneShots, intervals, hostTasks, rearmed, settle };
  if (exposed) shared.runtimeGlobals.push('setTimeout', 'setInterval', 'clearTimeout', 'clearInterval');
})
