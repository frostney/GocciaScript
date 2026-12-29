// The vitest compatibility shim (docs/testing-api.md, Vitest compatibility): the module a bare `vitest` specifier
// imports. It re-exports goccia:test and adds the `vi` namespace, which exists only here: the engine itself never
// grows one. Goccia.HostAPI calls this function with the global object, the host's natives and the preludes' shared
// internals when it installs the host's globals, after host.js (which says in shared.vitestShim whether this host has
// the shim) and timers.js: it captures what the shim calls, before any script runs, and registers the module, which
// its first import makes.
(function (G, n, shared) {
  'use strict';
  const mode = shared.vitestShim, makeTimers = shared.hostModules['goccia:timers'];
  // without the timers `vi`'s half of them has nothing to drive, so the host's own resolver decides what vitest names
  if (mode === undefined || makeTimers === undefined) return;
  // 'module-only': the opt-in of an embedding, which runs no pass that hoists module mocks
  const MODULE_ONLY = mode === 'module-only';
  const { Date, Error, String } = G;
  const defineProperty = Object.defineProperty, getOwnPropertyDescriptor = Object.getOwnPropertyDescriptor;
  const getPrototypeOf = Object.getPrototypeOf, setPrototypeOf = Object.setPrototypeOf, apply = Reflect.apply;
  const uncurryThis = Function.prototype.bind.bind(Function.prototype.call);
  const hasOwn = uncurryThis(Object.prototype.hasOwnProperty);
  const DatePrototypeGetTime = uncurryThis(Date.prototype.getTime);
  // a list append that defines the index (a setter on Array.prototype must not see it)
  const append = (list, v) => { defineProperty(list, list.length, { __proto__: null, value: v, writable: true, enumerable: true, configurable: true }); };
  const isDate = (v) => { try { DatePrototypeGetTime(v); return true; } catch { return false; } };

  const DOCS = 'See docs/testing-api.md (Vitest compatibility) for the supported surface.';
  const unsupported = (member, reason) => () => {
    throw new Error(`vi.${member} is not supported by the GocciaScript vitest compatibility shim. ${reason} ${DOCS}`);
  };
  const NOT_HOISTED = 'Module mocks need the pass that hoists them out of a test file before its module graph loads, ' +
    'which GocciaTestRunner and goccia --test run and this host does not.';
  const MOCK_HOST = MODULE_ONLY ? 'This host applies no module mocks. In GocciaTestRunner and goccia --test, ' : '';
  const DYNAMIC_MOCKING = MOCK_HOST + 'vi.mock with a factory is supported and is applied before the module graph is ' +
    'loaded; this member instead has to re-point a module after loading, which needs the module-cache eviction the ' +
    'GocciaScript module loader does not provide.';
  const NO_ACTUAL_MODULE = MOCK_HOST + 'vi.mock with a factory is supported, but the real module is not reachable ' +
    'once it is mocked: GocciaScript serves exactly one module per resolved address, so the original cannot be ' +
    'imported alongside the mock. Partial mocks that spread the actual module are therefore not supported either.';
  const FACTORY_SCOPE = MOCK_HOST + 'vi.mock with a factory is supported, but the factory is relocated into its own ' +
    'module scope, so there is no shared hoisted-variable scope for it to read.';
  const NO_FRAME_CLOCK = 'the timer queue is supported, but this member drives requestAnimationFrame, which ' +
    'GocciaScript does not provide: there is no display to pace a frame against.';
  const NO_NEXT_TICK = 'the timer queue is supported, but this member drains process.nextTick, and GocciaScript has ' +
    'no process. Promise jobs run on the engine microtask queue, which the async advance members already drain.';
  const NO_AUTO_ADVANCE = 'the timer queue is supported, and the manual mode is already how it behaves, so that one ' +
    'is accepted. Every other mode advances the clock against real elapsed time, which no GocciaScript clock ' +
    'measures. Advance the timers explicitly instead.';
  const ASYNC_POLLING = 'this member polls asynchronously, retrying its callback until the condition holds or a ' +
    'timeout elapses, which needs execution to suspend and resume between attempts. GocciaScript has no such ' +
    'primitive: await is a synchronous drain, and the virtual timer queue only moves when a test moves it, so a ' +
    'poll loop would spin without anything being able to change the condition.';
  const CONFIG = 'GocciaScript has no runtime-mutable test configuration.';
  const AUTOMOCK = 'vi.fn and vi.spyOn are supported, but this member builds a deep automock of an object (each ' +
    'method replaced, classes and prototype chains walked), which the shim does not implement. Replace the methods ' +
    'a test needs with vi.fn or vi.spyOn instead.';
  const IMPORTS_IN_FLIGHT = 'the engine keeps no list of the dynamic imports still loading that this member could ' +
    'wait for. Await the promise import() returns instead.';

  const makeShim = () => {
    // the test runner's InstallTestingAPI, or goccia:test's first import, makes the library
    const makeTesting = shared.hostModules['goccia:test'];
    if (makeTesting === undefined) throw new Error('vitest needs goccia:test, which this host has not installed');
    const { describe, test, it, expect, beforeAll, beforeEach, afterEach, afterAll, onTestFinished, mock, spyOn } =
      makeTesting();
    const isMock = shared.isMockFunction;
    // the virtual timer queue: goccia:timers speaks in epoch milliseconds; wrapping those in Date and returning `vi`
    // for chaining is this shim
    const timers = makeTimers();

    // what vi.fn and vi.spyOn register, as Vitest 4.1.10 does (@vitest/spy): every mock, spies included, for
    // clearAllMocks and resetAllMocks, which reach it for as long as the file runs, and what each spy put aside, for
    // the next restoreAllMocks alone. Registration happens here rather than inside `mock` and `spyOn` themselves:
    // those are also GocciaScript globals, and a suite that never touches `vi` should not pay for a registry it cannot
    // drain
    const createdMocks = [], displaced = [];
    const registerMock = (...args) => {
      const created = apply(mock, undefined, args);
      append(createdMocks, created);
      return created;
    };
    // the function that a spy on target[key] would wrap
    const spiedUpon = (target, key, access) => {
      if (access !== 'get' && access !== 'set') return target[key];
      for (let object = target; object !== null; object = getPrototypeOf(object)) {
        const found = getOwnPropertyDescriptor(object, key);
        if (found !== undefined) return setPrototypeOf(found, null)[access];
      }
    };
    // a method that is a mock already stays the mock it is, as in Vitest, so no spy ever covers another. Otherwise the
    // descriptor the spy displaced is recorded, because restoreAllMocks puts it back without touching the recorded
    // calls. Calling mockRestore() there instead would clear them, which is what the direct member does and the bulk
    // one does not
    const registerSpy = (target, key, ...rest) => {
      const previous = getOwnPropertyDescriptor(target, key);
      if (previous !== undefined) setPrototypeOf(previous, null);
      const current = spiedUpon(target, key, rest[0]);
      if (isMock(current)) return current;
      const args = [target, key];
      for (let i = 0; i < rest.length; i++) append(args, rest[i]);
      const created = apply(spyOn, undefined, args);
      append(createdMocks, created);
      append(displaced, { target, key, previous });
      return created;
    };
    // Vitest semantics: clear drops recorded calls, reset also drops the implementations added after creation, and
    // restore reverts a spy to the method it replaced while leaving bare vi.fn mocks alone
    const clearAllMocks = () => {
      for (let i = 0; i < createdMocks.length; i++) createdMocks[i].mockClear();
      return vi;
    };
    const resetAllMocks = () => {
      for (let i = 0; i < createdMocks.length; i++) createdMocks[i].mockReset();
      return vi;
    };
    // descriptor-only, and deliberately not mock.mockRestore(): the bulk member reverts the target and leaves the spy
    // reporting the calls it recorded, so a suite can still assert on them afterwards. A spy is restored once: what the
    // file puts in the method's place after that stays
    const restoreAllMocks = () => {
      for (let i = 0; i < displaced.length; i++) {
        const { target, key, previous } = displaced[i];
        if (previous !== undefined) defineProperty(target, key, previous);
        else delete target[key];
      }
      displaced.length = 0;
      return vi;
    };

    // stubs of an object's properties. The first stub of a name records the value that was there before it, so
    // stubbing the same name repeatedly still unwinds to the original, and a name that did not exist is deleted rather
    // than left behind as undefined
    const recordStub = (stubs, target, name) => {
      for (let i = 0; i < stubs.length; i++) if (stubs[i].name === name) return;
      append(stubs, { name, existed: hasOwn(target, name), value: target[name] });
    };
    const unwindStubs = (stubs, target) => {
      for (let i = stubs.length - 1; i >= 0; i--) {
        const stub = stubs[i];
        if (stub.existed) target[stub.name] = stub.value;
        else delete target[stub.name];
      }
      stubs.length = 0;
    };
    const globalStubs = [];
    const stubGlobal = (name, value) => {
      recordStub(globalStubs, G, name);
      G[name] = value;
      return vi;
    };
    const unstubAllGlobals = () => { unwindStubs(globalStubs, G); return vi; };

    // GocciaScript has no process of its own, so the environment is whatever the host injected: `--global` or
    // `--globals` put it there, and it is an ordinary object this writes to. Vitest coerces the value with String()
    // and treats undefined as a deletion, so the same source sets and clears a variable either way
    const envStubs = [];
    const environment = () => {
      const found = typeof process === 'undefined' ? undefined : process.env;
      if (found === undefined || found === null)
        throw new Error('vi.stubEnv needs a process.env to write to, and GocciaScript has no process of its own. ' +
          `Inject one with --global or --globals, as a process key holding an env object. ${DOCS}`);
      return found;
    };
    const stubEnv = (name, value) => {
      const env = environment();
      recordStub(envStubs, env, name);
      if (value === undefined) delete env[name];
      else env[name] = String(value);
      return vi;
    };
    const unstubAllEnvs = () => { unwindStubs(envStubs, environment()); return vi; };

    // Fake timers. The clock and the queue live in the engine; everything here is the shape Vitest exposes them in:
    // Date instead of epoch milliseconds, and `vi` back for chaining.
    // Vitest passes anything that is not already a Date through the Date constructor, so a date string is supported
    // API: Number(value) on one produces NaN instead of an instant. The engine refuses a non-finite result rather than
    // installing a NaN clock the way Vitest does; see docs/testing-api.md
    const toEpochMilliseconds = (value) => DatePrototypeGetTime(isDate(value) ? value : new Date(value));
    // only `now` is honoured. `toFake` has nothing to select from (there is exactly one timer queue and it is always
    // the faked one), and the auto-advance options describe real elapsed time, which no GocciaScript clock measures
    const useFakeTimers = (config) => {
      timers.useFakeTimers(config && config.now !== undefined ? toEpochMilliseconds(config.now) : undefined);
      return vi;
    };
    const setSystemTime = (value) => {
      timers.setSystemTime(value === undefined ? undefined : toEpochMilliseconds(value));
      return vi;
    };
    const getMockedSystemTime = () => {
      const milliseconds = timers.getMockedSystemTime();
      return milliseconds === null ? null : new Date(milliseconds);
    };

    // vi.mock and vi.unmock are hoisted out of the test file before it is parsed, so by the time the call runs the
    // module graph is already wired: the call itself has nothing left to do
    const hoistedDirective = (specifier, factory) => undefined;

    const vi = {
      fn: registerMock,
      spyOn: registerSpy,
      // a TypeScript type helper: at runtime it is the identity function, and Vitest defines it that way too
      mocked: (value) => value,
      // whether fn is a mock or a spy (vi.fn, vi.spyOn, the engine's mock and spyOn), as Vitest 4.1.10's is
      isMockFunction: (fn) => isMock(fn),
      // Vitest 4.1.10's: fn called with the helper's this and arguments, a thenable it returns awaited in a promise of
      // the helper's own. Vitest's names the frame so a failure points at the helper's caller; GocciaScript's stack is
      // left as it is
      defineHelper: (fn) => function (...args) {
        const result = apply(fn, this, args);
        if (result && typeof result === 'object' && typeof result.then === 'function') return (async () => await result)();
        return result;
      },
      mockObject: unsupported('mockObject', AUTOMOCK),
      dynamicImportSettled: unsupported('dynamicImportSettled', IMPORTS_IN_FLIGHT),

      mock: MODULE_ONLY ? unsupported('mock', NOT_HOISTED) : hoistedDirective,
      unmock: MODULE_ONLY ? unsupported('unmock', NOT_HOISTED) : hoistedDirective,
      doMock: unsupported('doMock', DYNAMIC_MOCKING),
      doUnmock: unsupported('doUnmock', DYNAMIC_MOCKING),
      resetModules: unsupported('resetModules', DYNAMIC_MOCKING),
      importActual: unsupported('importActual', NO_ACTUAL_MODULE),
      importMock: unsupported('importMock', NO_ACTUAL_MODULE),
      hoisted: unsupported('hoisted', FACTORY_SCOPE),

      useFakeTimers,
      useRealTimers: () => { timers.useRealTimers(); return vi; },
      isFakeTimers: () => timers.isFakeTimers(),
      setSystemTime,
      getMockedSystemTime,
      getRealSystemTime: () => timers.getRealSystemTime(),
      getTimerCount: () => timers.getTimerCount(),
      clearAllTimers: () => { timers.clearAllTimers(); return vi; },
      advanceTimersByTime: (ms) => { timers.advanceTimersByTime(ms); return vi; },
      advanceTimersByTimeAsync: async (ms) => { await timers.advanceTimersByTimeAsync(ms); return vi; },
      advanceTimersToNextTimer: () => { timers.advanceTimersToNextTimer(); return vi; },
      advanceTimersToNextTimerAsync: async () => { await timers.advanceTimersToNextTimerAsync(); return vi; },
      runAllTimers: () => { timers.runAllTimers(); return vi; },
      runAllTimersAsync: async () => { await timers.runAllTimersAsync(); return vi; },
      runOnlyPendingTimers: () => { timers.runOnlyPendingTimers(); return vi; },
      runOnlyPendingTimersAsync: async () => { await timers.runOnlyPendingTimersAsync(); return vi; },
      // the timer members the queue cannot honour: named errors rather than absent properties, so a suite reaching for
      // one is told which part of the family is missing and why
      advanceTimersToNextFrame: unsupported('advanceTimersToNextFrame', NO_FRAME_CLOCK),
      runAllTicks: unsupported('runAllTicks', NO_NEXT_TICK),
      // "manual" is not a mode this has to implement: it describes the only behaviour there is, so asking for it is
      // satisfied by doing nothing. The auto-advancing modes are the unsupported ones
      setTimerTickMode: (tickMode) => {
        if (tickMode === 'manual') return vi;
        return unsupported('setTimerTickMode', NO_AUTO_ADVANCE)();
      },

      stubGlobal,
      unstubAllGlobals,
      stubEnv,
      unstubAllEnvs,

      clearAllMocks,
      resetAllMocks,
      restoreAllMocks,

      waitFor: unsupported('waitFor', ASYNC_POLLING),
      waitUntil: unsupported('waitUntil', ASYNC_POLLING),
      setConfig: unsupported('setConfig', CONFIG),
      resetConfig: unsupported('resetConfig', CONFIG)
    };
    // Vitest exports the same namespace object under both names, and hoists vitest.mock(...) exactly as vi.mock(...)
    return { describe, test, it, expect, beforeAll, beforeEach, afterEach, afterAll, onTestFinished, mock, spyOn, vi,
      vitest: vi };
  };
  let shim;
  shared.hostModules.vitest = () => { if (shim === undefined) shim = makeShim(); return shim; };
})
