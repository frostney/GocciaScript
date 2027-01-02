// The test framework API (docs/testing-api.md): describe / test / expect, hooks, mocks and runTests, as the
// GocciaTestRunner injects them. Written in JavaScript so it runs on any engine. The matchers, the asymmetric matchers
// and their equality follow GocciaScript's own testing library (Goccia.Builtins.TestingLibrary,
// Goccia.Builtins.Testing.DeepEquality, Goccia.Values.AsymmetricMatcher), messages included, so a suite reports the
// same results on both engines.
// Goccia.HostAPI calls this function with the global object and the preludes' shared internals when it installs the
// host's globals, before any script runs: it captures what the library calls and returns the function that makes the
// library. Goccia.HostAPI calls that one when goccia:test is first imported (the test runner: before the test file
// runs) and keeps the API it returns, whose report(done) runs the registered suites and passes done their result as
// JSON, or undefined and the error that stopped them.
(function (global, shared) {
  'use strict';
  // the intrinsics as the realm made them: a script's top-level declarations can replace these globals later
  // (function Object() {} in compat-function code) while the library keeps working
  const { Object, Array, Error, TypeError, RangeError, SyntaxError, String, Number, Boolean, Symbol, BigInt, RegExp,
    Promise, Set, Map, Function, Proxy, Uint8Array } = global;
  // the namespaces' members the library calls, as the realm made them (a script may replace Math.trunc or
  // JSON.stringify later; each record is one literal, as every run of a host takes these captures), and each
  // prototype method the library calls as a function of its receiver
  const { Math: RealmMath, JSON: RealmJSON, Reflect: RealmReflect } = global;
  const Math = { __proto__: null, abs: RealmMath.abs, max: RealmMath.max, pow: RealmMath.pow, sign: RealmMath.sign,
    trunc: RealmMath.trunc };
  const JSON = { __proto__: null, stringify: RealmJSON.stringify };
  const Reflect = { __proto__: null, apply: RealmReflect.apply, construct: RealmReflect.construct, ownKeys: RealmReflect.ownKeys };
  const ObjectDefineProperty = Object.defineProperty, ObjectIs = Object.is, ObjectGetPrototypeOf = Object.getPrototypeOf;
  const ObjectGetOwnPropertyNames = Object.getOwnPropertyNames, ObjectAssign = Object.assign;
  const ArrayPrototype = Array.prototype;
  const ObjectSetPrototypeOf = Object.setPrototypeOf;
  const NumberIsNaN = Number.isNaN, NumberIsFinite = Number.isFinite, NumberIsInteger = Number.isInteger;
  const promiseResolve = Promise.resolve, promiseReject = Promise.reject;
  const PromiseResolve = (v) => Reflect.apply(promiseResolve, Promise, [v]);
  const PromiseReject = (e) => Reflect.apply(promiseReject, Promise, [e]);
  const uncurryThis = Function.prototype.bind.bind(Function.prototype.call);
  const StringPrototypeSplit = uncurryThis(String.prototype.split), StringPrototypeTrim = uncurryThis(String.prototype.trim);
  const StringPrototypeStartsWith = uncurryThis(String.prototype.startsWith);
  const StringPrototypeIncludes = uncurryThis(String.prototype.includes), StringPrototypeSlice = uncurryThis(String.prototype.slice);
  const StringPrototypeToWellFormed = uncurryThis(String.prototype.toWellFormed);
  const ArrayPrototypeJoin = uncurryThis(Array.prototype.join), ArrayPrototypeIncludes = uncurryThis(Array.prototype.includes);
  const ArrayPrototypeIndexOf = uncurryThis(Array.prototype.indexOf);
  const ArrayPrototypeSort = uncurryThis(Array.prototype.sort), ArrayPrototypeShift = uncurryThis(Array.prototype.shift);
  const ArrayPrototypeReverse = uncurryThis(Array.prototype.reverse);
  const RegExpPrototypeExec = uncurryThis(RegExp.prototype.exec);
  const FunctionPrototypeToString = uncurryThis(Function.prototype.toString);
  const FunctionPrototypeBind = uncurryThis(Function.prototype.bind);
  const ObjectPrototypeHasOwnProperty = uncurryThis(Object.prototype.hasOwnProperty);
  const mapSize = uncurryThis(Object.getOwnPropertyDescriptor(Map.prototype, 'size').get);
  const setSize = uncurryThis(Object.getOwnPropertyDescriptor(Set.prototype, 'size').get);
  // a Set's or Map's size through its internal slot
  const sizeOf = (v) => (isSet(v) ? setSize(v) : mapSize(v));
  const hasOwn = Object.prototype.hasOwnProperty;
  const propertyIsEnumerable = Object.prototype.propertyIsEnumerable;
  const getOwnPropertyDescriptor = Object.getOwnPropertyDescriptor;
  const getOwnPropertySymbols = Object.getOwnPropertySymbols;
  const keysOf = Object.keys;
  const apply = Reflect.apply, ReflectDefineProperty = RealmReflect.defineProperty;
  const isArray = Array.isArray;
  const isObject = (v) => v !== null && (typeof v === 'object' || typeof v === 'function');
  const brand = (fn) => (v) => { try { apply(fn, v, []); return true; } catch { return false; } };
  const regExpSource = getOwnPropertyDescriptor(RegExp.prototype, 'source').get;
  const isRegExp = (v) => isObject(v) && v !== RegExp.prototype && brand(regExpSource)(v);
  // the typed array's kind ('Uint8Array', ...), or undefined for anything else
  const typedArrayTag = getOwnPropertyDescriptor(ObjectGetPrototypeOf(Int8Array.prototype), Symbol.toStringTag).get;
  const typedKind = (v) => apply(typedArrayTag, v, []);
  const isError = typeof Error.isError === 'function' ? Error.isError : (v) => v instanceof Error;
  // Whether an object is a Set (1), a Map (2) or neither (0), by its internal slot. The brand check throws for
  // anything else, and making that TypeError walks every frame on the stack, so while a comparison runs each object's
  // answer is kept (collectionKinds, which withKinds sets): the slots an object is made with never change, and a deep
  // comparison that meets one object again and again would otherwise pay for the whole stack each time. An array, a
  // typed array, a function or an error holds neither slot (nor does a revoked proxy, which Array.isArray throws for).
  const SetBrand = brand(getOwnPropertyDescriptor(Set.prototype, 'size').get);
  const MapBrand = brand(getOwnPropertyDescriptor(Map.prototype, 'size').get);
  const kindsMap = new Map();
  const kindsGet = uncurryThis(Map.prototype.get), kindsSet = uncurryThis(Map.prototype.set);
  const kindsClear = uncurryThis(Map.prototype.clear);
  let collectionKinds = null;
  function collectionKind(v) {
    if (typeof v === 'function' || typedKind(v) !== undefined || isError(v)) return 0;
    try { if (isArray(v)) return 0; } catch { return 0; }
    if (collectionKinds === null) return SetBrand(v) ? 1 : MapBrand(v) ? 2 : 0;
    let k = kindsGet(collectionKinds, v);
    if (k === undefined) {
      k = SetBrand(v) ? 1 : MapBrand(v) ? 2 : 0;
      kindsSet(collectionKinds, v, k);
    }
    return k;
  }
  // calls f with these arguments, keeping the kinds for the outermost comparison and letting them go when it ends
  function withKinds(f, a, b, c, d, e, g) {
    if (collectionKinds !== null) return f(a, b, c, d, e, g);
    collectionKinds = kindsMap;
    try {
      return f(a, b, c, d, e, g);
    } finally {
      collectionKinds = null;
      kindsClear(kindsMap);
    }
  }
  const isSet = (v) => isObject(v) && collectionKind(v) === 1;
  const isMap = (v) => isObject(v) && collectionKind(v) === 2;
  const setForEach = Set.prototype.forEach, setHas = Set.prototype.has;
  const mapForEach = Map.prototype.forEach, mapHas = Map.prototype.has, mapGet = Map.prototype.get;
  const promiseThen = Promise.prototype.then;
  const PromiseIntrinsic = Promise, PromisePrototype = Promise.prototype;
  const DatePrototype = global.Date.prototype;
  const RegExpPrototype = RegExp.prototype;
  const BooleanPrototype = Boolean.prototype;
  const NumberPrototype = Number.prototype;
  const StringPrototype = String.prototype;
  const BigIntPrototype = BigInt.prototype, SymbolPrototype = Symbol.prototype;
  const SymbolToPrimitive = Symbol.toPrimitive, SymbolIterator = Symbol.iterator;
  // prototype-chain check without calling a script's Symbol.hasInstance
  const hasPrototype = (v, proto) => {
    if (!isObject(v)) return false;
    for (let p = ObjectGetPrototypeOf(v); p !== null; p = ObjectGetPrototypeOf(p)) if (p === proto) return true;
    return false;
  };
  const isPromise = (v) => hasPrototype(v, PromisePrototype);
  const isDateProto = (v) => hasPrototype(v, DatePrototype);
  const isStringProto = (v) => hasPrototype(v, StringPrototype);
  const StringCtor = String, NumberCtor = Number, BooleanCtor = Boolean, BigIntCtor = BigInt, SymbolCtor = Symbol;
  const FunctionCtor = Function, ObjectCtor = Object;
  // the primitive inside a string or number, boxed or not, or undefined
  const unbox = (proto, type) => {
    const valueOf = proto.valueOf;
    return (v) => {
    if (typeof v === type) return v;
    if (isObject(v)) { try { return apply(valueOf, v, []); } catch {} }
    return undefined;
    };
  };
  const stringOf = unbox(String.prototype, 'string');
  const numberOf = unbox(Number.prototype, 'number');
  // appends without [[Set]], so an index setter or read-only index a test installs on Array.prototype or
  // Object.prototype never sees the library's own bookkeeping
  const append = (list, v) => {
    ObjectDefineProperty(list, list.length, { __proto__: null, value: v, writable: true, enumerable: true, configurable: true });
  };
  // a rest parameter's argument i, undefined past those given (the list's index there would be read from
  // Array.prototype and Object.prototype)
  const arg = (list, i) => (i < list.length ? list[i] : undefined);
  // a property the library adds to one of its own objects (test.skip, expect.any, a matcher alias), defined as an
  // assignment would make it: assigning would reach a setter a script put on Function.prototype or Object.prototype
  const put = (o, k, v) => {
    ObjectDefineProperty(o, k, { __proto__: null, value: v, writable: true, enumerable: true, configurable: true });
  };
  // list operations by index: Array.prototype's map, filter and spreading would look up a constructor, Symbol.species
  // or the array iterator
  const copyList = (list) => { const r = []; for (let i = 0; i < list.length; i++) append(r, list[i]); return r; };
  const concatLists = (a, b) => { const r = copyList(a); for (let i = 0; i < b.length; i++) append(r, b[i]); return r; };
  const mapList = (list, f) => { const r = []; for (let i = 0; i < list.length; i++) append(r, f(list[i], i)); return r; };
  const filterList = (list, f) => { const r = []; for (let i = 0; i < list.length; i++) if (f(list[i], i)) append(r, list[i]); return r; };
  const someList = (list, f) => { for (let i = 0; i < list.length; i++) if (f(list[i], i)) return true; return false; };
  const everyList = (list, f) => { for (let i = 0; i < list.length; i++) if (!f(list[i], i)) return false; return true; };
  // s with each match of the global pattern re replaced by f(match), by RegExpBuiltinExec (replace would look up the
  // pattern's Symbol.replace, flags and exec)
  const replaceMatches = (s, re, f) => {
    let out = '', last = 0, m;
    re.lastIndex = 0;
    while ((m = RegExpPrototypeExec(re, s)) !== null) {
      out += StringPrototypeSlice(s, last, m.index) + f(m);
      last = m.index + m[0].length;
      if (m[0].length === 0) re.lastIndex++;
    }
    return out + StringPrototypeSlice(s, last);
  };
  // line breaks as LF (a CRLF or a lone CR)
  const toLF = (s) => {
    if (!StringPrototypeIncludes(s, '\r')) return s;
    let out = '';
    for (let i = 0; i < s.length; i++) { if (s[i] !== '\r') out += s[i]; else { out += '\n'; if (i + 1 < s.length && s[i + 1] === '\n') i++; } }
    return out;
  };

  // the rest of what the library calls, captured here with the lines above rather than where it is used, so the
  // install function below runs without looking up anything a script can replace
  // each stringMatching pattern's source and flags, read when it was made (its own RegExp's getters live on
  // RegExp.prototype, which a script may replace)
  const patternSource = uncurryThis(regExpSource), patternOf = new global.WeakMap();
  const WeakMapPrototypeGet = uncurryThis(global.WeakMap.prototype.get), WeakMapPrototypeSet = uncurryThis(global.WeakMap.prototype.set);
  const WeakMapCtor = global.WeakMap;
  // a pattern's canonical flags from its internal slot, each flag's own getter (the flags getter looks each one up)
  const FLAG_GETTERS = [];
  for (const [f, k] of [['d', 'hasIndices'], ['g', 'global'], ['i', 'ignoreCase'], ['m', 'multiline'], ['s', 'dotAll'],
    ['u', 'unicode'], ['v', 'unicodeSets'], ['y', 'sticky']]) append(FLAG_GETTERS, [f, uncurryThis(getOwnPropertyDescriptor(RegExp.prototype, k).get), k]);
  const dateToISOString = DatePrototype.toISOString;
  const dateGetTime = DatePrototype.getTime;
  const DatePrototypeGetTime = uncurryThis(dateGetTime);
  const isDateValue = brand(dateGetTime);
  const objectToString = Object.prototype.toString;
  const ObjectPrototypeToString = uncurryThis(objectToString);
  const BooleanPrototypeValueOf = uncurryThis(BooleanPrototype.valueOf);
  const NumberPrototypeValueOf = uncurryThis(NumberPrototype.valueOf);
  const StringPrototypeValueOf = uncurryThis(StringPrototype.valueOf);
  const isStringObj = brand(StringPrototype.valueOf);
  const StringPrototypeIterator = uncurryThis(StringPrototype[SymbolIterator]);
  const StringIteratorNext = uncurryThis(ObjectGetPrototypeOf(StringPrototypeIterator('')).next);
  const weakMapHas = global.WeakMap.prototype.has, weakSetHas = global.WeakSet.prototype.has;
  const isWeakMap = (v) => { try { apply(weakMapHas, v, [{}]); return true; } catch { return false; } };
  const isWeakSet = (v) => { try { apply(weakSetHas, v, [{}]); return true; } catch { return false; } };
  const arrayBufferByteLength = getOwnPropertyDescriptor(global.ArrayBuffer.prototype, 'byteLength').get;
  const sharedBufferByteLength = global.SharedArrayBuffer ?
    getOwnPropertyDescriptor(global.SharedArrayBuffer.prototype, 'byteLength').get : undefined;
  const dataViewBuffer = getOwnPropertyDescriptor(global.DataView.prototype, 'buffer').get;
  const dataViewByteLength = getOwnPropertyDescriptor(global.DataView.prototype, 'byteLength').get;
  const dataViewByteOffset = getOwnPropertyDescriptor(global.DataView.prototype, 'byteOffset').get;
  const DataViewPrototype = global.DataView.prototype, ArrayBufferPrototype = global.ArrayBuffer.prototype;
  const isArrayBuffer = brand(arrayBufferByteLength);
  const isSharedBuffer = (v) => sharedBufferByteLength !== undefined && brand(sharedBufferByteLength)(v);
  const isDataView = brand(dataViewBuffer);
  const setValues = Set.prototype.values;
  const regExpToString = RegExp.prototype.toString;
  const Int8ArrayCtor = global.Int8Array, TAP = ObjectGetPrototypeOf(global.Int8Array.prototype);
  const taLength = uncurryThis(getOwnPropertyDescriptor(TAP, 'length').get);
  const symbolValueOf = Symbol.prototype.valueOf;
  const SetPrototype = Set.prototype, MapPrototype = Map.prototype;
  const AggregateErrorPrototype = typeof global.AggregateError === 'function' ? global.AggregateError.prototype : null;
  // what Vitest's printer (loupe) and its title code call that is not captured above
  const StringPrototypeCharCodeAt = uncurryThis(String.prototype.charCodeAt);
  const StringPrototypeIndexOf = uncurryThis(String.prototype.indexOf);
  const NumberPrototypeToString = uncurryThis(NumberPrototype.toString);
  const BigIntPrototypeToString = uncurryThis(BigInt.prototype.toString);
  const SymbolPrototypeToString = uncurryThis(Symbol.prototype.toString);
  const SymbolPrototypeDescription = uncurryThis(getOwnPropertyDescriptor(Symbol.prototype, 'description').get);
  const NumberParseInt = Number.parseInt, NumberParseFloat = Number.parseFloat;
  const Float64ArrayCtor = global.Float64Array, Uint32ArrayCtor = global.Uint32Array;
  const SymbolToStringTag = Symbol.toStringTag;
  const CHAI_INSPECT = Symbol.for('chai/inspect'), NODE_INSPECT = Symbol.for('nodejs.util.inspect.custom');
  const MapCtor = Map, SetCtor = Set, mapSet = Map.prototype.set, setAdd = Set.prototype.add;
  const FunctionPrototype = Function.prototype, FunctionCtor0 = Function, ArrayCtor0 = Array, ObjectCtor0 = Object;
  // the symbol and string keys each of these prototypes starts with, which quietReads compares against, and the
  // properties Object.prototype and Function.prototype's name start as
  const PROTO_SYMBOLS = [Object.getOwnPropertySymbols(Object.prototype).length,
    Object.getOwnPropertySymbols(Array.prototype).length, Object.getOwnPropertySymbols(Function.prototype).length];
  const PROTO_NAMES = [Object.getOwnPropertyNames(Object.prototype).length,
    Object.getOwnPropertyNames(Array.prototype).length, Object.getOwnPropertyNames(Function.prototype).length];
  const OBJECT_PROTO_KEYS = Object.getOwnPropertyNames(Object.prototype);
  const OBJECT_PROTO_PROPERTIES = OBJECT_PROTO_KEYS.map((k) => Object.getOwnPropertyDescriptor(Object.prototype, k));
  const FUNCTION_PROTO_NAME = Object.getOwnPropertyDescriptor(Function.prototype, 'name');
  const ObjectCreate = Object.create, DateCtor = global.Date, RegExpCtor = RegExp, ErrorPrototype = Error.prototype;
  const ErrorPrototypeToString = Error.prototype.toString;
  const Uint8ArrayPrototype = global.Uint8Array.prototype;
  const WeakMapPrototypeHas = uncurryThis(weakMapHas);

  // the library itself, made when goccia:test is first imported (Goccia.HostAPI InstallTestingAPI), which may be
  // after a script ran: it calls only what the lines above captured, so it uses the realm's own intrinsics however
  // a script changed them first
  return () => {

    // ---------------- suites and tests ----------------
    // mode: run, skip, todo or only, as registered; runMode: the mode of the current run (interpretModes)
    function newSuite(name, parent, mode) {
      return { name, parent, mode, runMode: mode, children: [], beforeAll: [], afterAll: [], beforeEach: [], afterEach: [],
        factory: null, aborted: false, walked: 0, task: null };
    }
    const root = newSuite('', null, 'run');
    let collectionError = null;
    // the suites collection aborted (abortSuite): each fails the file, and the rest of it runs
    const suiteErrors = [];
    // the host work each unit leaves (Goccia.HostAPI's work natives): rejections with no handler, queued jobs that threw
    const work = shared && shared.work;
    // a value's promise state read from its slots (console.js, n.promiseState): undefined for one that is no Promise
    const promiseState = shared && typeof shared.promiseState === 'function' ? shared.promiseState : undefined;
    const describeRejections = [];
    // the exceptions the suites' callbacks' timers threw while the callbacks waited (endCollect): none is a test's
    const collectedTimerErrors = [];
    let current = root;
    let hasOnly = false;

    function fullName(suite) {
      const parts = [];
      for (let s = suite; s && s !== root; s = s.parent) append(parts, s.name);
      ArrayPrototypeReverse(parts);
      return ArrayPrototypeJoin(parts, ' > ');
    }
    // the argument checks of Goccia.Arguments.Validator, whose failures are plain Errors
    function requireExactly(args, n, name) {
      if (args.length === n) return;
      throw new Error(n === 0 ? `${name} expects no arguments but got ${args.length}`
        : n === 1 ? `${name} expects 1 argument but got ${args.length}`
          : `${name} expects ${n} arguments but got ${args.length}`);
    }
    function requireRegistration(args, name) {
      requireExactly(args, 2, name);
      if (typeof arg(args, 0) !== 'string') throw new TypeError(`${name} expects first argument to be a string`);
      if (typeof arg(args, 1) !== 'function') throw new TypeError(`${name} expects second argument to be a function`);
    }
    function addSuite(args, name, mode) {
      requireRegistration(args, name);
      registerSuite(arg(args, 0), arg(args, 1), mode);
    }
    // a suite and what it registers: its callback (factory) is not called here but once the file's own code has run
    // (collectSuites), as Vitest 4.1.10's collector calls it
    function registerSuite(title, fn, mode) {
      if (registration !== 'open') refuseLate('suite');
      const s = newSuite(title, current, mode);
      s.factory = fn;
      pendingFactories++;
      append(current.children, { kind: 'suite', suite: s });
      if (mode === 'only') hasOnly = true;
    }
    // registration: open while the file's own code runs and while the suites are collected; once the tests run, a
    // test or suite registered then would never run, so it is refused (Vitest 4.1.10 refuses one a test or its
    // beforeEach hook registers with these messages). runTests of the module-only API opens it again when it returns
    let registration = 'open';
    let inTest = false;
    // the suites whose callback was not called yet, and how many callbacks were: a suite the work of a callback
    // registers once that callback has ended is collected by another pass (runRegistered)
    let pendingFactories = 0, factoriesCalled = 0;
    function refuseLate(kind) {
      if (registration === 'open') return;
      if (inTest) throw new Error(kind === 'test'
        ? 'Calling the test function inside another test function is not allowed. Please put it inside "describe" or "suite" so it can be properly collected.'
        : 'Calling the suite function inside test function is not allowed. It can be only called at the top level or inside another suite function.');
      throw new Error(`Calling the ${kind} function after the file's tests were collected is not allowed. It can be only called at the top level or inside a suite function.`);
    }
    // Vitest 4.1.10's collector (#3673): each suite's callback is called with test in the order the suites were
    // registered, a nested suite's once its parent's callback has finished, and a callback's promise is awaited before
    // the next is called, so what it registers after an await is still its own suite's. One suite is collected at a time,
    // so current names it across the await. A callback that returns no object is not awaited: a file whose callbacks
    // are synchronous is collected in one synchronous pass. undefined when the pass ended, else a promise of its end
    const describeTimeoutMs = shared && shared.deadline ? shared.deadline.describeTimeoutMs : 0;
    // A suite already collected is walked for one registered into it later; an aborted one is not. A suite registered
    // once its parent's callback has ended lands in the suite then being collected, which collects it, or between
    // passes in the root: the children a finished walk went through (walked) gain none, and a later pass starts after
    // them, so timers that keep registering suites cost each pass only the new ones
    function collectSuites(suite, from) {
      const c = suite.children;
      if (from < suite.walked) from = suite.walked;
      for (let i = from; i < c.length; i++) {
        if (collectionError !== null) return undefined;
        if (c[i].kind !== 'suite') continue;
        const s = c[i].suite;
        if (s.aborted || (s.factory === null && s.children.length === 0)) continue;
        const left = s.factory !== null ? collectSuite(s) : collectSuites(s, 0);
        if (left !== undefined) return (async () => { await left; return collectSuites(suite, i + 1); })();
      }
      if (collectionError === null) suite.walked = c.length;
      return undefined;
    }
    // a suite whose callback met its deadline or waits on work that never comes is aborted: its tests do not run, a suite
    // error fails the file, and the file goes on with the next suite (GocciaTestRunner --help: "Aborts the suite and
    // continues"); one that threw or rejected fails the file, and nothing of it runs (Vitest discards it whole)
    // An aborted suite's stored snapshots are kept, as a skipped test's are
    function pruneAborted(suite) {
      const kept = [];
      const c = suite.children;
      for (let i = 0; i < c.length; i++) {
        if (c[i].kind === 'suite' && c[i].suite.aborted) {
          if (snapshotNatives) snapshotNatives.preserve(fullName(c[i].suite));
          continue;
        }
        append(kept, c[i]);
        if (c[i].kind === 'suite') pruneAborted(c[i].suite);
      }
      suite.children = kept;
      // (the collection has ended: every child kept was walked)
      suite.walked = kept.length;
    }
    function abortSuite(s, why) {
      s.aborted = true;
      const name = fullName(s);
      if (shared && shared.timers) {
        // an exception a timer of its threw comes first, as a stuck test reports it
        const threw = shared.timers.takeError();
        if (threw !== null)
          append(suiteErrors, `Describe "${name}": Uncaught exception in a timer callback: ${describeRejection(threw.error)}`);
        // what its callback left on the real timers goes with it, the file's own stay, and the next suite has the
        // whole limit
        shared.timers.abandonOwn();
        shared.timers.refill();
      }
      append(suiteErrors, `Describe "${name}": ${why}`);
    }
    // the end of a suite's callback: the suite that was current comes back, and what the callback rejected belongs to
    // no test (checked when the run starts)
    // (a callback its deadline ended: its promise, rejected by the expired deadline, is no second failure)
    function endCollect(saved, mark, keep) {
      current = saved;
      // an exception a timer of the callback threw while it waited is no later suite's (an aborted one's took it)
      if (shared && shared.timers) {
        const threw = shared.timers.takeError();
        if (threw !== null) append(collectedTimerErrors, threw.error);
      }
      if (work) {
        const taken = work.take(mark);
        if (keep) append(describeRejections, taken);
      }
    }
    // promiseState's answer for a promise still pending: [0, undefined]
    function isPending(state) { return state !== undefined && state[0] === 0; }
    // the error the host throws when a run's timers spend its limit (Goccia.HostAPI TimerLimitText)
    function isTimerLimit(e) { return isHostLimit(e, 'Timer limit reached: '); }
    // whether e is an error the host makes when a limit ends what runs: its message starts with text
    function isHostLimit(e, text) {
      if (!isError(e)) return false;
      try { return typeof e.message === 'string' && StringPrototypeStartsWith(e.message, text); }
      catch { return false; }
    }
    function collectThrew(s, e) {
      if (collectionError === null) collectionError = `Describe "${fullName(s)}": ${describeThrown(e)}`;
    }
    function collectSuite(s) {
      const fn = s.factory;
      s.factory = null;
      pendingFactories--;
      factoriesCalled++;
      const saved = current;
      current = s;
      const mark = work ? work.mark() : 0;
      if (shared && shared.timers) shared.timers.begin();
      let r, timedOut = false;
      try {
        // --describe-timeout: the callback (the suite's registration) under a deadline of its own, the work left
        // pending run inside it. The timer limit that work meets aborts the suite while the callback's promise still
        // waits on it, as without the option; a callback that waits on nothing, or no longer, goes on as without it
        if (describeTimeoutMs > 0) {
          const outer = shared.timers ? shared.timers.running() : null;
          let returned = false, value;
          const d = shared.deadline.callWithin(() => { value = fn(test); returned = true; return value; }, describeTimeoutMs);
          if (d[0] === 'timeout') {
            timedOut = true;
            if (shared.timers) shared.timers.interrupted(outer);
            abortSuite(s, `describe timed out after ${describeTimeoutMs}ms`);
          } else if (d[0] === 'threw') {
            if (!returned || !isTimerLimit(d[1])) collectThrew(s, d[1]);
            else if (promiseState !== undefined && isPending(promiseState(value))) abortSuite(s, describeThrown(d[1]));
            else r = value;
          } else r = d[1];
        } else r = fn(test);
      } catch (e) { collectThrew(s, e); }
      if (r === null || (typeof r !== 'object' && typeof r !== 'function') || s.aborted || collectionError !== null) {
        // Vitest awaits what a callback returns even when it is no promise: the jobs the callback queued run while its
        // suite is still current, for one turn. A callback that queued none is collected in the same synchronous pass
        if (!s.aborted && collectionError === null && work && work.pendingJobs() > 0)
          return (async () => {
            await undefined;
            endCollect(saved, mark, true);
            return s.aborted || collectionError !== null ? undefined : collectSuites(s, 0);
          })();
        // (no timer ran while a synchronous callback did, outside --describe-timeout, so none threw)
        if (describeTimeoutMs === 0 && (!work || work.mark() === mark)) current = saved;
        else endCollect(saved, mark, !timedOut);
        return s.aborted || collectionError !== null || s.children.length === 0 ? undefined : collectSuites(s, 0);
      }
      return (async () => {
        stuckTest = false;
        try { await untilStalled(r); } catch (e) { collectThrew(s, e); }
        if (stuckTest) {
          stuckTest = false;
          abortSuite(s, stuckReason !== undefined ? describeThrown(stuckReason) : 'describe did not finish: it waits on work that never comes');
          stuckReason = undefined;
        }
        endCollect(saved, mark, true);
        if (s.aborted || collectionError !== null) return undefined;
        return collectSuites(s, 0);
      })();
    }
    function addTest(args, name, mode) {
      requireRegistration(args, name);
      if (registration !== 'open') refuseLate('test');
      append(current.children, { kind: 'test', name: arg(args, 0), fn: arg(args, 1), mode, runMode: mode, suite: current });
      if (mode === 'only') hasOnly = true;
    }

    // ---------------- Vitest's printer (loupe) ----------------
    // loupe 3, the printer Vitest 4.1.10 writes a test.each title with and chai writes a matcher's message with
    // (objDisplay), ported line for line: what it reads of a value (each getter, each Proxy trap, a custom inspect
    // method) it reads here in the same order, and it stops at the same place when its text passes truncateAt. An
    // asymmetric matcher prints as Vitest's prints itself to loupe (matcherLoupe)
    const LOUPE_TRUNCATOR = '\u2026';
    // pretty-format's error for what a plugin, such as the one that prints an asymmetric matcher, throws
    class PrettyFormatPluginError extends Error {
      constructor(message, stack) {
        super(message);
        this.stack = stack;
        this.name = 'PrettyFormatPluginError';
      }
    }
    function loupeTruncate(string, length) {
      string = StringCtor(string);
      const tailLength = LOUPE_TRUNCATOR.length, stringLength = string.length;
      if (tailLength > length && stringLength > tailLength) return LOUPE_TRUNCATOR;
      if (stringLength > length && stringLength > tailLength) {
        let end = length - tailLength;
        if (end > 0) {
          const c = StringPrototypeCharCodeAt(string, end - 1);
          if (c >= 0xd800 && c <= 0xdbff) end = end - 1;
        }
        return StringPrototypeSlice(string, 0, end) + LOUPE_TRUNCATOR;
      }
      return string;
    }
    function loupeList(list, options, inspectItem, separator = ', ') {
      const size = list.length;
      if (size === 0) return '';
      const originalLength = options.truncate;
      let output = '', peek = '', truncated = '';
      for (let i = 0; i < size; i += 1) {
        const last = i + 1 === list.length, secondToLast = i + 2 === list.length;
        truncated = LOUPE_TRUNCATOR + '(' + (list.length - i) + ')';
        const value = list[i];
        options.truncate = originalLength - output.length - (last ? 0 : separator.length);
        const string = peek || inspectItem(value, options) + (last ? '' : separator);
        const nextLength = output.length + string.length;
        const truncatedLength = nextLength + truncated.length;
        if (last && nextLength > originalLength && output.length + truncated.length <= originalLength) break;
        if (!last && !secondToLast && truncatedLength > originalLength) break;
        peek = last ? '' : inspectItem(list[i + 1], options) + (secondToLast ? '' : separator);
        if (!last && secondToLast && truncatedLength > originalLength && nextLength + peek.length > originalLength) break;
        output += string;
        if (!last && !secondToLast && nextLength + peek.length >= originalLength) {
          truncated = LOUPE_TRUNCATOR + '(' + (list.length - i - 1) + ')';
          break;
        }
        truncated = '';
      }
      return output + truncated;
    }
    function loupeKey(key) {
      if (RegExpPrototypeExec(/^[a-zA-Z_][a-zA-Z_0-9]*$/, key) !== null) return key;
      let s = JSON.stringify(key);
      s = replaceMatches(s, /'/g, () => "\\'");
      s = replaceMatches(s, /\\"/g, () => '"');
      return replaceMatches(s, /(^"|"$)/g, () => "'");
    }
    function loupeProperty(entry, options) {
      let key = entry[0];
      options.truncate -= 2;
      if (typeof key === 'string') key = loupeKey(key);
      else if (typeof key !== 'number') key = '[' + loupe(key, options) + ']';
      options.truncate -= key.length;
      return key + ': ' + loupe(entry[1], options);
    }
    // [key, object[key]] for each key, read in order
    function loupeEntries(object, keys) {
      const r = [];
      for (let i = 0; i < keys.length; i++) append(r, [keys[i], object[keys[i]]]);
      return r;
    }
    function loupeNonIndexKeys(array) {
      const all = keysOf(array), r = [];
      for (let i = array.length; i < all.length; i++) append(r, all[i]);
      return r;
    }
    function loupeArray(array, options) {
      const nonIndex = loupeNonIndexKeys(array);
      if (!array.length && !nonIndex.length) return '[]';
      options.truncate -= 4;
      const listContents = loupeList(array, options, loupe);
      options.truncate -= listContents.length;
      const propertyContents = nonIndex.length ? loupeList(loupeEntries(array, nonIndex), options, loupeProperty) : '';
      return '[ ' + listContents + (propertyContents ? ', ' + propertyContents : '') + ' ]';
    }
    function loupeTypedArray(array, options) {
      const tag = array[SymbolToStringTag];
      const name = tag ? tag : array.constructor.name;
      options.truncate -= name.length + 4;
      const nonIndex = loupeNonIndexKeys(array);
      if (!array.length && !nonIndex.length) return name + '[]';
      let output = '';
      for (let i = 0; i < array.length; i++) {
        const string = loupeTruncate(array[i], options.truncate) + (i === array.length - 1 ? '' : ', ');
        options.truncate -= string.length;
        if (array[i] !== array.length && options.truncate <= 3) {
          output += LOUPE_TRUNCATOR + '(' + (array.length - array[i] + 1) + ')';
          break;
        }
        output += string;
      }
      const propertyContents = nonIndex.length ? loupeList(loupeEntries(array, nonIndex), options, loupeProperty) : '';
      return name + '[ ' + output + (propertyContents ? ', ' + propertyContents : '') + ' ]';
    }
    function loupeDate(date, options) {
      const text = date.toJSON();
      if (text === null) return 'Invalid Date';
      const split = StringPrototypeSplit(text, 'T');
      return split[0] + 'T' + loupeTruncate(split[1], options.truncate - split[0].length - 1);
    }
    // loupe's inspectFunction: the function's Symbol.toStringTag, or Function, and its name
    function loupeFunction(func, options) {
      const functionType = func[SymbolToStringTag] || 'Function';
      const name = func.name;
      if (!name) return `[${functionType}]`;
      return `[${functionType} ${loupeTruncate(name, options.truncate - 11)}]`;
    }
    function loupeMapEntry(entry, options) {
      options.truncate -= 4;
      const key = loupe(entry[0], options);
      options.truncate -= key.length;
      return key + ' => ' + loupe(entry[1], options);
    }
    function loupeMap(map, options) {
      if ((plainCollection(map) ? sizeOf(map) : map.size) === 0) return 'Map{}';
      options.truncate -= 7;
      const entries = [];
      apply(mapForEach, map, [(value, key) => { append(entries, [key, value]); }]);
      return 'Map{ ' + loupeList(entries, options, loupeMapEntry) + ' }';
    }
    function loupeNumber(number, options) {
      if (NumberIsNaN(number)) return 'NaN';
      if (number === Infinity) return 'Infinity';
      if (number === -Infinity) return '-Infinity';
      if (number === 0) return 1 / number === Infinity ? '+0' : '-0';
      return loupeTruncate(NumberPrototypeToString(number), options.truncate);
    }
    function loupeBigInt(number, options) {
      const nums = loupeTruncate(BigIntPrototypeToString(number), options.truncate - 1);
      return nums !== LOUPE_TRUNCATOR ? nums + 'n' : nums;
    }
    function loupeRegExp(value, options) {
      const flags = StringPrototypeSplit(value.toString(), '/')[2];
      return '/' + loupeTruncate(value.source, options.truncate - (2 + flags.length)) + '/' + flags;
    }
    function loupeSet(set, options) {
      if ((plainCollection(set) ? sizeOf(set) : set.size) === 0) return 'Set{}';
      options.truncate -= 7;
      const values = [];
      apply(setForEach, set, [(value) => { append(values, value); }]);
      return 'Set{ ' + loupeList(values, options, loupe) + ' }';
    }
    const LOUPE_ESCAPE_CHARS = /['\u0000-\u001f\u007f-\u009f\u00ad\u0600-\u0604\u070f\u17b4\u17b5\u200c-\u200f\u2028-\u202f\u2060-\u206f\ufeff\ufff0-\uffff]/g;
    const LOUPE_ESCAPES = { __proto__: null, '\b': '\\b', '\t': '\\t', '\n': '\\n', '\f': '\\f', '\r': '\\r', "'": "\\'", '\\': '\\\\' };
    function loupeString(string, options) {
      const escaped = replaceMatches(string, LOUPE_ESCAPE_CHARS, (m) => LOUPE_ESCAPES[m[0]] ||
        '\\u' + StringPrototypeSlice('0000' + NumberPrototypeToString(StringPrototypeCharCodeAt(m[0], 0), 16), -4));
      return "'" + loupeTruncate(escaped, options.truncate - 2) + "'";
    }
    function loupeSymbol(value) {
      const d = SymbolPrototypeDescription(value);
      return d ? 'Symbol(' + d + ')' : 'Symbol()';
    }
    function loupeObject(object, options) {
      const properties = ObjectGetOwnPropertyNames(object);
      const symbols = getOwnPropertySymbols(object);
      if (properties.length === 0 && symbols.length === 0) return '{}';
      options.truncate -= 4;
      if (ArrayPrototypeIncludes(options.seen, object)) return '[Circular]';
      append(options.seen, object);
      const propertyContents = loupeList(loupeEntries(object, properties), options, loupeProperty);
      const symbolContents = loupeList(loupeEntries(object, symbols), options, loupeProperty);
      options.seen.length -= 1;
      return '{ ' + propertyContents + (propertyContents && symbolContents ? ', ' : '') + symbolContents + ' }';
    }
    function loupeClass(value, options) {
      let name = '';
      if (SymbolToStringTag in value) name = value[SymbolToStringTag];
      name = name || value.constructor.name;
      if (!name || name === '_class') name = '<Anonymous Class>';
      options.truncate -= name.length;
      return name + loupeObject(value, options);
    }
    function loupeArguments(args, options) {
      if (args.length === 0) return 'Arguments[]';
      options.truncate -= 13;
      return 'Arguments[ ' + loupeList(args, options, loupe) + ' ]';
    }
    const LOUPE_ERROR_KEYS = ['stack', 'line', 'column', 'name', 'message', 'fileName', 'lineNumber', 'columnNumber',
      'number', 'description', 'cause'];
    function loupeError(error, options) {
      let properties = filterList(ObjectGetOwnPropertyNames(error), (k) => !ArrayPrototypeIncludes(LOUPE_ERROR_KEYS, k));
      const name = error.name;
      options.truncate -= name.length;
      let message = '';
      if (typeof error.message === 'string') message = loupeTruncate(error.message, options.truncate);
      else properties = concatLists(['message'], properties);
      message = message ? ': ' + message : '';
      options.truncate -= message.length + 5;
      if (ArrayPrototypeIncludes(options.seen, error)) return '[Circular]';
      append(options.seen, error);
      const propertyContents = loupeList(loupeEntries(error, properties), options, loupeProperty);
      return name + message + (propertyContents ? ' { ' + propertyContents + ' }' : '');
    }
    const LOUPE_BASE = {
      __proto__: null,
      undefined: () => 'undefined', null: () => 'null', boolean: (v) => StringCtor(v), Boolean: (v) => StringCtor(v),
      number: loupeNumber, Number: loupeNumber, bigint: loupeBigInt, BigInt: loupeBigInt, string: loupeString,
      String: loupeString, function: loupeFunction, Function: loupeFunction, symbol: loupeSymbol, Symbol: loupeSymbol,
      Array: loupeArray, Date: loupeDate, Map: loupeMap, Set: loupeSet, RegExp: loupeRegExp,
      Promise: () => 'Promise{\u2026}', WeakSet: () => 'WeakSet{\u2026}', WeakMap: () => 'WeakMap{\u2026}',
      Arguments: loupeArguments, Int8Array: loupeTypedArray, Uint8Array: loupeTypedArray,
      Uint8ClampedArray: loupeTypedArray, Int16Array: loupeTypedArray, Uint16Array: loupeTypedArray,
      Int32Array: loupeTypedArray, Uint32Array: loupeTypedArray, Float32Array: loupeTypedArray,
      Float64Array: loupeTypedArray, Generator: () => '', DataView: () => '', ArrayBuffer: () => '', Error: loupeError,
    };
    // loupe's options for one call: it makes them afresh from the ones it is passed, sharing only seen
    const loupeOptions = (o) => ({ __proto__: null, depth: o.depth, truncate: o.truncate, seen: o.seen });
    function loupe(value, given) {
      const options = loupeOptions(given);
      let type = value === null ? 'null' : typeof value;
      if (type === 'object') type = StringPrototypeSlice(ObjectPrototypeToString(value), 8, -1);
      const base = LOUPE_BASE[type];
      if (base !== undefined) return base(value, options);
      if (value) {
        let output = '';
        // Vitest's matchers print themselves through chai's inspect hook, which a script does not reach here
        if (isAsym(value)) output = matcherLoupe(value, options);
        else if (CHAI_INSPECT in value && typeof value[CHAI_INSPECT] === 'function') output = value[CHAI_INSPECT](options);
        else if (NODE_INSPECT in value && typeof value[NODE_INSPECT] === 'function')
          output = value[NODE_INSPECT](options.depth, options, (v, o) => loupe(v, loupeOptionsFrom(o)));
        else if ('inspect' in value && typeof value.inspect === 'function') output = value.inspect(options.depth, options);
        // (loupe's constructorMap, which nothing fills, looked up by the value's constructor)
        else if ('constructor' in value) value.constructor;
        if (output) return typeof output === 'string' ? output : loupe(output, options);
      }
      const proto = value ? ObjectGetPrototypeOf(value) : false;
      if (proto === ObjectPrototype || proto === null) return loupeObject(value, options);
      if ('constructor' in value) {
        if (value.constructor !== ObjectCtor) return loupeClass(value, options);
        return loupeObject(value, options);
      }
      if (value === ObjectCtor(value)) return loupeObject(value, options);
      return StringCtor(value);
    }
    // options a script's inspect hook passes back, read as loupe's normaliseOptions reads them
    function loupeOptionsFrom(o) {
      const given = o === undefined || o === null ? {} : o;
      const depth = given.depth, truncate = given.truncate, seen = given.seen;
      return { depth: depth === undefined ? 2 : NumberCtor(depth), truncate: truncate === undefined ? Infinity : NumberCtor(truncate),
        seen: seen === undefined ? [] : seen };
    }
    // Vitest's AsymmetricMatcher[Symbol.for('chai/inspect')]: pretty-format's min form to the loupe depth, or the
    // matcher's name and {…} when that is longer than the room left. pretty-format's plugin prints a toBeOneOf by its
    // toAsymmetricMatcher, which a snapshot here does not (formatAsymmetric): what that throws comes out as a
    // PrettyFormatPluginError, once stringify has tried again
    function matcherLoupe(m, options) {
      const spec = specOf(m);
      let result;
      if (spec.kind === 'toBeOneOf') {
        try { result = spec.asymmetric(); } catch {
          try { result = spec.asymmetric(); } catch (error) { throw new PrettyFormatPluginError(error.message, error.stack); }
        }
      } else result = toLF(vitestStringify(m, options.depth, { ...MESSAGE_SETTINGS, messages: false }));
      return result.length <= options.truncate ? result : specOf(m).text() + '{\u2026}';
    }
    // loupe's text of a value with no limit, or cut to truncateAt characters
    const loupeText = (value, truncateAt) => loupe(value, { depth: 2, truncate: truncateAt, seen: [] });
    // chai's and Vitest's objDisplay: loupe's text cut to 40 characters, a function, array or plain object that does
    // not fit by a short form
    function objDisplay(obj) {
      const str = loupeText(obj, 40), type = ObjectPrototypeToString(obj);
      if (str.length < 40) return str;
      if (type === '[object Function]')
        return !obj.name || obj.name === '' ? '[Function]' : '[Function: ' + obj.name + ']';
      if (type === '[object Array]') return '[ Array(' + obj.length + ') ]';
      if (type === '[object Object]') {
        const keys = keysOf(obj);
        return '{ Object (' + (keys.length > 2 ? keys[0] + ', ' + keys[1] + ', ...' : ArrayPrototypeJoin(keys, ', ')) + ') }';
      }
      return str;
    }

    // ---------------- test.each titles ----------------
    // Vitest 4.1.10's formatTitle (@vitest/runner) with the format and objDisplay it calls (@vitest/utils/display),
    // ported line for line, so a title reads what Vitest's reads and is the same text: each placeholder takes the next
    // value while there are as many % signs as values taken, %s calls a value's own toString, %o and %O print it by
    // loupe, $name and $a.b by objDisplay, and an error any of them throws ends the registration, as in Vitest
    function isNegativeNaN(v) {
      if (!NumberIsNaN(v)) return false;
      const f64 = new Float64ArrayCtor(1);
      f64[0] = v;
      return new Uint32ArrayCtor(f64.buffer)[1] >>> 31 === 1;
    }
    // a.b or a[3].b, each step read as new Object(step)[key]; undefined at any step gives defaultValue
    function objectAttr(source, path, defaultValue) {
      const paths = StringPrototypeSplit(replaceMatches(path, /\[(\d+)\]/g, (m) => '.' + m[1]), '.');
      let result = source;
      for (let i = 0; i < paths.length; i++) {
        result = new ObjectCtor(result)[paths[i]];
        if (result === undefined) return defaultValue;
      }
      return result;
    }
    // Vitest's format(placeholder, value): the placeholder's text, and after it the value when the placeholder (%%)
    // takes none, as format writes the arguments left over
    function formatPlaceholder(x, value) {
      let out;
      switch (x) {
        case '%%': out = '%'; break;
        case '%s':
          if (typeof value === 'bigint') out = BigIntPrototypeToString(value) + 'n';
          else if (typeof value === 'number' && value === 0 && 1 / value < 0) out = '-0';
          else if (typeof value === 'object' && value !== null) {
            if (typeof value.toString === 'function' && value.toString !== objectToString) out = `${value.toString()}`;
            else out = loupeText(value, Infinity);
          } else out = StringCtor(value);
          break;
        case '%d':
          if (typeof value === 'bigint') out = BigIntPrototypeToString(value) + 'n';
          else if (typeof value === 'symbol') out = 'NaN';
          else out = NumberPrototypeToString(NumberCtor(value));
          break;
        case '%i':
          out = typeof value === 'bigint' ? BigIntPrototypeToString(value) + 'n'
            : NumberPrototypeToString(NumberParseInt(StringCtor(value)));
          break;
        case '%f': out = NumberPrototypeToString(NumberParseFloat(StringCtor(value))); break;
        case '%o': case '%O': out = loupeText(value, Infinity); break;
        case '%c': out = ''; break;
        default:
          try { out = JSON.stringify(value); } catch (err) {
            const m = err.message;
            if (StringPrototypeIncludes(m, 'circular structure') || StringPrototypeIncludes(m, 'cyclic structures') ||
              StringPrototypeIncludes(m, 'cyclic object')) out = '[Circular]';
            else throw err;
          }
      }
      if (x === '%%') out += ' ' + (value === null || typeof value !== 'object'
        ? (typeof value === 'symbol' ? SymbolPrototypeToString(value) : `${value}`) : loupeText(value, Infinity));
      return out;
    }
    const isTitleObject = (v) => v != null && typeof v === 'object' && !isArray(v);
    function formatTitle(template, items, idx) {
      if (StringPrototypeIncludes(template, '%#') || StringPrototypeIncludes(template, '%$')) {
        template = replaceMatches(template, /%%/g, () => '__vitest_escaped_%__');
        template = replaceMatches(template, /%#/g, () => '' + idx);
        template = replaceMatches(template, /%\$/g, () => '' + (idx + 1));
        template = replaceMatches(template, /__vitest_escaped_%__/g, () => '%%');
      }
      const count = StringPrototypeSplit(template, '%').length - 1;
      if (StringPrototypeIncludes(template, '%f')) {
        // the i-th %f takes a minus sign when the i-th value is -0 or a negative NaN
        let placeholders = 0;
        replaceMatches(template, /%f/g, () => { placeholders++; return ''; });
        for (let i = 0; i < placeholders; i++) {
          if (isNegativeNaN(arg(items, i)) || ObjectIs(arg(items, i), -0)) {
            let occurrence = 0;
            template = replaceMatches(template, /%f/g, (m) => (++occurrence === i + 1 ? '-%f' : m[0]));
          }
        }
      }
      const isObjectItem = isTitleObject(arg(items, 0));
      const formatAttribute = (s) => replaceMatches(s, /\$([$\w.]+)/g, (m) => {
        const key = m[1], isArrayKey = RegExpPrototypeExec(/^\d+$/, key) !== null;
        if (!isObjectItem && !isArrayKey) return '$' + key;
        const arrayElement = isArrayKey ? objectAttr(items, key) : undefined;
        return objDisplay(isObjectItem ? objectAttr(arg(items, 0), key, arrayElement) : arrayElement);
      });
      let output = '', i = 0, last = 0, m;
      const re = /%[sdjifoOc%]/g;
      while ((m = RegExpPrototypeExec(re, template)) !== null) {
        if (last < m.index) output += formatAttribute(StringPrototypeSlice(template, last, m.index));
        output += i < count ? formatPlaceholder(m[0], arg(items, i++)) : m[0];
        last = m.index + m[0].length;
      }
      if (last < template.length) output += formatAttribute(StringPrototypeSlice(template, last));
      return output;
    }
    // ---------------- test.each and test.for tables ----------------
    // Vitest 4.1.10's formatTemplateString (@vitest/runner): the names are the first line of the template's text,
    // trimmed and with every space taken out, split at |; each full set of values after them is a row, an object with
    // those names, and values that fill no whole row are dropped
    function templateRows(strings, values) {
      const text = replaceMatches(StringPrototypeTrim(ArrayPrototypeJoin(strings, '')), / /g, () => '');
      const header = StringPrototypeSplit(StringPrototypeSplit(text, '\n')[0], '|');
      const rows = [];
      const count = (values.length - values.length % header.length) / header.length;
      for (let i = 0; i < count; i++) {
        const row = {};
        for (let j = 0; j < header.length; j++) put(row, header[j], values[i * header.length + j]);
        append(rows, row);
      }
      return rows;
    }
    // the table of .each or .for, as Vitest's takes it: an array followed by values (a tagged template's strings and
    // expressions, or any array given more arguments) is a template, read now (templateRows); any other first argument
    // is the table itself, read when a test or suite is registered from it (tableCall)
    function eachTable(args) {
      const cases = arg(args, 0);
      if (!isArray(cases) || args.length < 2) return cases;
      const values = [];
      for (let i = 1; i < args.length; i++) append(values, args[i]);
      return templateRows(cases, values);
    }
    // cases.every(fn) or cases.forEach(fn), the table's own method, as Vitest calls it: a hole is no row, and a table
    // that is no array is read through the every and forEach it has, or fails
    function tableCall(cases, method, name, fn) {
      const f = cases === null || cases === undefined ? undefined : cases[method];
      if (typeof f !== 'function') throw new TypeError(`${name} expects a table array`);
      return apply(f, cases, [fn]);
    }
    // a registration of .each or .for: a title and a function, or for a .todo form a title and an optional function
    function requireTableRegistration(regArgs, name, todo) {
      if (!todo) return requireRegistration(regArgs, name);
      if (regArgs.length < 1 || regArgs.length > 2) requireExactly(regArgs, 2, name);
      if (typeof arg(regArgs, 0) !== 'string') throw new TypeError(`${name} expects first argument to be a string`);
    }
    // test.each and describe.each, as Vitest 4.1.10's: when every row of the table is an array each row is spread into
    // the arguments, and otherwise every row, an array included, is passed whole; either way the title is filled from
    // the row's items (an array's elements, any other row as the only item). todo: a .todo form, whose function is
    // optional (test.todo keeps one it never calls, describe.todo calls it). register(title, fn) adds the test or suite
    function makeEach(name, register, todo) {
      return (...eachArgs) => {
        const cases = eachTable(eachArgs);
        return (...regArgs) => {
          requireTableRegistration(regArgs, name, todo);
          const title = arg(regArgs, 0), fn = arg(regArgs, 1);
          const arrayOnly = tableCall(cases, 'every', name, isArray);
          tableCall(cases, 'forEach', name, (row, index) => {
            const items = isArray(row) ? row : [row];
            register(formatTitle(title, items, index), todo && typeof fn !== 'function' ? undefined
              : arrayOnly ? () => apply(fn, undefined, items) : () => apply(fn, undefined, [row]));
          });
        };
      };
    }
    // test.for and describe.for, as Vitest 4.1.10's: each case is passed whole as the one argument, an array row
    // included, and its title is filled from the case's items as test.each's is (an array's elements, any other value
    // as the only item, null and undefined as none). kind: 'test', whose function gets the test's context as its second
    // argument (newContext), 'suite', or 'todo' (test.todo.for and describe.todo.for), whose function is optional, as
    // test.each's todo forms take it. register(title, fn) adds the test or suite
    function makeFor(name, register, kind) {
      return (...forArgs) => {
        const cases = eachTable(forArgs);
        return (...regArgs) => {
          requireTableRegistration(regArgs, name, kind === 'todo');
          const title = arg(regArgs, 0), fn = arg(regArgs, 1);
          tableCall(cases, 'forEach', name, (item, index) => {
            const items = item === null || item === undefined ? [] : isArray(item) ? item : [item];
            register(formatTitle(title, items, index), kind === 'todo' && typeof fn !== 'function' ? undefined
              : kind === 'test' ? (context) => apply(fn, undefined, [item, context]) : () => apply(fn, undefined, [item]));
          });
        };
      };
    }
    // context.skip's error, as Vitest 4.1.10's PendingError: it ends what threw it, and the test that it ends is skipped
    class PendingError extends Error {
      constructor(note) {
        super('test is skipped; abort execution');
        put(this, 'code', 'VITEST_PENDING');
        put(this, 'note', note);
        work.markNoFailure(this);
      }
    }
    // wherever it ends up, the host reports it nowhere: Vitest 4.1.10 drops one that a timer, a job or an unhandled
    // rejection left
    const isPendingError = (e) => work.isNoFailure(e);
    // a suite as a hook's second argument and task.suite show it: what of Vitest's suite this library has
    function suiteTask(suite) {
      if (suite.task === null) {
        const parent = suite.parent === null || suite.parent === root ? undefined : suiteTask(suite.parent);
        suite.task = { type: 'suite', name: suite.name, fullTestName: fullName(suite), suite: parent, mode: 'run', meta: {} };
      }
      return suite.task;
    }
    // what a test threw as task.result.errors lists it: each error of an array or an AggregateError, and an Error with
    // its text for a value that is no object, as in Vitest 4.1.10 (failTask)
    function errorsOf(thrown) {
      const out = [];
      try {
        const list = isArray(thrown) ? thrown : [thrown];
        for (let i = 0; i < list.length; i++) {
          const e = list[i];
          const inner = AggregateErrorPrototype !== null && hasPrototype(e, AggregateErrorPrototype) ? e.errors : undefined;
          if (isArray(inner)) for (let j = 0; j < inner.length; j++) append(out, inner[j]); else append(out, e);
        }
      } catch { return [thrown]; }
      return mapList(out, (e) => isObject(e) ? e : new Error(String(e)));
    }
    function refuseTestHook(name) { return () => { throw new Error(`Cannot call "${name}" inside a test hook.`); }; }
    // object[name] = value, whatever a test made of its context or its task (a frozen object keeps what it has)
    function setMember(object, name, value) {
      ReflectDefineProperty(object, name, { __proto__: null, value, writable: true, enumerable: true, configurable: true });
    }
    // a test's context: what of Vitest 4.1.10's this library has (docs/testing-context.md). It is a function,
    // as Vitest's, so that a test written for a done callback fails with a message that says so. run: the test as it
    // runs, with its onTestFinished and onTestFailed callbacks and whether it is skipped
    function newContext(item, run, fullTestName) {
      const context = () => { throw new Error('done() callback is deprecated, use promise instead'); };
      put(context, 'task', { type: 'test', name: item.name, fullTestName, suite: item.suite === root ? undefined : suiteTask(item.suite),
        mode: 'run', meta: {}, result: { state: 'run' } });
      put(context, 'skip', (condition, note) => {
        if (condition === false) return undefined;
        run.pending = true;
        throw new PendingError(typeof condition === 'string' ? condition : note);
      });
      run.takesFailed = (...args) => { addTestHook(run.failed, args, 'onTestFailed'); };
      run.takesFinished = (...args) => { addTestHook(run.finished, args, 'onTestFinished'); };
      put(context, 'onTestFailed', run.takesFailed);
      put(context, 'onTestFinished', run.takesFinished);
      ObjectDefineProperty(context, 'expect', { __proto__: null, value: expect, writable: true, configurable: true });
      return context;
    }

    function describe(...args) { addSuite(args, 'describe', 'run'); }
    put(describe, 'skip', (...args) => addSuite(args, 'describe.skip', 'skip'));
    put(describe, 'only', (...args) => addSuite(args, 'describe.only', 'only'));
    // describe.todo(name, fn): fn is called while the file is collected, as any describe's, and what it registers is
    // todo (Vitest 4.1.10's collector). It also takes (name, fn, timeout) and (name, options, fn), and names a function
    // by its name, as Vitest's formatName does; without a function the suite is an empty todo suite. (Two functions,
    // which Vitest refuses, are taken as a function and the one it calls; describe.todo.each takes no options)
    put(describe, 'todo', (...args) => {
      const name = arg(args, 0), second = arg(args, 1), third = arg(args, 2);
      const fn = typeof second === 'function' ? second : typeof third === 'function' ? third : undefined;
      const title = typeof name === 'string' ? name
        : typeof name === 'function' ? name.name || '<anonymous>' : String(name);
      if (fn === undefined) {
        refuseLate('suite');
        append(current.children, { kind: 'suite', suite: newSuite(title, current, 'todo') });
      }
      else registerSuite(title, fn, 'todo');
    });
    put(describe, 'skipIf', (...args) => {
      requireExactly(args, 1, 'describe.skipIf');
      return arg(args, 0) ? describe.skip : describe;
    });
    put(describe, 'runIf', (...args) => {
      requireExactly(args, 1, 'describe.runIf');
      return arg(args, 0) ? describe : describe.skip;
    });
    put(describe, 'each', makeEach('describe.each', (title, fn) => describe(title, fn)));
    put(describe.skip, 'each', makeEach('describe.each', (title, fn) => describe.skip(title, fn)));
    put(describe.only, 'each', makeEach('describe.each', (title, fn) => describe.only(title, fn)));
    put(describe.todo, 'each', makeEach('describe.each', (title, fn) => describe.todo(title, fn), true));
    put(describe, 'for', makeFor('describe.for', (title, fn) => describe(title, fn), 'suite'));
    put(describe.skip, 'for', makeFor('describe.for', (title, fn) => describe.skip(title, fn), 'suite'));
    put(describe.only, 'for', makeFor('describe.for', (title, fn) => describe.only(title, fn), 'suite'));
    put(describe.todo, 'for', makeFor('describe.for', (title, fn) => describe.todo(title, fn), 'todo'));

    function test(...args) { addTest(args, 'test', 'run'); }
    put(test, 'skip', (...args) => addTest(args, 'test.skip', 'skip'));
    put(test, 'only', (...args) => addTest(args, 'test.only', 'only'));
    // test.todo(name, fn): a function given is kept by Vitest 4.1.10 and never called
    put(test, 'todo', (...args) => {
      if (args.length < 1 || args.length > 2) requireExactly(args, args.length < 1 ? 1 : 2, 'test.todo');
      if (typeof arg(args, 0) !== 'string') throw new TypeError('test.todo expects first argument to be a string');
      refuseLate('test');
      append(current.children, { kind: 'test', name: arg(args, 0), fn: null, mode: 'todo', runMode: 'todo', suite: current });
    });
    put(test, 'skipIf', (...args) => { requireExactly(args, 1, 'test.skipIf'); return arg(args, 0) ? test.skip : test; });
    put(test, 'runIf', (...args) => { requireExactly(args, 1, 'test.runIf'); return arg(args, 0) ? test : test.skip; });
    put(test, 'each', makeEach('test.each', (title, fn) => test(title, fn)));
    put(test.skip, 'each', makeEach('test.each', (title, fn) => test.skip(title, fn)));
    put(test.only, 'each', makeEach('test.each', (title, fn) => test.only(title, fn)));
    put(test.todo, 'each', makeEach('test.each', (title) => test.todo(title), true));
    put(test, 'for', makeFor('test.for', (title, fn) => test(title, fn), 'test'));
    put(test.skip, 'for', makeFor('test.for', (title, fn) => test.skip(title, fn), 'test'));
    put(test.only, 'for', makeFor('test.for', (title, fn) => test.only(title, fn), 'test'));
    put(test.todo, 'for', makeFor('test.for', (title) => test.todo(title), 'todo'));

    // a hook is any callable, a callable Proxy included; one registered once the tests run (in a test or another hook)
    // is never called, as in Vitest 4.1.10
    function hook(kind) {
      return (...args) => {
        requireExactly(args, 1, kind);
        if (typeof arg(args, 0) !== 'function') throw new TypeError(`${kind} expects a function argument`);
        if (registration === 'open') append(current[kind], arg(args, 0));
      };
    }
    const beforeAll = hook('beforeAll'), afterAll = hook('afterAll');
    const beforeEach = hook('beforeEach'), afterEach = hook('afterEach');
    // the running test's record (newContext's run); null outside a test
    let runningTest = null;
    // list: null once the callbacks have run, when another is taken and never called, as in Vitest
    function addTestHook(list, args, name) {
      requireExactly(args, 1, name);
      if (typeof arg(args, 0) !== 'function') throw new TypeError(`${name} expects a function argument`);
      if (list !== null) append(list, arg(args, 0));
    }
    function testHook(name, kind) {
      return (...args) => {
        if (runningTest === null) throw new Error(`Hook ${name}() can only be called inside a test`);
        addTestHook(runningTest[kind], args, name);
      };
    }
    const onTestFinished = testHook('onTestFinished', 'finished'), onTestFailed = testHook('onTestFailed', 'failed');

    // ---------------- display ----------------
    // Goccia.Values.Formatting's display form: strings bare at the top level, quoted when nested, an error at any
    // depth by its name and message and what else the equality compares of it (console.js, displayError), and an
    // asymmetric matcher by the text show prints for it on its own, at any depth the display prints an object at
    // (beyond that depth, as [Object]). matcherName is the namer show hands the display for that: a matcher's text,
    // or undefined for any other object. console.js calls it for each object it meets, so it is a single call, which
    // AsymmetricMatcher's static block makes
    let matcherName;
    function showData(v) {
      const outer = printingData;
      printingData = true;
      try { return show(v); } finally { printingData = outer; }
    }
    // a value printed through console.js's display. When printing it throws, the message it was for is never made,
    // so its memo of matcher texts ends there and a later message in the test prints each sample afresh
    function displayed(v, seen) {
      try {
        return shared.display(v, seen, matcherName);
      } catch (e) {
        endMessage();
        throw e;
      }
    }
    function show(v) {
      if (shared && shared.display) return displayed(v, undefined);
      try { return String(v); } catch { return typeof v; }
    }
    // a failed toEqual or toStrictEqual. Its two sides can print alike although the equality told them apart: it
    // compares which own enumerable keys an error has, and show leaves a string name or message among them to the
    // heading. Only then, when a side holds such an error, each side is printed again with those listed (console.js,
    // displayFull). That reads the values a second time, so when it raises (a getter that throws on its second
    // read) the first texts stand. Texts that are still alike, as an array's named or symbol keys and an error's
    // inherited cause are not printed, get a note that the difference is not printed
    function unequal(a, e, n, relation) {
      const seen = { hidden: 0 };
      const side = (v) => (isAsym(v) || !shared || !shared.display ? show(v) : displayed(v, seen));
      let x = side(a), y = side(e);
      if (n === '' && x === y && seen.hidden > 0) {
        try {
          const fx = isAsym(a) ? x : shared.displayFull(a, matcherName);
          const fy = isAsym(e) ? y : shared.displayFull(e, matcherName);
          x = fx; y = fy;
        } catch { /* the first texts stand */ }
      }
      const note = n === '' && x === y ?
        ' (the difference is not printed)' : '';
      return `Expected ${x}${n} ${relation} ${y}${note}`;
    }
    // a thrown value in a report: an error as show prints it, any other object that carries a string name and
    // message as "Name: message"
    function describeThrown(v) {
      const named = nameAndMessage(v);
      if (named !== undefined) return named;
      // printing calls none of the value's code; should it throw all the same, the value is named by a fixed text, so
      // a hook's failure is still recorded and the file goes on, as in Vitest
      try { return show(v); } catch { return '<unprintable value>'; }
    }
    // the value of a data property k on an object or its prototype chain, without calling a getter or trap: undefined
    // for an accessor, for none, and past a proxy (console.js, chainData)
    const dataOf = (o, k) => (shared && shared.chainData ? shared.chainData(o, k) : undefined);
    // "Name: message" for an object other than an error that carries both as strings in data properties, and
    // undefined for any other value: no getter or trap is called, so an accessor counts as none. A function is left
    // to show, which prints it by its own name
    function nameAndMessage(v) {
      // (a matcher's name and message would be looked up on its class's prototype, which a script reaches)
      if (!isObject(v) || typeof v === 'function' || isError(v) || isAsym(v)) return undefined;
      const name = dataOf(v, 'name'), message = dataOf(v, 'message');
      return typeof name === 'string' && typeof message === 'string' ? name + ': ' + message : undefined;
    }
    // a constructor by its own string name, read as a failure message reads a function's (console.js, ownName), and
    // as show prints it when it has none
    function describeConstructor(c) {
      const name = isObject(c) && shared && shared.ownName ? shared.ownName(c) : '';
      return name !== '' ? name : show(c);
    }
    // an instance-of subject: an error as show prints it, a function by its own name as the rest of the message
    // prints one, another object prefixed by the name of the constructor it holds as data (a getter or a proxy
    // names none). It is printed once, so a matcher's sample inside it is read once
    function describeInstance(v) {
      const named = nameAndMessage(v);
      if (named !== undefined) return named;
      const rendered = show(v);
      // (a matcher's constructor would be looked up on its class's prototype, which a script reaches; a function
      // prints by its own name, as Vitest's message prints one)
      if (!isObject(v) || typeof v === 'function' || isError(v) || isAsym(v)) return rendered;
      const ctor = dataOf(v, 'constructor');
      const ctorName = ctor === undefined ? '' : describeConstructor(ctor);
      if (ctorName === '' || ctorName === 'Object' || ctorName === rendered ||
          StringPrototypeStartsWith(rendered, ctorName + '(') ||
          StringPrototypeStartsWith(rendered, ctorName + ' ')) return rendered;
      return ctorName + rendered;
    }

    // ---------------- asymmetric matchers ----------------
    // One class holds every matcher; its spec carries the kind, the sample, the inverse flag and the behaviour.
    // match(other, eq) runs with the equality deepEqual hands a matcher: the testers of the comparison that reached it
    // with the loose key check (with the key check of that place when two matchers meet), or a fresh .toEqual()
    // comparison for a matcher whose spec sets ownEquality.
    // A script reaches the class through any matcher's constructor, so the class has no static members: isAsym, specOf
    // and matcherName are made in its static block, where they can read the field, and the library calls them, never
    // a member looked up on the class. Its constructor takes a spec only with MATCHER_KEY, which no script holds, so a
    // script cannot make a matcher of its own behaviour (a subclass's super() call included)
    let isAsym, specOf;
    const MATCHER_KEY = {};
    class AsymmetricMatcher {
      #spec;
      constructor(key, spec) {
        if (key !== MATCHER_KEY)
          throw new TypeError('AsymmetricMatcher is not a constructor: make a matcher with expect, as expect.any(Number)');
        this.#spec = spec;
      }
      static {
        isAsym = (v) => v !== null && typeof v === 'object' && #spec in v;
        specOf = (v) => v.#spec;
        // the namer the display calls for each object it prints, with the depth it prints that object at and the
        // depth it stops at
        matcherName = (o, depth, maxDepth) => (#spec in o ? printedText(o, depth, maxDepth) : undefined);
      }
      // a direct call compares with no tester, as Vitest's asymmetricMatch(other) does without customTesters
      asymmetricMatch(other) { return this.#spec.match(other, plainEquals); }
      toString() { return this.#spec.text(); }
      toAsymmetricMatcher() { return this.#spec.asymmetric(); }
    }
    function matcher(kind, names, sample, inverse, match, extra) {
      const spec = {
        // ownEquality is set here so that a script's Object.prototype.ownEquality cannot loosen a matcher's comparison
        kind, sample, inverse: !!inverse, hasSample: true, match, ownEquality: false,
        name: inverse ? names[1] : names[0],
        // the text a snapshot prints for the matcher (formatAsymmetric), and a failure message for a matcher without
        // describe
        display() { return spec.name; },
        // toString's text, which an expect.extend matcher keeps apart from display (see customMatcher)
        text() { return spec.display(); },
        // toAsymmetricMatcher's text
        asymmetric() { return spec.display(); },
        // a failure message's text for a matcher with a sample, set by the matchers that print theirs: describe(ctx)
        // prints the sample where ctx says (see messageText), and printing is set while it runs
        describe: undefined, printing: false,
        // matchers of the same kind and polarity whose samples are equal
        equivalent(other, eq) {
          if (other.kind !== spec.kind || other.inverse !== spec.inverse) return false;
          if (!spec.hasSample || !other.hasSample) return spec.hasSample === other.hasSample;
          return eq(spec.sample, other.sample);
        },
      };
      // (defined: Object.assign would reach a setter a script put on Object.prototype for a field such as precision)
      if (extra) { const e = extra(spec), ks = keysOf(e); for (let i = 0; i < ks.length; i++) put(spec, ks[i], e[ks[i]]); }
      return new AsymmetricMatcher(MATCHER_KEY, spec);
    }
    // the text of the sample of stringContaining, stringMatching, arrayContaining and objectContaining after their
    // name, as Vitest prints them in a message (its pretty-format with min set), and toBeOneOf's in angle brackets: on
    // one line with min set too, where Vitest breaks its sample over lines and names the arrays in it
    const describeSample = (spec) => ({ describe: (ctx) => spec.name + ' ' + sampleText(spec.sample, ctx) });
    // arrayContaining's, objectContaining's, toBeOneOf's and an expect.extend matcher's text past the depth a plain
    // value stops at in the matcher's place: its name in brackets, as pretty-format prints an ArrayContaining there
    // and as a plain object there prints [Object]
    const pastDepth = (ctx) => ctx.depth + 1 > ctx.s.maxDepth;
    const describeStructured = (spec) => ({
      describe: (ctx) => formatContaining(spec, ctx.s, ctx.indentation, ctx.depth, ctx.refs),
    });
    // A failure message prints a matcher with a sample as pretty-format prints it inside a value, under the limits a
    // plain value has at the matcher's place in the message: ctx is where that is, the formatter's settings (s, whose
    // maxDepth is the message's depth), indentation, depth and the objects it is inside of (refs). The sample of the
    // five matchers above takes the matcher's own place, as pretty-format prints it (an arrayContaining's items one
    // level below the matcher, as a plain array's would be there); an expect.extend matcher's arguments are the items
    // of that place, one level below it, so a matcher nested in its own arguments stops growing where an array nested
    // in itself would. A sample that holds its own matcher prints [Circular] there. When printing the sample throws (a
    // getter in it), the matcher prints by its name, so the message still reports the failure
    function messageText(m, ctx) {
      const spec = specOf(m);
      if (spec.describe === undefined) return spec.display();
      // (a sample that holds the matcher meets printing set: memoText prints [Circular] there)
      spec.printing = true;
      try {
        return spec.describe(ctx);
      } catch {
        return spec.text();
      } finally {
        spec.printing = false;
      }
    }
    const sampleText = (v, ctx) => format(v, ctx.s, ctx.indentation, ctx.depth, ctx.refs, false);
    // pretty-format's settings with min set, as Vitest prints a matcher in a message, to the given depth, and the
    // place the display (console.js) prints a matcher at
    const messageSettings = (maxDepth) => ({ ...MESSAGE_SETTINGS, maxDepth });
    const messageContext = (depth, maxDepth) => ({ s: messageSettings(maxDepth), indentation: '', depth, refs: [] });
    // The text of each matcher printed for the message being built, at the top of a value or in another matcher's
    // sample, so a getter in a sample runs once in a message: a matcher in two places prints the text of the first
    // (unequal prints each side a second time when the first texts are alike, and a matcher on both sides prints
    // alike). A message ends where its AssertionError is made, where the runner reports a test's failure, where printing
    // a value for it throws (displayed), where a read its matcher makes after the text throws (#check) and where a test
    // starts: endMessage starts the next one. A getter in a sample can make an AssertionError of its own, which
    // starts a memo for its own message; the one being written is put back after it. A matcher printed inside its own
    // sample prints [Circular] there (messageText), which is not kept
    let printedTexts = null;
    const endMessage = () => { printedTexts = null; };
    // set while show prints a value as data rather than for a message (a test.each title, toContain's search text):
    // a matcher then prints as on its own in a snapshot, reading no sample, as before samples were printed
    let printingData = false;
    function memoText(m, context) {
      if (specOf(m).printing) return '[Circular]';
      if (printedTexts === null) printedTexts = new WeakMapCtor();
      const memo = printedTexts;
      let text = WeakMapPrototypeGet(memo, m);
      if (text === undefined) {
        text = messageText(m, context());
        WeakMapPrototypeSet(memo, m, text);
        printedTexts = memo;
      }
      return text;
    }
    const printedText = (m, depth, maxDepth) =>
      (printingData ? specOf(m).display() : memoText(m, () => messageContext(depth, maxDepth)));

    const not = (spec, v) => v !== spec.inverse;

    function anything() {
      return matcher('anything', ['Anything'], undefined, false, (v) => v !== null && v !== undefined,
        () => ({ hasSample: false }));
    }
    function any(...args) {
      const ctor = arg(args, 0);
      if (ctor === undefined)
        throw new TypeError('any() expects to be passed a constructor function. ' +
          'Please pass one or use anything() to match any object.');
      const name = isObject(ctor) && typeof ctor.name === 'string' ? ctor.name : '<anonymous>';
      return matcher('any', ['Any'], ctor, false, (v) => {
        if (ctor === StringCtor) return stringOf(v) !== undefined;
        if (ctor === NumberCtor) return numberOf(v) !== undefined;
        if (ctor === FunctionCtor) return typeof v === 'function';
        if (ctor === BooleanCtor) return typeof v === 'boolean' || (isObject(v) && v instanceof BooleanCtor);
        if (ctor === BigIntCtor) return typeof v === 'bigint' || (isObject(v) && v instanceof BigIntCtor);
        if (ctor === SymbolCtor) return typeof v === 'symbol' || (isObject(v) && v instanceof SymbolCtor);
        // typeof, so expect.any(Object) also matches null
        if (ctor === ObjectCtor) return typeof v === 'object';
        return v instanceof ctor;
      }, () => ({
        display: () => `Any<${name}>`,
        equivalent: (other) => other.kind === 'any' && other.sample === ctor,
      }));
    }
    function arrayContaining(sample, inverse) {
      const names = ['ArrayContaining', 'ArrayNotContaining'];
      return matcher('arrayContaining', names, sample, inverse, function match(v, eq) {
        const spec = this;
        if (!isArray(sample)) throw new TypeError(`You must provide an array to ${spec.name}, not '${typeof sample}'.`);
        if (sample.length === 0) return not(spec, true);
        if (!isArray(v)) return not(spec, false);
        // as Vitest's sample.every(item => other.some(...)): each length is read once, and a hole on either side is
        // skipped, so a hole in the received array matches nothing
        const n = sample.length;
        for (let i = 0; i < n; i++) {
          if (!(i in sample)) continue;
          const item = sample[i], m = v.length;
          let found = false;
          // the sample first, as Vitest compares them: iterableEquality's stack is looked up on that side
          for (let j = 0; j < m && !found; j++) if (j in v) found = eq(item, v[j]);
          if (!found) return not(spec, false);
        }
        return not(spec, true);
      }, describeStructured);
    }
    // o's own symbols whose descriptor is enumerable, in their order: the keys Vitest's equals lists after an object's
    // string keys
    function enumerableSymbols(o) {
      const symbols = getOwnPropertySymbols(o);
      return symbols.length === 0 ? symbols : enumerableOf(o, symbols);
    }
    const enumerableOf = (o, symbols) => filterList(symbols, (s) => apply(propertyIsEnumerable, o, [s]));
    function objectContaining(sample, inverse) {
      const names = ['ObjectContaining', 'ObjectNotContaining'];
      return matcher('objectContaining', names, sample, inverse, function match(v, eq) {
        const spec = this;
        if (sample === null || typeof sample !== 'object')
          throw new TypeError(`You must provide an object to ${spec.name}, not '${typeof sample}'.`);
        const keys = concatLists(keysOf(sample), enumerableSymbols(sample));
        if (keys.length === 0) return not(spec, true);
        if (!v) return not(spec, false);
        // the actual value is boxed, so a string matches { length: 3 }; inherited members count
        const o = ObjectCtor(v);
        for (let i = 0; i < keys.length; i++) if (!(keys[i] in o) || !eq(sample[keys[i]], o[keys[i]])) return not(spec, false);
        return not(spec, true);
      }, describeStructured);
    }
    function stringContaining(sample, inverse) {
      const text = stringOf(sample);
      if (text === undefined) throw new Error('Expected is not a string');
      return matcher('stringContaining', ['StringContaining', 'StringNotContaining'], sample, inverse, function match(v) {
        const s = stringOf(v);
        return not(this, s !== undefined && StringPrototypeIncludes(s, text));
      }, describeSample);
    }
    const patternFlags = (re) => { let s = ''; for (let i = 0; i < FLAG_GETTERS.length; i++) if (FLAG_GETTERS[i][1](re)) s += FLAG_GETTERS[i][0]; return s; };
    function stringMatching(sample, inverse) {
      const text = stringOf(sample);
      let re;
      if (text !== undefined) re = new RegExp(text, '');
      else if (isRegExp(sample)) re = new RegExp(sample.source, sample.flags);
      else throw new Error('Expected is not a String or a RegExp');
      WeakMapPrototypeSet(patternOf, re, [patternSource(re), patternFlags(re)]);
      return matcher('stringMatching', ['StringMatching', 'StringNotMatching'], re, inverse, function match(v) {
        const s = stringOf(v);
        if (s === undefined) return not(this, false);
        // one match from the start, whatever the global or sticky state
        re.lastIndex = 0;
        return not(this, RegExpPrototypeExec(re, s) !== null);
      }, (spec) => ({
        equivalent: (other) => other.kind === spec.kind && other.inverse === spec.inverse &&
          sameTextPattern(WeakMapPrototypeGet(patternOf, other.sample), WeakMapPrototypeGet(patternOf, re)),
        // the pattern's source and flags as they were read when it was made (RegExp.prototype.toString would look
        // them up through getters a script may replace)
        describe: () => { const p = WeakMapPrototypeGet(patternOf, re); return spec.name + ' /' + p[0] + '/' + p[1]; },
      }));
    }
    const sameTextPattern = (a, b) => a !== undefined && b !== undefined && a[0] === b[0] && a[1] === b[1];
    function closeTo(sample, precisionArg, inverse) {
      const expected = numberOf(sample);
      if (expected === undefined) throw new Error('Expected is not a Number');
      let precision = 2;
      if (precisionArg !== undefined) {
        precision = numberOf(precisionArg);
        if (precision === undefined) throw new Error('Precision is not a Number');
      }
      return matcher('closeTo', ['NumberCloseTo', 'NumberNotCloseTo'], sample, inverse, function match(v) {
        const actual = numberOf(v);
        // a non-number never matches, not even the inverse
        if (actual === undefined) return false;
        if (NumberIsNaN(actual) || NumberIsNaN(expected) || NumberIsNaN(precision)) return not(this, false);
        if (!NumberIsFinite(actual) && !NumberIsFinite(expected)) {
          if (Math.sign(actual) === Math.sign(expected)) return not(this, true);
        }
        let tolerance;
        if (!NumberIsFinite(precision)) tolerance = precision > 0 ? 0 : Infinity;
        else if (Math.abs(precision) <= 308 && NumberIsInteger(precision)) {
          // stepwise, as Goccia computes it, so the boundary cases round alike
          tolerance = 1;
          if (precision >= 0) for (let i = 1; i <= precision; i++) tolerance /= 10;
          else for (let i = -1; i >= precision; i--) tolerance *= 10;
          tolerance /= 2;
        } else tolerance = Math.pow(10, -precision) / 2;
        return not(this, tolerance === Infinity || Math.abs(expected - actual) < tolerance);
      }, (spec) => ({
        precision,
        display: () => `${spec.name} ${String(sample)} (${precision} ${precision === 1 ? 'digit' : 'digits'})`,
        equivalent(other, eq) {
          return other.kind === spec.kind && other.inverse === spec.inverse && eq(spec.sample, other.sample) &&
            ObjectIs(precision, other.precision);
        },
      }));
    }
    function schemaMatching(sample, inverse) {
      const invalid = () => new TypeError('SchemaMatching expected to receive a Standard Schema.');
      if (!isObject(sample)) throw invalid();
      const standard = sample['~standard'];
      if (!isObject(standard)) throw invalid();
      if (typeof standard.validate !== 'function') throw invalid();
      return matcher('schemaMatching', ['SchemaMatching', 'SchemaNotMatching'], sample, inverse, function match(v) {
        const result = apply(standard.validate, standard, [v]);
        if (isPromise(result)) throw new TypeError('Async schema validation is not supported in asymmetric matchers.');
        const issues = result.issues;
        return not(this, !issues || issues.length === 0);
      });
    }
    function toBeOneOf(sample, inverse) {
      return matcher('toBeOneOf', ['ToBeOneOf', 'NotToBeOneOf'], sample, inverse, function match(v, eq) {
        if (isArray(sample)) {
          if (sample.length === 0) return not(this, true);
          for (let i = 0; i < sample.length; i++) if (eq(sample[i], v)) return not(this, true);
          return not(this, false);
        }
        if (!isSet(sample)) throw new TypeError('You must provide an array or set to toBeOneOf');
        if (setSize(sample) === 0 || apply(setHas, sample, [v])) return not(this, true);
        return not(this, someList(setMembers(sample), (x) => eq(x, v)));
      }, (spec) => {
        // Vitest adds toBeOneOf as it adds an expect.extend matcher: its toString is toBeOneOf (not.toBeOneOf for
        // expect.not) and toAsymmetricMatcher that name with the sample in angle brackets; a snapshot prints it by
        // its own name
        const text = () => (spec.inverse ? 'not.toBeOneOf' : 'toBeOneOf');
        return {
          ownEquality: true, text,
          asymmetric: () => text() + '<' + stringify(sample) + '>',
          describe: (ctx) => (pastDepth(ctx) ? '[' + text() + ']' : text() + '<' + sampleText(sample, ctx) + '>'),
        };
      });
    }
    function toSatisfy(predicate, inverse) {
      return matcher('toSatisfy', ['ToSatisfy', 'NotToSatisfy'], predicate, inverse, function match(v) {
        if (typeof predicate !== 'function') throw new TypeError('toSatisfy expects a predicate function');
        return not(this, !!apply(predicate, undefined, [v]));
      });
    }
    // benchmark results compare on latency.mean, beyond an optional relative delta
    function benchmark(faster) {
      const names = faster ? ['ToBeFasterThan', 'NotToBeFasterThan'] : ['ToBeSlowerThan', 'NotToBeSlowerThan'];
      const meanOf = (v) => (isObject(v) && isObject(v.latency) ? numberOf(v.latency.mean) : undefined);
      return (sample, options, inverse) => {
        let delta = 0;
        if (isObject(options) && options.delta !== undefined) delta = Number(options.delta);
        return matcher(names[0], names, sample, inverse, function match(v) {
          const actual = meanOf(v), expected = meanOf(sample);
          const notResult = (side) => new TypeError(`${this.name} expects the ${side} value to be a benchmark result.`);
          if (actual === undefined) throw notResult('actual');
          if (expected === undefined) throw notResult('expected');
          return not(this, faster ? actual < expected * (1 - delta) : actual > expected * (1 + delta));
        });
      };
    }
    const toBeFasterThan = benchmark(true), toBeSlowerThan = benchmark(false);
    // spec.match is called as a method so the matchers above can read their own name and polarity
    // matchers whose answer reads the value alone and compares nothing (any may still run a class's Symbol.hasInstance)
    const PURE_MATCHERS = ['anything', 'any', 'stringContaining', 'stringMatching', 'closeTo'];
    const pureMatcher = (m) => ArrayPrototypeIncludes(PURE_MATCHERS, specOf(m).kind);
    function asymMatch(m, other, eq) {
      const spec = specOf(m);
      return apply(spec.match, spec, [other, eq]);
    }

    // ---------------- equality ----------------
    // The comparison follows Vitest's equals. path lists the (actual, expected) objects and arrays under comparison on
    // the current path, as its eq's aStack and bStack do: a pair leaves it once compared, and a value met again on it
    // equals only the partner it met there. A run holds what equals passes down unchanged: iters, the pairs of objects
    // with an iterator under comparison (Sets, Maps, String objects, typed arrays and other iterables: iterableEquality's
    // own stack, which checks the actual side alone), sparse, whether toStrictEqual's sparseArrayEquality is still
    // among the testers (it compares the first array it meets through a fresh equals with the strict key check, so the
    // path starts again there and it leaves the testers), types, whether toStrictEqual's typeEquality and
    // arrayBufferEquality are among the testers (they stay there for the whole comparison, inside an asymmetric
    // matcher too), and sub (see deepEqual). iterableEquality compares every member, value and entry through a fresh
    // equals too, so with an empty path. plain is set when iterableEquality is not among the testers. The strict
    // argument beside the run is equals' key check: whether a key holding undefined counts, and a hole differs from
    // undefined.
    //
    // Each matcher compares as Vitest 4.1.10's passes its testers to equals:
    //   looseEquals, with iterableEquality: toEqual, toThrow with an error or another value, and the arguments of
    //     toHaveBeenCalledWith and its family
    //   strictEquals, with iterableEquality, typeEquality, sparseArrayEquality and arrayBufferEquality: toStrictEqual
    //   partialMatch, with iterableEquality and subsetEquality: toMatchObject and a snapshot's property shape
    //   plainEquals, with no tester: toContainEqual, toHaveProperty with a value, toBeOneOf and expect.toBeOneOf, the
    //     return-value matchers, toThrow with an asymmetric matcher, and a direct asymmetricMatch call
    // An asymmetric matcher compares with the testers of the comparison that reached it. Without iterableEquality a Set
    // or Map still compares its members or entries, where Vitest's takes any two Sets, or any two Maps, as equal.
    // Smaller departures, on inputs no test is known to meet: two containers of different kinds (a Set and a Map, an
    // Int8Array and a Uint8Array) never compare equal, even when a script gave them one constructor; an unmodified
    // typed array, Set or Map is read through the intrinsics, so a size getter or method a script put on its
    // prototype, or a getter that changes it while it is compared, is not seen.
    const LOOSE_RUN = { iters: null, sparse: false, types: false, sub: undefined, plain: false };
    const STRICT_RUN = { iters: null, sparse: true, types: true, sub: undefined, plain: false };
    const PLAIN_RUN = { iters: null, sparse: false, types: false, sub: undefined, plain: true };
    // equalMemo holds, for one comparison, the pairs found equal by a walk whose answer cannot depend on the path: one
    // that met no value again on the path or the iterables' stack, no identical objects (an object member or Map key
    // both sides hold included), no asymmetric matcher and no error (equalTaint counts each), outside a member's shape
    // walk. Such a walk followed every key and member to its end, so a value from another path that its pair reaches
    // would have brought it back to that pair, or to an iterable on its way. Met again with the same strictness and
    // testers, the pair is equal on any path, so a structure that shares objects within each side is compared once per
    // pair rather than once per path. One that shares an object with the other side is walked as often as in Vitest.
    //
    // A comparison keeps nothing until it has met EQUAL_MEMO_AFTER objects, so a small one pays nothing for it. A pair
    // whose walk met no object below it is cheap to compare again and is not kept.
    const EQUAL_MEMO_AFTER = 64;
    let equalMemo = null, equalTaint = 0, equalVisits = 0, equalStart = 0;
    function equalsFresh(a, b, strict, run) {
      const savedMemo = equalMemo, savedStart = equalStart;
      equalMemo = null;
      equalStart = equalVisits;
      try {
        return withKinds(deepEqual, a, b, strict, null, run);
      } finally {
        equalMemo = savedMemo;
        equalStart = savedStart;
      }
    }
    const looseEquals = (a, b) => equalsFresh(a, b, false, LOOSE_RUN);
    const strictEquals = (a, b) => equalsFresh(a, b, true, STRICT_RUN);
    const plainEquals = (a, b) => equalsFresh(a, b, false, PLAIN_RUN);
    // the memo maps an actual object to its expected partners, each to a bit per strictness and sparse state, so an
    // object shared within one side keeps every partner it was found equal to
    const memoBit = (strict, sparse) => (strict ? 1 : 2) * (sparse ? 4 : 1);
    function remembered(a, b, strict, run, sparse) {
      if (equalMemo === null || run.sub) return false;
      const partners = WeakMapPrototypeGet(equalMemo, a);
      const bits = partners === undefined ? undefined : WeakMapPrototypeGet(partners, b);
      return bits !== undefined && (bits & memoBit(strict, sparse)) !== 0;
    }
    function remember(a, b, strict, run, sparse, taint, visits) {
      if (taint !== equalTaint || visits === equalVisits || equalVisits - equalStart < EQUAL_MEMO_AFTER || run.sub) return;
      if (equalMemo === null) equalMemo = new WeakMapCtor();
      let partners = WeakMapPrototypeGet(equalMemo, a);
      if (partners === undefined) {
        partners = new WeakMapCtor();
        WeakMapPrototypeSet(equalMemo, a, partners);
      }
      const bits = WeakMapPrototypeGet(partners, b);
      WeakMapPrototypeSet(partners, b, (bits === undefined ? 0 : bits) | memoBit(strict, sparse));
    }
    // Vitest's iterableEqualityWithStack hands every iterable below the first one in a chain that iterable's testers,
    // so its members get sparseArrayEquality back if it was still among them there, even below an array that used it
    const iterSparse = (run) => (run.iters === null ? run.sparse : !!run.iters.sparse);
    // a cycle check's answer, counting a value met again as a walk the memo cannot keep
    function tainting(paired) {
      if (paired !== undefined) equalTaint++;
      return paired;
    }
    // whether a is on the path: undefined if neither value is, else whether it is paired with b there
    function pathPair(path, a, b) {
      for (let c = path; c !== null; c = c.next) {
        if (c.a === a) return c.b === b;
        if (c.b === b) return false;
      }
      return undefined;
    }
    function setMembers(s) { const out = []; apply(setForEach, s, [(x) => append(out, x)]); return out; }
    function mapEntries(m) { const out = []; apply(mapForEach, m, [(v, k) => append(out, [k, v])]); return out; }
    const isURL = shared && shared.isURL, urlHref = shared && shared.urlHref;
    // Vitest's isAsymmetric, with which its eq starts on each side: 'asymmetricMatch' in it, then the tag of its
    // asymmetricMatch, which a Proxy's has and get traps see (ADR 0334). A matcher of the library's own is still told
    // by its brand (isAsym); any other object this holds for is a script's matcher, whose method decides (scriptMatch)
    function isAsymmetric(v) {
      return !!v && typeof v === 'object' && 'asymmetricMatch' in v &&
        ObjectPrototypeToString(v.asymmetricMatch) === '[object Function]';
    }
    // a script's matcher's answer for other: its asymmetricMatch, looked up again and called as its method with the
    // testers of the comparison, as Vitest's asymmetricMatch(a, b, customTesters) calls it. An answer of undefined is
    // none: the two then compare as objects, as Vitest's eq goes on (ADR 0363)
    function scriptMatch(m, other, testers) {
      const r = m.asymmetricMatch(other, testers);
      return r === undefined ? undefined : !!r;
    }
    // Vitest's eq checks a instanceof URL && b instanceof URL before it compares two values (Object.is included):
    // each walks a prototype chain, which runs a Proxy's getPrototypeOf trap on it (ADR 0334). The outcome is isURL's
    function urlInstanceReads(a, b) {
      if (instanceOfURL(a)) instanceOfURL(b);
    }
    function instanceOfURL(v) {
      if (v === null || (typeof v !== 'object' && typeof v !== 'function')) return false;
      // (URL is built on its first use, and shared inherits from Object.prototype: only its own property is read)
      const proto = shared && ObjectPrototypeHasOwnProperty(shared, 'urlPrototype') ? shared.urlPrototype : undefined;
      for (let p = ObjectGetPrototypeOf(v); p !== null; p = ObjectGetPrototypeOf(p)) if (p === proto) return true;
      return false;
    }
    // unmodified instances read their internal slots via the captured intrinsics so user-replaced prototype methods
    // are not observed; subclasses, proxies, own overrides and tagged fakes fall back to the live operations Vitest uses
    function boxValue(v, className) {
      if (className === '[object Number]') {
        if (ObjectGetPrototypeOf(v) === NumberPrototype && !ObjectPrototypeHasOwnProperty(v, 'valueOf'))
          try { return NumberPrototypeValueOf(v); } catch {}
        return v.valueOf();
      }
      if (className === '[object String]') {
        if (ObjectGetPrototypeOf(v) === StringPrototype && !ObjectPrototypeHasOwnProperty(v, 'valueOf'))
          try { return StringPrototypeValueOf(v); } catch {}
        return v.valueOf();
      }
      if (ObjectGetPrototypeOf(v) === BooleanPrototype && !ObjectPrototypeHasOwnProperty(v, 'valueOf'))
        try { return BooleanPrototypeValueOf(v); } catch {}
      return v.valueOf();
    }
    function dateNumber(v) {
      if (ObjectGetPrototypeOf(v) === DatePrototype &&
          !ObjectPrototypeHasOwnProperty(v, 'valueOf') &&
          !ObjectPrototypeHasOwnProperty(v, SymbolToPrimitive))
        try { return DatePrototypeGetTime(v); } catch {}
      return +v;
    }
    function regExpSourceOf(v) {
      if (ObjectGetPrototypeOf(v) === RegExpPrototype && !ObjectPrototypeHasOwnProperty(v, 'source'))
        try { return patternSource(v); } catch {}
      return v.source;
    }
    function hasOwnFlag(v) {
      for (let i = 0; i < FLAG_GETTERS.length; i++) if (ObjectPrototypeHasOwnProperty(v, FLAG_GETTERS[i][2])) return true;
      return false;
    }
    function regExpFlagsOf(v) {
      if (ObjectGetPrototypeOf(v) === RegExpPrototype && !ObjectPrototypeHasOwnProperty(v, 'flags') && !hasOwnFlag(v))
        try { return patternFlags(v); } catch {}
      return v.flags;
    }
    // an unmodified String object: String.prototype's constructor and iterator, no size, and index entries that are
    // its characters in the order that iterator gives them, whatever a script did to String.prototype
    const STRING_READS = [SymbolIterator, SymbolToPrimitive, 'toString', 'constructor', 'size'];
    function isPlainString(v) {
      if (ObjectGetPrototypeOf(v) !== StringPrototype || !isStringObj(v)) return false;
      for (let i = 0; i < STRING_READS.length; i++) if (ObjectPrototypeHasOwnProperty(v, STRING_READS[i])) return false;
      return true;
    }
    // Vitest's hasIterator, which decides whether two objects meet its iterableEquality
    const hasIterator = (v) => isPlainString(v) || !!v[SymbolIterator];
    // an unmodified typed array (a built-in kind's prototype, no iterator of its own or on that prototype) iterates
    // with the iterator %TypedArray%.prototype had at load, whatever a script did to it: it is asked nothing
    function isPlainTyped(v) {
      const proto = ObjectGetPrototypeOf(v);
      return proto !== null && ObjectGetPrototypeOf(proto) === TAP && !ObjectPrototypeHasOwnProperty(v, SymbolIterator) &&
        !ObjectPrototypeHasOwnProperty(proto, SymbolIterator);
    }
    // hasIterator for a value that is no String object; kind is its typed array kind
    const iterates = (v, kind) => (kind !== undefined && isPlainTyped(v)) || !!v[SymbolIterator];
    // an unmodified String object's characters, from the iterator String.prototype had at load run on its primitive:
    // an iterable that asks String.prototype nothing
    const plainCharacters = (v) => ({ __proto__: null, [SymbolIterator]: () => {
      const iterator = StringPrototypeIterator(StringPrototypeValueOf(v));
      return { __proto__: null, next: () => StringIteratorNext(iterator) };
    } });
    // Vitest's iterableEquality for two String-tagged objects that both have an iterator: the same constructor and
    // size, the same values from their iterators, then the same own enumerable entries (entriesEqual), each value by
    // the matcher's compare. It asks neither for its value, so a valueOf of their own is never called. An unmodified
    // pair is asked nothing: its characters are compared as its iterator would yield them, and its index entries,
    // which then hold the same characters, are not read again. A subclass, an object with one of those members of its
    // own, or a tagged object is read live, as Vitest reads it, and an unmodified object beside one is still read from
    // the captured intrinsics, each operand by its own state.
    // paired answers the cycle check, after the constructor check as in Vitest; compareValue takes the iterator's
    // values and compareEntry the entries' values
    function iterableStringsEqual(a, b, paired, compareValue, compareEntry, strict) {
      const aPlain = isPlainString(a), bPlain = isPlainString(b);
      if ((aPlain ? StringCtor : a.constructor) !== (bPlain ? StringCtor : b.constructor)) return false;
      const known = paired(a, b);
      if (known !== undefined) return known;
      const plain = aPlain && bPlain;
      if (plain && StringPrototypeValueOf(a) !== StringPrototypeValueOf(b)) return false;
      if (!plain) {
        const size = aPlain ? undefined : a.size;
        if (size !== undefined && size !== (bPlain ? undefined : b.size)) return false;
        const aValues = aPlain ? plainCharacters(a) : a;
        const bIterator = (bPlain ? plainCharacters(b) : b)[SymbolIterator]();
        for (const x of aValues) {
          const next = bIterator.next();
          if (next.done || !compareValue(x, next.value)) return false;
        }
        if (!bIterator.next().done) return false;
      }
      return entriesEqual(a, b, keysOf(a), keysOf, plain ? StringPrototypeValueOf(a).length : 0, strict, compareEntry);
    }
    // Vitest's iterableEquality ends with equals(Object.entries(a), Object.entries(b)): every entry of a is read once,
    // then b's keys are listed (listKeys(b)), so a getter of a's that changes b's keys is seen, and every entry of b is
    // read once. The two lists must be as long, and the entries are compared from the last one down, each as a
    // [key, value] array, its value before its key. A loose comparison counts an undefined value as a missing element
    // of that array, so there an undefined value matches only another, and a key holding undefined still counts as an
    // entry. shared is how many leading entries both sides are known to hold alike, which are neither read nor
    // compared: an unmodified pair's indices, whose values were compared already and which hold no getter
    function entriesEqual(a, b, aKeys, listKeys, shared, strict, compare) {
      const xs = entriesFrom(a, aKeys, shared), ys = entriesFrom(b, listKeys(b), shared);
      if (xs.length !== ys.length) return false;
      for (let i = xs.length - 2; i >= 0; i -= 2) {
        const x = xs[i + 1], y = ys[i + 1];
        if ((!strict && (x === undefined) !== (y === undefined)) || ((strict || x !== undefined) && !compare(x, y)) ||
            xs[i] !== ys[i]) return false;
      }
      return true;
    }
    // o's entries from the key at index from on, each key followed by its value, read once: a key is left out when it
    // is no longer o's own when its turn comes (an earlier getter deleted it), as Object.entries leaves it out
    function entriesFrom(o, keys, from) {
      const out = [];
      for (let i = from; i < keys.length; i++) {
        const k = keys[i];
        if (ObjectPrototypeHasOwnProperty(o, k)) {
          append(out, k);
          append(out, o[k]);
        }
      }
      return out;
    }
    // which of Vitest's instanceof DataView and instanceof ArrayBuffer checks v passes (1 and 2, else 0), read from
    // the prototype chain without calling a script's Symbol.hasInstance; a plain object throws nothing here, where a
    // brand check would throw for it on every pair a strict comparison visits
    function bufferKind(v) {
      for (let p = ObjectGetPrototypeOf(v); p !== null; p = ObjectGetPrototypeOf(p)) {
        if (p === DataViewPrototype) return 1;
        if (p === ArrayBufferPrototype) return 2;
      }
      return 0;
    }
    // Vitest's arrayBufferEquality (toStrictEqual only): compares two DataViews or two ArrayBuffers byte by byte.
    // A detached ArrayBuffer fails view construction and falls through, matching Vitest.
    function arrayBufferEqual(a, b) {
      const kind = bufferKind(a);
      if (kind === 0 || bufferKind(b) !== kind) return undefined;
      let viewA, viewB;
      if (kind === 1 && isDataView(a) && isDataView(b)) {
        const lenA = apply(dataViewByteLength, a, []), lenB = apply(dataViewByteLength, b, []);
        if (lenA !== lenB) return false;
        viewA = new Uint8Array(apply(dataViewBuffer, a, []), apply(dataViewByteOffset, a, []), lenA);
        viewB = new Uint8Array(apply(dataViewBuffer, b, []), apply(dataViewByteOffset, b, []), lenB);
      } else if (kind === 2 && isArrayBuffer(a) && isArrayBuffer(b)) {
        try {
          viewA = new Uint8Array(a);
          viewB = new Uint8Array(b);
        } catch {
          return undefined;
        }
        if (taLength(viewA) !== taLength(viewB)) return false;
      } else return undefined;
      const len = taLength(viewA);
      for (let i = 0; i < len; i++) if (viewA[i] !== viewB[i]) return false;
      return true;
    }

    // Vitest's eq ends with one key step for objects and arrays alike: keys(a, hasKey), then keys(b, hasKey), must be
    // as many, then each of a's keys, from the last one down, must be a key of b's whose values compare equal. A list
    // holds the own enumerable string keys hasKey accepts (an array's indices and named keys alike, as for-in lists
    // them), then the own enumerable symbols, whatever they hold. Under the loose key check (hasDefinedKey) a string key
    // holding undefined, an undefined element and a hole are no keys, so one matches only another or a missing key,
    // never a matcher that accepts undefined, and counting reads every string value, a's before b's keys are listed: a
    // getter on either side runs, and what it throws propagates, before any pair is compared, and runs as often as
    // there (twice on a's side, three times on b's; a symbol's getter once and twice, as counting a symbol reads
    // nothing). A symbol key holding undefined counts, and under the loose check b's never matches, as hasDefinedKey
    // refuses it: there { [s]: undefined } equals no other object. The strict check (hasKey) counts keys and reads a
    // value only to compare it. aKeys is a's own enumerable string keys, and length the length of two arrays (read
    // already), or -1. compare takes the two values; when it is null they go to deepEqual with strict, below and run
    function keysEqual(a, b, aKeys, strict, compare, below, run, length) {
      // a's keys are fixed before counting runs its getters, as Vitest's list is
      const n = aKeys.length;
      const aDense = length >= 0 && denseKeys(aKeys, length);
      const skip = uncounted(a, aKeys, strict, aDense);
      const aAll = getOwnPropertySymbols(a);
      const aSymbols = aAll.length === 0 ? aAll : enumerableOf(a, aAll);
      // b's keys are listed once a's values are read
      const bKeys = keysOf(b);
      const bCount = countKeys(b, bKeys, strict, length >= 0 && denseKeys(bKeys, length));
      const bAll = getOwnPropertySymbols(b);
      if (n - (skip === null ? 0 : skip.length) + aSymbols.length !== bCount + (bAll.length === 0 ? 0 : enumerableOf(b, bAll).length))
        return false;
      // the symbols come last in a's list, so they are compared first
      for (let i = aSymbols.length - 1; i >= 0; i--) {
        const k = aSymbols[i];
        if (!ObjectPrototypeHasOwnProperty(b, k) || (!strict && b[k] === undefined)) return false;
        if (!(compare === null ? deepEqual(a[k], b[k], strict, below, run) : compare(a[k], b[k]))) return false;
      }
      for (let i = n - 1, s = skip === null ? -1 : skip.length - 1; i >= 0; i--) {
        if (s >= 0 && skip[s] === i) {
          s--;
          continue;
        }
        const k = aDense ? i : aKeys[i];
        if (!ObjectPrototypeHasOwnProperty(b, aKeys[i]) || (!strict && b[k] === undefined)) return false;
        if (!(compare === null ? deepEqual(a[k], b[k], strict, below, run) : compare(a[k], b[k]))) return false;
      }
      return true;
    }
    // whether an array's own enumerable keys are its indices below its length, in order, and nothing else. An ordinary
    // array lists its indices first and in order, but a Proxy may list them in any order, so each key is checked. Such
    // an array's values are read by index, as reading them by name made comparing a large array several times slower
    function denseKeys(keys, length) {
      if (keys.length !== length) return false;
      for (let i = 0; i < length; i++) if (keys[i] !== '' + i) return false;
      return true;
    }
    // the positions among o's keys that do not count, in order, or null when every one counts. A key counts when it is
    // still o's own and, under the loose check, its value, read once, is not undefined; the strict check reads none.
    // Under the loose check a key counts only while it is still o's own when its turn comes, as Vitest's hasDefinedKey
    // checks Object.hasOwn then, so a key an earlier getter deleted does not count. A dense array's values (see
    // denseKeys) are read by index. Only the positions left out are listed, so a key holding undefined costs one entry,
    // not a copy of every key
    function uncounted(o, keys, strict, dense) {
      if (strict) return null;
      let out = null;
      for (let i = 0; i < keys.length; i++) {
        if (!(ObjectPrototypeHasOwnProperty(o, keys[i]) && o[dense ? i : keys[i]] !== undefined)) {
          if (out === null) out = [];
          append(out, i);
        }
      }
      return out;
    }
    // how many of o's keys count, by the same test
    function countKeys(o, keys, strict, dense) {
      if (strict) return keys.length;
      let count = 0;
      for (let i = 0; i < keys.length; i++)
        if (ObjectPrototypeHasOwnProperty(o, keys[i]) && o[dense ? i : keys[i]] !== undefined) count++;
      return count;
    }
    // an error's own enumerable keys on an object of their own, each value read once, as { ...o } copies them: its own
    // keys, symbols included, are listed first, and each is copied when it is still an own enumerable key at its turn.
    // The stack is left out: it is incidental
    function ownCopy(o) {
      const copy = { __proto__: null }, keys = Reflect.ownKeys(o);
      for (let i = 0; i < keys.length; i++) {
        const k = keys[i];
        if (k === 'stack') continue;
        const d = getOwnPropertyDescriptor(o, k);
        if (d !== undefined && d.enumerable) put(copy, k, o[k]);
      }
      return copy;
    }

    // run.sub, when set, is the shape walk a cycle closed in after it began at a Set or Map member ({ pairs }):
    // Vitest's full comparison there still hands the members of a Set or Map, and a String object's entries, to
    // subsetEquality, so those go back to partialEqual
    function deepEqual(a, b, strict, path, run) {
      // (isAsymmetric written out, so the pairs of a large structure, primitives most of them, make no call for it)
      const as = a !== null && typeof a === 'object' && 'asymmetricMatch' in a &&
        ObjectPrototypeToString(a.asymmetricMatch) === '[object Function]';
      const bs = b !== null && typeof b === 'object' && 'asymmetricMatch' in b &&
        ObjectPrototypeToString(b.asymmetricMatch) === '[object Function]';
      const am = isAsym(a), bm = isAsym(b);
      // a script's matcher on one side answers for the other; with a matcher on each side, two of the library's
      // compare below, and any other two compare as objects, as Vitest's asymmetricMatch answers nothing for them
      if (!am && !bm && as !== bs) {
        equalTaint++;
        const r = scriptMatch(as ? a : b, as ? b : a, run.plain ? [] : [iterableEquality]);
        if (r !== undefined) return r;
      } else if ((am && bm) || (am ? !bs : bm && !as)) {
        // A matcher compares with the testers the comparison has here (iterableEquality's stack, and under
        // toStrictEqual typeEquality, arrayBufferEquality and sparseArrayEquality while it is among them), through a
        // fresh equals with the loose key check, as Vitest's ObjectContaining and ArrayContaining call
        // equals(sample, other, customTesters): a key holding undefined counts as missing there, and an array still
        // compares strictly while sparseArrayEquality is among the testers. toBeOneOf takes none of the testers, as
        // Vitest's, an expect.extend matcher, reads only the custom testers registered globally. Two matchers compare
        // their samples with the key check of the place where they meet (strict outside a matcher or below an array,
        // loose inside a matcher), as Vitest compares them there as objects: on this comparison's path, so a pair of
        // matchers met again in their own samples is a cycle (#3276), and the memo keeps no pair above them. Under
        // toMatchObject, Vitest compares two matchers as a subset, each key in a fresh equals; here they compare in
        // full, so a cycle through their samples is decided on this path there as well. The samples compare without
        // the shape walk's run.sub, as two matchers that partialEqual meets compare through equalsFresh.
        if (am && bm) {
          equalTaint++;
          // Vitest's Object.is comes before its cycle check
          if (a === b) return true;
          const paired = pathPair(path, a, b);
          if (paired !== undefined) return paired;
          const below = { a, b, next: path };
          const inner = { iters: run.iters, sparse: run.sparse, types: run.types, sub: undefined, plain: run.plain };
          return specOf(a).equivalent(specOf(b), (x, y) => deepEqual(x, y, strict, below, inner));
        }
        const own = specOf(am ? a : b).ownEquality;
        let compared = false;
        const eq = (x, y) => {
          compared = true;
          if (own || run.plain) return plainEquals(x, y);
          return run.iters === null && !run.sparse && !run.types ? looseEquals(x, y) :
            equalsFresh(x, y, false, { iters: run.iters, sparse: run.sparse, types: run.types, sub: undefined, plain: false });
        };
        const result = am ? asymMatch(a, b, eq) : asymMatch(b, a, eq);
        // the memo keeps the pair only for a matcher that compared nothing, runs no script's code and took a
        // primitive: an object it took is not walked, so a cycle through that object would go unseen
        if (compared || !pureMatcher(am ? a : b) || isObject(am ? b : a)) equalTaint++;
        return result;
      } else if (am !== bm) {
        // a matcher of the library's beside a script's: Vitest's comparison goes on as for two objects, which differ,
        // its matcher holding keys of its own (sample, inverse, $$typeof) that the script's object does not
        return false;
      }
      // Object.is for leaves: NaN equals NaN, +0 and -0 differ. Vitest's iterableEquality runs before its Object.is,
      // so an object with an iterator compared with itself is still compared (a generator object yields to both
      // sides), and is unequal where it, or one it holds, is met again beside another partner
      if (ObjectIs(a, b)) {
        // a function is never walked, so one both sides hold hides nothing from the memo
        if (!isObject(a) || typeof a === 'function') return true;
        equalTaint++;
        if (run.plain || !isIterableKind(a)) return true;
      }
      if (!isObject(a) || !isObject(b)) {
        // Vitest's eq tells an object from a primitive by toStrictEqual's typeEquality, then its URL check, then by
        // class, which reads the constructors, the prototype chain and the object's tag (a null on either side skips
        // the first and the last)
        if (isObject(a) || isObject(b)) {
          if (run.types && a !== null && b !== null && a !== undefined && b !== undefined && a.constructor !== b.constructor)
            return false;
          urlInstanceReads(a, b);
          if (a !== null && b !== null) {
            ObjectPrototypeToString(a);
            ObjectPrototypeToString(b);
          }
        }
        return false;
      }
      const aArray = isArray(a), bArray = isArray(b), aKind = typedKind(a), bKind = typedKind(b);
      const ak = collectionKind(a), bk = collectionKind(b);
      // Vitest's iterableEquality, the first of the testers, decides any two objects that both have an iterator and
      // are not arrays (or functions). Among the values and entries of an iterable it is the last of them, so there
      // toStrictEqual's typeEquality reads the constructors first
      const typesFirst = run.types && run.iters !== null;
      if (typesFirst && a.constructor !== b.constructor) return false;
      if (!run.plain && typeof a === 'object' && typeof b === 'object' && !aArray && !bArray &&
          hasIter(a, ak, aKind) && hasIter(b, bk, bKind))
        return iterablesEqual(a, b, ak, bk, aKind, bKind, strict, run);
      if (run.types && !typesFirst && a.constructor !== b.constructor) return false;
      // sparseArrayEquality lists the keys of both arrays, then compares them through a fresh equals, whose
      // typeEquality reads the constructors again, and once that holds, the two lists, in order (sparseKeys)
      let sparseKeys = null;
      if (run.sparse && aArray && bArray) {
        sparseKeys = [keysOf(a), keysOf(b)];
        if (a.constructor !== b.constructor) return false;
      }
      urlInstanceReads(a, b);
      if (isURL && isURL(a) && isURL(b)) return urlHref(a) === urlHref(b);
      if (run.types) {
        const bufEq = arrayBufferEqual(a, b);
        if (bufEq !== undefined) return bufEq;
      }
      // different kinds of container never compare equal, nor typed arrays of different kinds; Vitest tells them
      // apart by their Object.prototype.toString class, which reads both tags
      if (aArray !== bArray || ak !== bk || aKind !== bKind) {
        ObjectPrototypeToString(a);
        ObjectPrototypeToString(b);
        return false;
      }
      // without iterableEquality a Set or Map still compares its members or entries (see the matchers above); with it,
      // one that reaches here has no iterator, and compares by its class and keys, as Vitest's eq compares it
      if (ak !== 0 && run.plain) return collectionsEqual(a, b, ak, strict, run);
      // compare by Object.prototype.toString class first, as Vitest's eq does: values of different classes never equal,
      // and boxed primitives, Dates, RegExps and Temporal objects compare by what they hold (including functions whose
      // Symbol.toStringTag names one of these classes, before the function check below)
      if (aKind === undefined) {
        const className = ObjectPrototypeToString(a);
        if (className !== ObjectPrototypeToString(b)) return false;
        switch (className) {
          case '[object Boolean]':
          case '[object Number]':
          case '[object String]':
            // a String object meets iterableEquality above, unless no iterableEquality is among the testers or the
            // other value has no iterator: then it compares by its valueOf alone
            if (typeof a !== typeof b || typeof a !== 'object') return false;
            return ObjectIs(boxValue(a, className), boxValue(b, className));
          case '[object Date]': {
            const numA = dateNumber(a), numB = dateNumber(b);
            return numA === numB || (NumberIsNaN(numA) && NumberIsNaN(numB));
          }
          case '[object RegExp]':
            return regExpSourceOf(a) === regExpSourceOf(b) && regExpFlagsOf(a) === regExpFlagsOf(b);
          // read live, as Vitest reads them: a Temporal value's own equals and toString decide
          case '[object Temporal.Instant]':
          case '[object Temporal.ZonedDateTime]':
          case '[object Temporal.PlainDateTime]':
          case '[object Temporal.PlainDate]':
          case '[object Temporal.PlainTime]':
          case '[object Temporal.PlainYearMonth]':
          case '[object Temporal.PlainMonthDay]':
            return !!a.equals(b);
          case '[object Temporal.Duration]':
            return a.toString() === b.toString();
        }
      }
      // distinct functions are never equal, or every schema validator would match every other
      if (typeof a === 'function' || typeof b === 'function') return false;
      const sparse = run.sparse;
      // toStrictEqual's sparseArrayEquality compares the first array it meets through a fresh equals without itself
      // and with the strict key check, so the path starts again at that array, and inside an asymmetric matcher the
      // key check is strict again from there
      if (aArray && sparse) {
        path = null;
        strict = true;
        run = { iters: run.iters, sparse: false, types: run.types, sub: run.sub, plain: run.plain };
      }
      const paired = pathPair(path, a, b);
      if (paired !== undefined) {
        equalTaint++;
        return paired;
      }
      // length first: [1] never equals [1, undefined]; loosely a hole reads as undefined, strictly only as a hole
      let length = -1;
      if (aArray) {
        length = a.length;
        if (length !== b.length) return false;
      }
      if (remembered(a, b, strict, run, sparse)) return true;
      const taint = equalTaint, visits = ++equalVisits;
      const below = { a, b, next: path };
      // an error is never equal to a plain object, whose visible keys would otherwise match any error's
      const aError = isError(a);
      if (aError !== isError(b)) return false;
      if (aError) {
        equalTaint++;
        // Vitest's isErrorEqual: the class (compared above), then the name and the message by ===, the cause, read
        // wherever it is, when the expected error's is not undefined, two AggregateErrors' errors, and then
        // copies of their own enumerable keys, which keysEqual compares as Vitest compares { ...a } with { ...b }:
        // each value read once, a's before b's keys are listed, under either key check
        let result = a.name === b.name && a.message === b.message;
        if (b.cause !== undefined) result = result && deepEqual(a.cause, b.cause, strict, below, run);
        if (AggregateErrorPrototype !== null && hasPrototype(a, AggregateErrorPrototype) &&
            hasPrototype(b, AggregateErrorPrototype))
          result = result && deepEqual(a.errors, b.errors, strict, below, run);
        if (!result) return false;
        const ac = ownCopy(a), bc = ownCopy(b);
        if (!keysEqual(ac, bc, keysOf(ac), strict, null, below, run)) return false;
      } else if (!keysEqual(a, b, keysOf(a), strict, null, below, run, length)) return false;
      if (sparseKeys !== null && !sameList(sparseKeys[0], sparseKeys[1])) return false;
      remember(a, b, strict, run, sparse, taint, visits);
      return true;
    }
    function sameList(x, y) {
      if (x.length !== y.length) return false;
      for (let i = 0; i < x.length; i++) if (x[i] !== y[i]) return false;
      return true;
    }
    // Vitest's hasIterator, which decides whether two objects meet its iterableEquality; an unmodified Set or Map by its
    // slot, whatever its prototype holds, and any other by its iterator. ak is v's collection kind and kind its typed
    // array kind
    const hasIter = (v, ak, kind) => (ak !== 0 ? collectionIterates(v) : isPlainString(v) || iterates(v, kind));
    // a Set or Map has an iterator unless a script removed it: an unmodified one is asked nothing
    const collectionIterates = (v) => plainCollection(v) || !!v[SymbolIterator];
    // Vitest's iterableEquality for two objects that both have an iterator and are not arrays: the same constructor
    // first, before its own stack, which checks the actual side alone; then, for two String objects, the comparison
    // iterableStringsEqual makes; for two Sets or two Maps, the same size and members or entries in any order; for any
    // other two, the same size when the actual one has a size, the same values from their iterators in order, and
    // then their own entries. A Set or Map never equals another kind of object, nor a typed array one of another kind.
    // Every value and entry compares through a fresh equals, so with an empty path, with the loose key check, under
    // toStrictEqual too, which keeps its type and sparse-array checks there
    // the keys Vitest's iterableEquality reads to recognise an Immutable.js collection: an unordered Set or keyed one
    // with a size compares as a Set or Map does, and an ordered one or a record compares no own entries
    const IMMUTABLE_KEYED = '@@__IMMUTABLE_KEYED__@@', IMMUTABLE_SET = '@@__IMMUTABLE_SET__@@';
    const IMMUTABLE_LIST = '@@__IMMUTABLE_LIST__@@', IMMUTABLE_ORDERED = '@@__IMMUTABLE_ORDERED__@@';
    const IMMUTABLE_RECORD = '@@__IMMUTABLE_RECORD__@@';
    const immutableSet = (v) => !!(v[IMMUTABLE_SET] && !v[IMMUTABLE_ORDERED]);
    const immutableKeyed = (v) => !!(v[IMMUTABLE_KEYED] && !v[IMMUTABLE_ORDERED]);
    const immutableOrdered = (v) => !!(v[IMMUTABLE_LIST] || (v[IMMUTABLE_KEYED] && v[IMMUTABLE_ORDERED]) ||
      (v[IMMUTABLE_SET] && v[IMMUTABLE_ORDERED]) || v[IMMUTABLE_RECORD]);
    // how Vitest's iterableEquality goes on after the constructors and its stack: when a's size is not undefined, a's
    // size read again against b's (-1 when they differ), then a Set's rule (1) when a's tag is Set's or it is an
    // unordered Immutable.js set, a Map's (2) when its tag is Map's or it is an unordered keyed collection, else 0, the
    // values in order. The rule goes by the tag, not the slot, so a Set with another tag compares in order. An
    // unmodified typed array (aPlain, bPlain) is asked nothing: it has no size
    function sizeRule(a, b, aPlain, bPlain) {
      if (aPlain || a.size === undefined) return 0;
      if (a.size !== (bPlain ? undefined : b.size)) return -1;
      if (ObjectPrototypeToString(a) === '[object Set]' || immutableSet(a)) return 1;
      if (ObjectPrototypeToString(a) === '[object Map]' || immutableKeyed(a)) return 2;
      return 0;
    }
    function iterablesEqual(a, b, ak, bk, aKind, bKind, strict, run) {
      const top = iterSparse(run);
      if (ak === 0 && bk === 0 && (isPlainString(a) || isPlainString(b))) {
        if (run.sub && isStringProto(a) && isStringObj(a) && isStringProto(b) && isStringObj(b))
          return partialEqual(a, b, run.sub.pairs, null, null, false);
        const iters = { a, b, next: run.iters, sparse: top };
        const values = { iters, sparse: top, types: run.types, sub: undefined, plain: false };
        // Vitest compares the entries as arrays through equals without its strict flag: with the strict key
        // check only while toStrictEqual's sparseArrayEquality is among the testers to take them, so not below
        // an array that used it
        const entries = top ? { iters, sparse: false, types: run.types, sub: undefined, plain: false } : values;
        let taint, visits;
        const paired = (x, y) => {
          const known = tainting(pairedIterable(run.iters, x, y));
          if (known !== undefined) return known;
          if (remembered(x, y, strict, run, run.sparse)) return true;
          taint = equalTaint;
          visits = ++equalVisits;
          return undefined;
        };
        if (!iterableStringsEqual(a, b, paired, (x, y) => deepEqual(x, y, false, null, values),
          (x, y) => deepEqual(x, y, top, null, entries), top)) return false;
        if (visits !== undefined) remember(a, b, strict, run, run.sparse, taint, visits);
        return true;
      }
      if (run.sub && (ak !== 0 || bk !== 0)) return ak === bk && partialEqual(a, b, run.sub.pairs, null, null, false);
      if (a.constructor !== b.constructor) return false;
      if (ak !== bk || aKind !== bKind) return false;
      // two unmodified Sets or Maps take their kind's rule, asked nothing; any other pair is read live (sizeRule)
      if (ak !== 0 && plainCollection(a) && plainCollection(b)) return collectionsEqual(a, b, ak, strict, run);
      const paired = pairedIterable(run.iters, a, b);
      if (paired !== undefined) {
        equalTaint++;
        return paired;
      }
      const sparse = run.sparse;
      if (remembered(a, b, top, run, sparse)) return true;
      const taint = equalTaint, visits = ++equalVisits;
      // an unmodified typed array is asked nothing: neither its size nor its iterator, which yields its elements
      const aPlain = aKind !== undefined && isPlainTyped(a), bPlain = bKind !== undefined && isPlainTyped(b);
      const rule = sizeRule(a, b, aPlain, bPlain);
      if (rule < 0) return false;
      const iters = { a, b, next: run.iters, sparse: top };
      const inner = { iters, sparse: top, types: run.types, sub: undefined, plain: false };
      if (rule !== 0) {
        const same = (x, y) => deepEqual(x, y, false, null, inner);
        if (!(rule === 1 ? setsEqual(a, b, false, false, same, taintHeld) : mapsEqual(a, b, false, false, same, taintHeld)))
          return false;
        remember(a, b, top, run, sparse, taint, visits);
        return true;
      }
      // two unmodified typed arrays: their elements, which Vitest compares before it reads any entry; their index
      // entries then hold the same elements, so entriesEqual skips them, unless the received one has a named entry,
      // whose getter could write the expected one's elements before Vitest reads them again
      let aKeys = null, shared = 0;
      if (aPlain && bPlain) {
        const n = taLength(a);
        if (n !== taLength(b)) return false;
        for (let i = 0; i < n; i++) if (!ObjectIs(a[i], b[i])) return false;
        aKeys = keysOf(a);
        if (aKeys.length === n) shared = n;
      } else {
        // Vitest asks the expected side for its iterator first, then walks the actual one's
        const bIterator = bPlain ? typedValues(b) : b[SymbolIterator]();
        for (const x of aPlain ? { __proto__: null, [SymbolIterator]: () => typedValues(a) } : a) {
          const next = bIterator.next();
          if (next.done || !deepEqual(x, next.value, false, null, inner)) return false;
        }
        if (!bIterator.next().done) return false;
      }
      // then Object.entries(a) against Object.entries(b), as arrays through a fresh equals that sparseArrayEquality
      // leaves, with the pair on its stack; the keys are listed after the iterator ran. An error's stack is incidental
      const errors = isError(a) && isError(b);
      const entryKeys = (o) => (errors ? filterList(keysOf(o), (k) => k !== 'stack') : keysOf(o));
      const entries = { iters, sparse: false, types: run.types, sub: run.sub, plain: false };
      if (!(aPlain && bPlain) && immutableOrdered(a)) {
        remember(a, b, top, run, sparse, taint, visits);
        return true;
      }
      if (!entriesEqual(a, b, aKeys !== null ? aKeys : entryKeys(a), entryKeys, shared, top,
        (x, y) => deepEqual(x, y, top, null, entries))) return false;
      remember(a, b, top, run, sparse, taint, visits);
      return true;
    }
    // an iterator over an unmodified typed array's elements, which asks it nothing
    function typedValues(v) {
      let i = 0;
      return { __proto__: null, next: () => (i < taLength(v) ? { done: false, value: v[i++] } : { done: true, value: undefined }) };
    }
    // Two Sets or two Maps, of kind ak: the same size, then every member or entry as Vitest's iterableEquality matches
    // them (setsEqual, mapsEqual). An unmodified one is read through the captured intrinsics; any other one is read
    // live, its size, has, get and iterator, as Vitest reads them
    function collectionsEqual(a, b, ak, strict, run) {
      if (run.sub) return partialEqual(a, b, run.sub.pairs, null, null, false);
      const paired = pairedIterable(run.iters, a, b);
      if (paired !== undefined) {
        equalTaint++;
        return paired;
      }
      // (in a plain comparison, one whose iterator a script removed is read through the intrinsics too)
      const aPlain = plainCollection(a) || !collectionIterates(a), bPlain = plainCollection(b) || !collectionIterates(b);
      if ((aPlain ? sizeOf(a) : a.size) !== (bPlain ? sizeOf(b) : b.size)) return false;
      if (remembered(a, b, strict, run, run.sparse)) return true;
      const taint = equalTaint, visits = ++equalVisits;
      const top = iterSparse(run);
      const inner = { iters: { a, b, next: run.iters, sparse: top }, sparse: top, types: run.types, sub: undefined, plain: run.plain };
      // iterableEquality compares members, keys and values through equals without its strict flag: the loose key
      // check, under toStrictEqual too, which keeps its type and sparse-array checks there
      const same = (x, y) => deepEqual(x, y, false, null, inner);
      if (!(ak === 1 ? setsEqual(a, b, aPlain, bPlain, same, taintHeld) : mapsEqual(a, b, aPlain, bPlain, same, taintHeld)))
        return false;
      remember(a, b, strict, run, run.sparse, taint, visits);
      return true;
    }
    // an object a Set or Map holds on both sides is not walked, so the memo cannot keep the pair above it
    const taintHeld = (x) => { if (isObject(x)) equalTaint++; };
    // what Vitest's iterableEquality compares: an object with an iterator that is not an array
    const isIterableKind = (v) => (collectionKind(v) !== 0 && collectionIterates(v)) ||
      (typeof v === 'object' && !isArray(v) && (isPlainString(v) || iterates(v, typedKind(v))));
    // f for each member of a Set, or each entry of a Map as [key, value], until f returns false: an unmodified one's
    // through the captured intrinsics, any other one's from its iterator, read live
    function eachOf(v, plain, ak, f) {
      if (plain) {
        const list = ak === 1 ? setMembers(v) : mapEntries(v);
        for (let i = 0; i < list.length; i++) if (f(list[i]) === false) return false;
        return true;
      }
      for (const x of v) if (f(x) === false) return false;
      return true;
    }
    // every actual member must be held by the expected Set or equal some expected member, which may match several, as
    // in Vitest's iterableEquality: a member the expected Set does not hold is compared with every expected member, even
    // after one matched, and the first member that matches none ends the comparison
    function setsEqual(a, b, aPlain, bPlain, same, held) {
      const ys = bPlain ? setMembers(b) : null;
      return eachOf(a, aPlain, 1, (x) => {
        if (bPlain ? apply(setHas, b, [x]) : b.has(x)) {
          // an object both Sets hold is not walked, as an identical pair is not
          held(x);
          return true;
        }
        let found = false;
        if (ys !== null) for (let j = 0; j < ys.length; j++) { if (same(x, ys[j])) found = true; }
        else for (const y of b) if (same(x, y)) found = true;
        return found;
      });
    }
    // every actual entry must match the expected entry under its key or some expected entry on key and value, as in
    // Vitest's iterableEquality: once the entry under its key fails, every expected entry's key is compared, even after
    // one matched, and the value of each whose key matched
    function mapsEqual(a, b, aPlain, bPlain, same, held) {
      const ys = bPlain ? mapEntries(b) : null;
      return eachOf(a, aPlain, 2, (x) => {
        const k = x[0], v = x[1];
        if (bPlain ? apply(mapHas, b, [k]) : b.has(k)) {
          held(k);
          if (same(v, bPlain ? apply(mapGet, b, [k]) : b.get(k))) return true;
        }
        let found = false;
        const tryEntry = (y) => { if (same(k, y[0]) && same(v, y[1])) found = true; };
        if (ys !== null) for (let j = 0; j < ys.length; j++) tryEntry(ys[j]);
        else for (const y of b) tryEntry(y);
        return found;
      });
    }

    // toMatchObject: the expected shape describes a subset of the actual value's keys, own or inherited from a
    // prototype other than Object.prototype (Vitest's and Jest's hasPropertyInObject), so an accessor a class or an
    // interface defines on its prototype, such as DOMException's name, counts. As there, the walk goes through objects
    // only: a function in the prototype chain ends it, and a received function, primitive, null or undefined never
    // gets here (partialWalk's checks)
    const ObjectPrototype = Object.prototype;
    function hasPropertyInObject(o, k) {
      if (ObjectPrototypeHasOwnProperty(o, k)) return true;
      for (let p = ObjectGetPrototypeOf(o); p !== null && typeof p === 'object' && p !== ObjectPrototype; p = ObjectGetPrototypeOf(p))
        if (ObjectPrototypeHasOwnProperty(p, k)) return true;
      return false;
    }
    function hasShape(shapes, v) {
      for (let c = shapes; c !== null; c = c.next) if (c.value === v) return true;
      return false;
    }
    // whether received iterable a is under comparison: undefined if not, else whether it is paired with b there, as
    // Vitest's iterableEquality answers from its stack
    function pairedIterable(iterablePairs, a, b) {
      for (let c = iterablePairs; c !== null; c = c.next) if (c.a === a) return c.b === b;
      return undefined;
    }
    // for a pair whose cycle check has already run
    const unpaired = () => undefined;
    // shapeMemo holds, for one toMatchObject or snapshot comparison, received objects that matched an expected object,
    // with the iterables under comparison where that walk began, in a walk that answered no cycle check from the path
    // and walked every object below the pair (shapeHits counts what breaks that: a shape object, an array or an
    // iterable met again, and an object a Set or Map holds on both sides or an array on both sides, which is matched
    // unwalked). Met again with
    // the same iterables under comparison, such a pair's answer does not depend on the path, so a shape that shares
    // one sub-object under many keys is matched once per pair, not once per path, inside a member's walk too
    let shapeMemo = null, shapeHits = 0;
    // toMatchObject and a snapshot's property shape both compare as Vitest's equals(a, b, [iterableEquality,
    // subsetEquality]) does, so a snapshot's shape finds a key as toMatchObject does, never on Object.prototype
    function partialMatch(a, b) {
      const saved = shapeMemo;
      shapeMemo = new WeakMapCtor();
      try {
        return withKinds(partialEqual, a, b, null, null, null, false);
      } finally {
        shapeMemo = saved;
      }
    }
    // The walk follows Vitest's equals(a, b, [iterableEquality, subsetEquality]). iterablePairs lists the Sets, Maps
    // and String objects under comparison, arrayPairs the arrays since the last key or member, and activeShapes the
    // shape objects that expected keys reached on the current path, each node also keeping the iterablePairs the walk
    // had where its keys began (root): Vitest's subsetEquality compares every key with the testers it began with, so
    // the iterables met since then are forgotten there. member is true for a Set member, a Map key or value, and a
    // String object's entry value, and for the elements of an array among them: Vitest's iterableEquality hands those
    // to its other testers before itself, so an expected object with keys there, a String object or a typed array
    // included, is matched as a shape of its keys rather than as an iterable. A shape walk that began at such a member
    // has a root: below its keys a Set's, Map's or String object's members start shape walks of their own, and its
    // full comparison once a cycle closes still matches those members as shapes, as Vitest's does
    function partialEqual(a, b, iterablePairs, arrayPairs, activeShapes, member) {
      // two primitives (null and undefined among them) meet no matcher, iterable, error or shape below and reach
      // partialWalk's last step, .toEqual()'s comparison: they go there at once, most pairs of a large structure being
      // such pairs
      if ((a === null || (typeof a !== 'object' && typeof a !== 'function')) &&
          (b === null || (typeof b !== 'object' && typeof b !== 'function'))) return looseEquals(a, b);
      // a script's matcher on one side answers first, with toMatchObject's testers, as in Vitest's eq. With a matcher
      // on each side, two of the library's compare in full below, and any other two as other objects do, as Vitest's
      // testers then go on. (isAsymmetric written out, as in deepEqual)
      const as = a !== null && typeof a === 'object' && 'asymmetricMatch' in a &&
        ObjectPrototypeToString(a.asymmetricMatch) === '[object Function]';
      const bs = b !== null && typeof b === 'object' && 'asymmetricMatch' in b &&
        ObjectPrototypeToString(b.asymmetricMatch) === '[object Function]';
      const am = isAsym(a), bm = isAsym(b);
      if (!am && !bm && as !== bs) {
        shapeHits++;
        const r = scriptMatch(as ? a : b, as ? b : a, [iterableEquality, subsetEquality]);
        if (r !== undefined) return r;
      }
      const bError = isError(b);
      // two objects that both have an iterator and are not arrays meet Vitest's iterableEquality, the first of
      // toMatchObject's testers; among the members (member), only where the expected value is no shape of keys for
      // subsetEquality, which comes before iterableEquality there (an error, a Date, a Set or a Map). Two unmodified
      // Sets or Maps and two String objects go on to partialWalk; any other two to partialIterable, which reads a
      // modified Set's or Map's size and tag live, as Vitest does (sizeRule)
      const iterable = (!member || !isShapeObject(b)) && isObject(a) && isObject(b) && typeof a === 'object' &&
        typeof b === 'object' && !isArray(a) && !isArray(b) && hasIter(a, collectionKind(a), typedKind(a)) &&
        hasIter(b, collectionKind(b), typedKind(b));
      const ck = iterable ? collectionKind(a) : 0;
      if (iterable && !(ck !== 0 && ck === collectionKind(b) && plainCollection(a) && plainCollection(b)) &&
          !(isStringProto(a) && isStringObj(a) && isStringProto(b) && isStringObj(b)))
        return partialIterable(a, b, iterablePairs, activeShapes !== null && activeShapes.root !== null ? null : activeShapes);
      // two errors that are not both iterables meet Vitest's isErrorEqual, which compares their copies as a shape
      if (!iterable && bError && isError(a)) return partialError(a, b, iterablePairs, arrayPairs, activeShapes, member);
      // a matcher on one side compares as Vitest's asymmetricMatch(other, customTesters) does with toMatchObject's
      // testers: objectContaining and arrayContaining call equals(sample, other, [iterableEquality, subsetEquality]),
      // so each sample value is the received side there and the value it meets the shape (an expected matcher's
      // sample may hold keys its received value lacks, and not the reverse); toBeOneOf, which reads no tester,
      // compares in full below
      if (am !== bm && !(am ? bs : as)) {
        const m = am ? a : b;
        if (!specOf(m).ownEquality) {
          let compared = false;
          const result = asymMatch(m, am ? b : a, (x, y) => {
            compared = true;
            return matcherSubset(x, y, iterablePairs, activeShapes, member);
          });
          if (compared) shapeHits++;
          return result;
        }
      }
      // a matcher of the library's received beside a script's expected: Vitest's subsetEquality takes the script's as a
      // shape of its own keys, which one without keys is of any object. The other way round the two differ, as in
      // deepEqual, the script's object lacking the keys of Vitest's matcher
      if (am !== bm && (am ? bs : as))
        return am ? partialWalk(a, b, iterablePairs, arrayPairs, activeShapes, member) : false;
      // what a shape cannot describe a subset of compares in full: two matchers, toBeOneOf, errors, Dates and a Set or
      // Map that meets no iterableEquality (one side has no iterator), with the iterables under comparison on
      // iterableEquality's stack. A typed array without an iterator is a shape of its
      // keys, as any other object is
      if (am || bm || bError || isDateProto(b) || (!iterable && isObject(b) && collectionKind(b) !== 0))
        return iterablePairs === null ? looseEquals(a, b) :
          equalsFresh(a, b, false, { iters: iterablePairs, sparse: false, types: false, sub: undefined, plain: false });
      if (member || shapeMemo === null || !isObject(a) || !isObject(b))
        return partialWalk(a, b, iterablePairs, arrayPairs, activeShapes, member);
      const known = WeakMapPrototypeGet(shapeMemo, a);
      if (known !== undefined && known.b === b && known.pairs === iterablePairs) return true;
      const hits = shapeHits;
      const memo = shapeMemo;
      const matched = partialWalk(a, b, iterablePairs, arrayPairs, activeShapes, member);
      if (matched && hits === shapeHits) WeakMapPrototypeSet(memo, a, { b, pairs: iterablePairs });
      return matched;
    }
    // one comparison a matcher in toMatchObject's walk makes: its sample's value x against the value y it meets, x as
    // the received side, through a fresh equals as Vitest's (no arrays on the path) that keeps the testers it was
    // handed: the iterables under comparison, the shape objects on the path and whether it sits among a Set's, Map's
    // or String object's members. matcherPairs lists the pairs such comparisons have under way: a sample that leads
    // back to its matcher and a value that leads back to the same pair would start that comparison again for ever
    // (Vitest's overflows its stack), so a pair met again there matches, as a pair met again on a path matches its
    // partner
    let matcherPairs = null;
    function matcherSubset(x, y, iterablePairs, activeShapes, member) {
      for (let c = matcherPairs; c !== null; c = c.next) if (c.a === x && c.b === y) return true;
      const saved = matcherPairs;
      matcherPairs = { a: x, b: y, next: saved };
      try {
        return partialEqual(x, y, iterablePairs, null, activeShapes, member);
      } finally {
        matcherPairs = saved;
      }
    }
    // two objects with an iterator in toMatchObject's walk, other than two Sets, two Maps or two String objects (a
    // typed array, an error, any other iterable, or a Set or Map beside another kind, which differ), by Vitest's iterableEquality with subsetEquality among its testers: the
    // constructors first, read even on an unmodified pair, as an own constructor can tell two of one kind apart there,
    // and before the pair is judged unmodified, as a constructor getter can install an iterator; then the size when the
    // received one has one, the values from their iterators in order, and the entries listed only after the iterator
    // has run, as Object.entries lists them, each value compared as a member, so an expected object there describes a
    // subset of the received one. An unmodified typed array is asked nothing: its elements are compared as its
    // iterator would yield them, and its index entries, which then hold the same elements, are not read again
    function partialIterable(a, b, iterablePairs, memberShapes) {
      if (a.constructor !== b.constructor) return false;
      const aKind = typedKind(a), bKind = typedKind(b);
      if (aKind !== bKind || collectionKind(a) !== collectionKind(b)) return false;
      const paired = pairedIterable(iterablePairs, a, b);
      if (paired !== undefined) {
        shapeHits++;
        return paired;
      }
      const aPlain = aKind !== undefined && isPlainTyped(a), bPlain = bKind !== undefined && isPlainTyped(b);
      const rule = sizeRule(a, b, aPlain, bPlain);
      if (rule < 0) return false;
      const next = { a, b, next: iterablePairs };
      const entry = (x, y) => partialEqual(x, y, next, null, memberShapes, true);
      if (rule !== 0) {
        const held = (x) => { if (isObject(x)) shapeHits++; };
        return rule === 1 ? setsEqual(a, b, false, false, entry, held) : mapsEqual(a, b, false, false, entry, held);
      }
      let aKeys = null, shared = 0;
      if (aPlain && bPlain) {
        const n = taLength(a);
        if (n !== taLength(b)) return false;
        for (let i = 0; i < n; i++) if (!ObjectIs(a[i], b[i])) return false;
        aKeys = keysOf(a);
        if (aKeys.length === n) shared = n;
      } else {
        const bIterator = bPlain ? typedValues(b) : b[SymbolIterator]();
        for (const x of aPlain ? { __proto__: null, [SymbolIterator]: () => typedValues(a) } : a) {
          const nextB = bIterator.next();
          if (nextB.done || !entry(x, nextB.value)) return false;
        }
        if (!bIterator.next().done) return false;
      }
      // an error's stack is incidental
      const errors = isError(a) && isError(b);
      const entryKeys = (o) => (errors ? filterList(keysOf(o), (k) => k !== 'stack') : keysOf(o));
      if (!(aPlain && bPlain) && immutableOrdered(a)) return true;
      return entriesEqual(a, b, aKeys !== null ? aKeys : entryKeys(a), entryKeys, shared, false, entry);
    }
    // Vitest's isObjectWithKeys: an object subsetEquality takes as a shape of its keys, which an array, an error, a
    // Date, a Set and a Map are not (the last three by their prototype chain, as instanceof finds them)
    const isShapeObject = (v) => isObject(v) && !isError(v) && !isArray(v) && !isDateProto(v) &&
      !hasPrototype(v, SetPrototype) && !hasPrototype(v, MapPrototype);
    // Vitest's isErrorEqual under toMatchObject's testers: the class, then the name and the message by ===, the cause
    // when the expected error's is not undefined, two AggregateErrors' errors, then { ...a } against { ...b }, which its
    // subsetEquality matches as a shape: each of the expected copy's own enumerable string keys must be the received
    // copy's, its value matched as a shape, so the received error may hold keys, symbols among them, that the expected
    // one does not. The expected error and its cause join no path of shapes, as they are no shape's key values. The
    // pair joins the path arrays are on (arrayPairs), as Vitest's eq puts two errors on its stacks before isErrorEqual
    // compares their causes and errors: an error met again there equals only the partner it was paired with, so a
    // cause or an AggregateError's errors that hold the error itself end the walk. Among the members of an iterable
    // (member) the cause and the rest compare with the members' testers, subsetEquality before iterableEquality
    function partialError(a, b, iterablePairs, arrayPairs, activeShapes, member) {
      // Vitest's testers leave an error to eq, whose Object.is comes first: an error matches itself, whatever its
      // name, message or getters
      if (a === b) {
        shapeHits++;
        return true;
      }
      const paired = pathPair(arrayPairs, a, b);
      if (paired !== undefined) {
        shapeHits++;
        return paired;
      }
      if (ObjectPrototypeToString(a) !== ObjectPrototypeToString(b) || a.name !== b.name || a.message !== b.message)
        return false;
      const next = { a, b, next: arrayPairs };
      if (b.cause !== undefined && !partialEqual(a.cause, b.cause, iterablePairs, next, activeShapes, member)) return false;
      if (AggregateErrorPrototype !== null && hasPrototype(a, AggregateErrorPrototype) &&
          hasPrototype(b, AggregateErrorPrototype) && !partialEqual(a.errors, b.errors, iterablePairs, next, activeShapes, member))
        return false;
      const copy = ownCopy(a);
      return partialEqual(copy, ownCopy(b), iterablePairs, next, activeShapes, member);
    }
    function partialWalk(a, b, iterablePairs, arrayPairs, activeShapes, member) {
      // a member's shape walk is its own once the walk it is in began at a member (see above)
      const memberShapes = activeShapes !== null && activeShapes.root !== null ? null : activeShapes;
      if (isSet(b) || isMap(b)) {
        // two Sets or two Maps meet Vitest's iterableEquality with subsetEquality among its testers: the same
        // constructor, then the same size, then every received member or entry must match some expected one by the
        // subset rule, which tries every expected member, or every expected entry's key and the value of each whose key
        // matched (setsEqual, mapsEqual)
        const sets = isSet(b);
        if (!(sets ? isSet(a) : isMap(a))) return false;
        if (a.constructor !== b.constructor) return false;
        const paired = pairedIterable(iterablePairs, a, b);
        if (paired !== undefined) {
          shapeHits++;
          return paired;
        }
        const aPlain = plainCollection(a), bPlain = plainCollection(b);
        if ((aPlain ? sizeOf(a) : a.size) !== (bPlain ? sizeOf(b) : b.size)) return false;
        const next = { a, b, next: iterablePairs };
        const same = (x, y) => partialEqual(x, y, next, null, memberShapes, true);
        const held = (x) => { if (isObject(x)) shapeHits++; };
        return sets ? setsEqual(a, b, aPlain, bPlain, same, held) : mapsEqual(a, b, aPlain, bPlain, same, held);
      }
      // outside a member, two String objects with an iterator meet Vitest's iterableEquality, which runs before its
      // subset check: each entry's value is compared as a member (the prototype check first, so a plain object throws
      // nothing), and the pair joins the iterables under comparison, as a Set's does
      if (!member && isStringProto(b) && isStringObj(b) && isStringProto(a) && isStringObj(a) &&
          hasIterator(a) && hasIterator(b)) {
        const paired = pairedIterable(iterablePairs, a, b);
        if (paired !== undefined) {
          shapeHits++;
          return paired;
        }
        const next = { a, b, next: iterablePairs };
        const entry = (x, y) => partialEqual(x, y, next, null, memberShapes, true);
        return iterableStringsEqual(a, b, unpaired, entry, entry, false);
      }
      if (isArray(a) && isArray(b)) {
        // arrays stay whole: every element is described, each one partially. No tester of Vitest's takes two arrays,
        // so its eq answers Object.is before its cycle check; an identical array is matched unwalked (see shapeMemo)
        if (a === b) {
          shapeHits++;
          return true;
        }
        // subsetEquality takes no array, so Vitest's eq compares two arrays: their Object.prototype.toString class first,
        // so an array with a tag of its own never matches another, then its cycle check, the length, and its loose key
        // step (keysEqual) over every own enumerable key, named ones included, so neither side may hold a named key the
        // other lacks: an undefined element matches only an undefined one, even where a shape without keys or an
        // asymmetric matcher would match undefined, and every element of both is read before any is compared
        if (ObjectPrototypeToString(a) !== ObjectPrototypeToString(b)) return false;
        const paired = pathPair(arrayPairs, a, b);
        if (paired !== undefined) {
          shapeHits++;
          return paired;
        }
        const length = a.length;
        if (length !== b.length) return false;
        const next = { a, b, next: arrayPairs };
        return keysEqual(a, b, keysOf(a), false,
          (x, y) => partialEqual(x, y, iterablePairs, next, activeShapes, member), null, null, length);
      }
      // an object shape may describe an array, an array shape only an array
      if (isArray(b)) return false;
      // a function is not a shape, and a shape names no key of one, as in Vitest (its subsetEquality takes an object
      // for a shape, and its hasPropertyInObject finds nothing on a function): an expected function is left to the
      // full comparison below, which matches it only with itself. Nor does a shape name a key of a primitive, null or
      // undefined, whatever the primitive's wrapper holds: like a received function, any of these matches a shape
      // without keys only, as subsetEquality's every() over no keys is true for any received value. The one exception
      // is a received function's key below a shape object already under comparison, which subsetEquality compares in
      // full without asking hasPropertyInObject
      if (isObject(b) && typeof b !== 'function') {
        const keys = keysOf(b), holder = a !== null && (typeof a === 'object' || typeof a === 'function');
        const root = activeShapes !== null ? activeShapes.root : iterablePairs;
        for (let i = 0; i < keys.length; i++) {
          const k = keys[i];
          // the expected value is read before its key is looked for, as subsetEquality reads it: a getter on the shape
          // runs, and what it throws propagates, whatever the received value has. No later key is read after a miss
          const expected = b[k];
          // a primitive, null or undefined holds no key. Below a shape object already under comparison Vitest reads
          // the key off a received null or undefined and throws a TypeError; that gives no verdict, so the miss is
          // reported as anywhere else, which is the verdict Vitest's walk gives a primitive there
          if (!holder) return false;
          const track = expected !== null && typeof expected === 'object';
          // once an expected key reaches a shape object already under comparison on this path, compare the pair in full
          // as Vitest's subsetEquality does with seenReferences; sibling keys get the parent path back, and every key
          // the iterables under comparison where the keys began
          if (track && hasShape(activeShapes, expected)) {
            shapeHits++;
            if (!equalsFresh(a[k], expected, false,
              root !== null ? { iters: root, sparse: false, types: false, sub: { pairs: root } } : LOOSE_RUN))
              return false;
            continue;
          }
          if (typeof a === 'function' || !hasPropertyInObject(a, k) ||
              !partialEqual(a[k], expected, root, null,
                track ? { value: expected, next: activeShapes, root } : activeShapes, false))
            return false;
        }
        return true;
      }
      return looseEquals(a, b);
    }

    // ---------------- the equals an expect.extend matcher is given ----------------
    // A matcher added with expect.extend gets Vitest's equals(a, b, customTesters, strictCheck) as this.equals, and its
    // iterableEquality and subsetEquality testers in this.utils. The comparison above builds in the testers that each
    // of the library's own matchers passes; this one is Vitest's eq as written, with whatever testers the script passes.
    // At each pair a matcher on one side decides first. Then each tester is called in turn, with { equals } as this,
    // the pair and the testers, and its first answer other than undefined is the answer. Then the pair compares by its
    // class as above (boxed primitives, Dates, RegExps, Temporal values, errors) and last by its own enumerable keys.
    // With no tester a Set, Map or typed array is just such an object, so any two Sets or any two Maps are equal, as in
    // Vitest. strictCheck counts a key holding undefined and tells a hole from undefined; the testers' own comparisons
    // do not inherit it. stack lists the pairs of objects on the current path, as eq's aStack and bStack do.
    // The class comparison below repeats deepEqual's: a change to one (#3251) is made to both.
    function extendEquals(a, b, customTesters, strictCheck) {
      return withKinds(testerEq, a, b, null, customTesters || [], !!strictCheck);
    }
    ObjectDefineProperty(extendEquals, 'name', { __proto__: null, value: 'equals', configurable: true });
    function testerEq(a, b, stack, testers, strict) {
      const as = isAsymmetric(a), bs = isAsymmetric(b);
      const am = isAsym(a), bm = isAsym(b);
      // a script's matcher on one side answers with the testers it is given (scriptMatch); with a matcher on each side
      // the comparison goes on, two of the library's comparing below, after the testers
      if (!am && !bm && as !== bs) {
        const r = scriptMatch(as ? a : b, as ? b : a, testers);
        if (r !== undefined) return r;
      }
      // a matcher of the library's on one side (two are compared below, after the testers). asymmetricMatch(other,
      // customTesters): objectContaining and arrayContaining compare with the testers, through a fresh equals without
      // the strict key check; toBeOneOf through a fresh .toEqual() comparison, as everywhere
      if (am !== bm && !(am ? bs : as)) {
        const m = am ? a : b;
        const own = specOf(m).ownEquality;
        return asymMatch(m, am ? b : a, own ? plainEquals : (x, y) => extendEquals(x, y, testers));
      }
      for (let i = 0; i < testers.length; i++) {
        const r = apply(testers[i], { equals: extendEquals }, [a, b, testers]);
        if (r !== undefined) return r;
      }
      // a matcher of the library's beside a script's, which no tester decided, differs from it, as in deepEqual
      if (am !== bm) return false;
      // two matchers compare as the objects they are in Vitest: of the same kind and polarity with equal samples. An
      // expect.extend matcher's family stands for its class, which only toStrictEqual's type check reads, so this
      // comparison, which has none, takes any two families as equal and never shows them to a tester. The pair goes
      // on the stack as two objects do, so two matchers met again in their own samples are a cycle (#3276)
      if (am && bm) {
        if (a === b) return true;
        const paired = pathPair(stack, a, b);
        if (paired !== undefined) return paired;
        const below = { a, b, next: stack };
        return specOf(a).equivalent(specOf(b), (x, y) =>
          (WeakMapPrototypeGet(matcherFamilies, x) === true && WeakMapPrototypeGet(matcherFamilies, y) === true) ||
          testerEq(x, y, below, testers, strict));
      }
      urlInstanceReads(a, b);
      if (isURL && isURL(a) && isURL(b)) return urlHref(a) === urlHref(b);
      if (ObjectIs(a, b)) return true;
      if (a === null || b === null) return false;
      const className = ObjectPrototypeToString(a);
      if (className !== ObjectPrototypeToString(b)) return false;
      switch (className) {
        case '[object Boolean]':
        case '[object String]':
        case '[object Number]':
          if (typeof a !== typeof b) return false;
          if (typeof a !== 'object' && typeof b !== 'object') return ObjectIs(a, b);
          return ObjectIs(boxValue(a, className), boxValue(b, className));
        case '[object Date]': {
          const numA = dateNumber(a), numB = dateNumber(b);
          return numA === numB || (NumberIsNaN(numA) && NumberIsNaN(numB));
        }
        case '[object RegExp]':
          return regExpSourceOf(a) === regExpSourceOf(b) && regExpFlagsOf(a) === regExpFlagsOf(b);
        case '[object Temporal.Instant]':
        case '[object Temporal.ZonedDateTime]':
        case '[object Temporal.PlainDateTime]':
        case '[object Temporal.PlainDate]':
        case '[object Temporal.PlainTime]':
        case '[object Temporal.PlainYearMonth]':
        case '[object Temporal.PlainMonthDay]':
          return a.equals(b);
        case '[object Temporal.Duration]':
          return a.toString() === b.toString();
      }
      if (typeof a !== 'object' || typeof b !== 'object') return false;
      const paired = pathPair(stack, a, b);
      if (paired !== undefined) return paired;
      const below = { a, b, next: stack };
      if (className === '[object Array]' && a.length !== b.length) return false;
      if (isError(a) && isError(b)) return errorsEqualWith(a, b, below, testers, strict);
      const aKeys = extendKeys(a, strict);
      let size = aKeys.length;
      if (extendKeys(b, strict).length !== size) return false;
      // the last key first, as eq walks them; the answer is the first key's, as a tester gave it
      let result = true;
      while (size--) {
        const k = aKeys[size];
        result = hasExtendKey(b, k, strict) && testerEq(a[k], b[k], below, testers, strict);
        if (!result) return false;
      }
      return result;
    }
    // eq's hasKey: an own key, which loosely must hold something other than undefined
    const hasExtendKey = (o, k, strict) => ObjectPrototypeHasOwnProperty(o, k) && (strict || o[k] !== undefined);
    // eq's keys: the own enumerable string keys hasKey accepts, then the own enumerable symbols, whatever they hold
    function extendKeys(o, strict) {
      const out = filterList(keysOf(o), (k) => hasExtendKey(o, k, strict));
      const symbols = getOwnPropertySymbols(o);
      for (let i = 0; i < symbols.length; i++) {
        const d = getOwnPropertyDescriptor(o, symbols[i]);
        if (d !== undefined && d.enumerable) append(out, symbols[i]);
      }
      return out;
    }
    // Vitest's isErrorEqual: the class, name and message, the cause when the expected error has one, an
    // AggregateError's errors, then the own enumerable properties, copied as a spread copies them
    function errorsEqualWith(a, b, stack, testers, strict) {
      let result = ObjectPrototypeToString(a) === ObjectPrototypeToString(b) && a.name === b.name && a.message === b.message;
      if (typeof b.cause !== 'undefined') result = result && testerEq(a.cause, b.cause, stack, testers, strict);
      if (AggregateErrorPrototype !== null && hasPrototype(a, AggregateErrorPrototype) && hasPrototype(b, AggregateErrorPrototype))
        result = result && testerEq(a.errors, b.errors, stack, testers, strict);
      return result && testerEq(spreadCopy(a), spreadCopy(b), stack, testers, strict);
    }
    function spreadCopy(o) {
      const copy = {}, keys = Reflect.ownKeys(o);
      for (let i = 0; i < keys.length; i++) {
        const d = getOwnPropertyDescriptor(o, keys[i]);
        if (d !== undefined && d.enumerable) put(copy, keys[i], o[keys[i]]);
      }
      return copy;
    }
    // A Set or Map whose own prototype is the realm's and that overrides none of what the testers call is read through
    // the captured intrinsics, so a script that replaces Set.prototype's or Map.prototype's methods or iterator changes
    // nothing here; any other one is read live, as Vitest reads it. An own Symbol.toStringTag makes it another one too,
    // as its tag chooses whether it compares without order (sizeRule).
    const COLLECTION_READS = [SymbolIterator, 'size', 'has', 'get', 'constructor', Symbol.toStringTag];
    function plainCollection(v) {
      const proto = isSet(v) ? SetPrototype : isMap(v) ? MapPrototype : null;
      if (proto === null || ObjectGetPrototypeOf(v) !== proto) return false;
      for (let i = 0; i < COLLECTION_READS.length; i++) if (ObjectPrototypeHasOwnProperty(v, COLLECTION_READS[i])) return false;
      return true;
    }
    // Vitest's hasIterator, and the constructor iterableEquality compares
    const extendIterates = (v) => v !== null && (plainCollection(v) || isPlainString(v) || iterates(v, typedKind(v)));
    function constructorOf(v) {
      if (plainCollection(v)) return isSet(v) ? Set : Map;
      return isPlainString(v) ? StringCtor : v.constructor;
    }
    const plainTypedArray = (v) => typedKind(v) !== undefined && isPlainTyped(v);
    // f for each value a for-of over v gives, until f returns false
    function eachValue(v, f) {
      if (plainCollection(v)) {
        const list = isSet(v) ? setMembers(v) : mapEntries(v);
        for (let i = 0; i < list.length; i++) if (f(list[i]) === false) return;
      } else if (plainTypedArray(v)) {
        for (let i = 0; i < taLength(v); i++) if (f(v[i]) === false) return;
      } else {
        for (const x of isPlainString(v) ? plainCharacters(v) : v) if (f(x) === false) return;
      }
    }
    // an iterator over the values eachValue gives, read the same way
    function valueIterator(v) {
      const list = plainCollection(v) ? (isSet(v) ? setMembers(v) : mapEntries(v)) : null;
      if (list !== null || plainTypedArray(v)) {
        let i = 0;
        const size = list !== null ? list.length : taLength(v);
        return {
          __proto__: null,
          next: () => (i < size ? { done: false, value: list !== null ? list[i++] : v[i++] } : { done: true, value: undefined }),
        };
      }
      return (isPlainString(v) ? plainCharacters(v) : v)[SymbolIterator]();
    }
    // Vitest's iterableEquality: undefined unless both are objects with an iterator and neither is an array. Their
    // constructors must match. A Set's members then match in any order, a Map's entries by key or by key and value,
    // and another iterable's values in order, each through equals with the testers it was given, itself replaced by one
    // that keeps the iterables under comparison; then their own entries compare as arrays. Like Vitest's, it checks
    // only the actual side for a cycle.
    function iterableEquality(a, b, customTesters = []) {
      return iterablesEqualWith(a, b, customTesters, null);
    }
    function iterablesEqualWith(a, b, testers, stack) {
      if (typeof a !== 'object' || typeof b !== 'object' || isArray(a) || isArray(b) || !extendIterates(a) ||
          !extendIterates(b)) return undefined;
      if (constructorOf(a) !== constructorOf(b)) return false;
      const known = pairedIterable(stack, a, b);
      if (known !== undefined) return known;
      const below = { a, b, next: stack };
      const inner = filterList(testers, (t) => t !== iterableEquality);
      append(inner, (x, y) => iterablesEqualWith(x, y, copyList(testers), below));
      const same = (x, y) => extendEquals(x, y, inner) === true;
      const aSize = plainCollection(a) ? sizeOf(a) : a.size;
      if (aSize !== undefined) {
        if (aSize !== (plainCollection(b) ? sizeOf(b) : b.size)) return false;
        const className = ObjectPrototypeToString(a);
        if (className === '[object Set]') {
          const has = plainCollection(b) ? (x) => apply(setHas, b, [x]) : (x) => b.has(x);
          let allFound = true;
          eachValue(a, (x) => {
            if (has(x)) return true;
            let found = false;
            eachValue(b, (y) => { if (same(x, y)) found = true; });
            if (!found) allFound = false;
            return found;
          });
          return allFound;
        }
        if (className === '[object Map]') {
          const plainB = plainCollection(b);
          const has = plainB ? (k) => apply(mapHas, b, [k]) : (k) => b.has(k);
          const get = plainB ? (k) => apply(mapGet, b, [k]) : (k) => b.get(k);
          let allFound = true;
          eachValue(a, (entry) => {
            if (has(entry[0]) && extendEquals(entry[1], get(entry[0]), inner)) return true;
            let found = false;
            eachValue(b, (other) => { if (same(entry[0], other[0]) && same(entry[1], other[1])) found = true; });
            if (!found) allFound = false;
            return found;
          });
          return allFound;
        }
      }
      const bIterator = valueIterator(b);
      let inOrder = true;
      eachValue(a, (x) => {
        const next = bIterator.next();
        if (next.done || !extendEquals(x, next.value, inner)) inOrder = false;
        return inOrder;
      });
      if (!inOrder || !bIterator.next().done) return false;
      const entries = (o) => mapList(keysOf(o), (k) => [k, o[k]]);
      return !!extendEquals(entries(a), entries(b), inner);
    }
    // Vitest's subsetEquality: undefined unless the subset is an object with keys (not an array, error, Date, Set or
    // Map); else whether the object has each of its keys, own or on a prototype below Object.prototype, holding an
    // equal value, compared with the testers it was given and itself, which there matches nested objects as subsets
    // too. A subset object met again inside itself compares in full, without this tester.
    function subsetEquality(object, subset, customTesters = []) {
      return subsetTester(filterList(customTesters, (t) => t !== subsetEquality), new WeakMapCtor())(object, subset);
    }
    function subsetTester(testers, seen) {
      const tester = (object, subset) => {
        if (!isObject(subset) || typeof subset !== 'object' || isArray(subset) || isError(subset) || isDateProto(subset) ||
            hasPrototype(subset, SetPrototype) || hasPrototype(subset, MapPrototype)) return undefined;
        return everyList(keysOf(subset), (key) => {
          const expected = subset[key];
          const tracked = expected !== null && typeof expected === 'object';
          if (tracked) {
            if (WeakMapPrototypeGet(seen, expected) === true) return extendEquals(object[key], expected, testers);
            WeakMapPrototypeSet(seen, expected, true);
          }
          const result = object !== null && object !== undefined && subsetHasKey(object, key) &&
            extendEquals(object[key], expected, concatLists(testers, [tester]));
          if (tracked) WeakMapPrototypeSet(seen, expected, false);
          return result;
        });
      };
      return tester;
    }
    function subsetHasKey(o, k) {
      for (let p = o; p !== null && typeof p === 'object' && p !== ObjectPrototype; p = ObjectGetPrototypeOf(p))
        if (ObjectPrototypeHasOwnProperty(p, k)) return true;
      return false;
    }
    // what this is in an expect.extend matcher: the expectation's polarity (an asymmetric matcher's own, which is set
    // for expect.not's), the equals above and its testers
    const extendContext = (isNot) => ({ isNot, equals: extendEquals, utils: { iterableEquality, subsetEquality } });
    // the family object of each expect.extend call's matchers (see customMatcher)
    const matcherFamilies = new WeakMapCtor();

    // ---------------- toThrow ----------------
    // the text the string and RegExp forms match: a thrown string itself, or an object's string message. A thrown
    // null or undefined matches any text; anything else offers none.
    const ANY_SUBJECT = {}, NO_SUBJECT = {};
    function thrownSubject(v) {
      if (v === null || v === undefined) return ANY_SUBJECT;
      // (a matcher's message would be looked up on its class's prototype, which a script reaches)
      if (isAsym(v)) return NO_SUBJECT;
      if (isObject(v)) { const m = v.message; return typeof m === 'string' ? m : NO_SUBJECT; }
      return typeof v === 'string' ? v : NO_SUBJECT;
    }
    // Vitest's toThrow takes an expected object other than a RegExp or an error whose asymmetricMatch is a function as
    // a matcher: it reads 'asymmetricMatch' in it and the method's type, after its checks for a class and an error
    const throwsMatcher = (e) => isObject(e) && typeof e !== 'function' && !isRegExp(e) && !isAsym(e) && !isError(e) &&
      'asymmetricMatch' in e && typeof e.asymmetricMatch === 'function';
    // scripted: whether expected is a script's matcher (throwsMatcher)
    function thrownMatches(thrown, expected, scripted) {
      // as Vitest's thrown && matcher.asymmetricMatch(thrown): a falsy thrown value never matches, and the matcher
      // compares with no tester. A script's matcher is called with the thrown value alone
      if (isAsym(expected)) return !!thrown && asymMatch(expected, thrown, plainEquals);
      const regExp = isRegExp(expected);
      if (typeof expected === 'string' || regExp) {
        const subject = thrownSubject(thrown);
        if (subject === ANY_SUBJECT) return true;
        if (subject === NO_SUBJECT) return false;
        if (regExp) return firstMatch(expected, subject);
        // an empty string asserts an empty message, as Vitest compiles it to /^$/
        return expected === '' ? subject === '' : StringPrototypeIncludes(subject, expected);
      }
      // a class matches its subclasses, as instanceof does; an error instance compares as a value
      if (typeof expected === 'function') return thrown instanceof expected;
      if (scripted) return !!thrown && !!expected.asymmetricMatch(thrown);
      return looseEquals(thrown, expected);
    }
    function throwExpectation(v) {
      if (isRegExp(v)) return String(v);
      if (typeof v === 'function') return describeConstructor(v);
      return describeThrown(v);
    }
    // one match from the start of the text, leaving the RegExp's lastIndex alone
    function firstMatch(re, text) {
      const flags = re.flags;
      let kept = '';
      for (let i = 0; i < flags.length; i++) if (flags[i] !== 'g' && flags[i] !== 'y') kept += flags[i];
      return RegExpPrototypeExec(new RegExp(re.source, kept), text) !== null;
    }

    // ---------------- expect ----------------
    // name is defined as an assignment would make it: assigning would call a setter a script put on Error.prototype
    class AssertionError extends Error { constructor(m) { endMessage(); super(m); put(this, 'name', 'AssertionError'); } }
    const AssertionErrorPrototype = AssertionError.prototype;
    // an assertion's failure, by its prototype chain: instanceof would call a Symbol.hasInstance a script defined on
    // the class, which it reaches through a failure's constructor
    const isAssertionError = (e) => hasPrototype(e, AssertionErrorPrototype);
    let assertionCount = 0;
    let expectedAssertions = null, needAssertions = false;
    // what records a soft assertion's failure for the running test, while it, its beforeEach and afterEach hooks and
    // its onTestFinished callbacks run (expect.soft); null outside a test
    let softFailure = null;

    function thrownMessage(e) {
      if (typeof e === 'string') return e;
      if (e !== null && typeof e === 'object' && 'message' in e) return String(e.message);
      return String(e);
    }
    // the two sides a failure carries for the runner, as Vitest's assertion error carries them (runnerReads)
    const assertionSides = new WeakMapCtor();
    // expect(actual, message): the text an assertion error of the expectation's own starts with, as Vitest 4.1.10's
    // chai starts it ("message: ..."); no prefix for an empty one
    function prefixed(message, text) { return message ? message + ': ' + text : text; }
    function failed(message, sides) {
      const e = new AssertionError(message);
      if (sides !== undefined) WeakMapPrototypeSet(assertionSides, e, sides);
      throw e;
    }
    // the runner's reads of a failed assertion, made once, where Vitest's runner processes the error it records: an
    // error one of them throws is what the test reports, as Vitest reports it in the assertion's place
    function assertionReads(e) {
      const sides = WeakMapPrototypeGet(assertionSides, e);
      if (sides === undefined) return undefined;
      WeakMapPrototypeSet(assertionSides, e, undefined);
      try { runnerReads(sides); } catch (err) { return { error: err }; }
      return undefined;
    }

    // toHaveProperty's path: dotted and bracketed segments, empty ones dropped, or an array of segments
    function pathSegments(path) {
      if (isArray(path)) return mapList(path, (p) => String(p));
      const out = [];
      let cur = '';
      const s = String(path);
      for (let i = 0; i < s.length;) {
        const c = s[i];
        if (c === '.') { if (cur !== '') append(out, cur); cur = ''; i++; } else if (c === '[') {
          if (cur !== '') append(out, cur);
          cur = '';
          let bracket = '';
          i++;
          while (i < s.length && s[i] !== ']') bracket += s[i++];
          if (i < s.length) i++;
          append(out, bracket);
          if (i < s.length && s[i] === '.') i++;
        } else { cur += c; i++; }
      }
      if (cur !== '') append(out, cur);
      return out;
    }
    function resolvePath(obj, segments) {
      let v = obj;
      for (let i = 0; i < segments.length; i++) {
        const seg = segments[i];
        if (v === null || v === undefined) return { found: false, value: undefined };
        // a primitive exposes its wrapper's members ("a.length" on a string)
        if (!(seg in ObjectCtor(v))) return { found: false, value: undefined };
        v = v[seg];
      }
      return { found: true, value: v };
    }

    const MOCK = Symbol('mock');
    const isMock = (f) => typeof f === 'function' && f[MOCK] === true;
    function positiveInt(n, min) {
      const v = Number(n);
      return NumberIsFinite(v) && v >= min && v <= 2147483647 && NumberIsInteger(v);
    }
    const argsEqual = (call, args) => call.length === args.length && everyList(args, (x, i) => looseEquals(call[i], x));
    const returned = (r) => isObject(r) && r.type === 'return';

    // ---------------- snapshots ----------------
    // Vitest's pretty-format as GocciaScript's snapshot formatter writes it,
    // over the snapshot state of the host (Goccia.HostAPI's snapshot natives over Goccia.Builtins.Testing.Snapshots)
    const snapshotNatives = shared && shared.snapshot;
    // --heap-snapshots' round trip of what expect() is given, when the host has one (read as its own property: one
    // a script put on Object.prototype is not it)
    const observeHeap = snapshotNatives && ObjectPrototypeHasOwnProperty(snapshotNatives, 'observe') ? snapshotNatives.observe : undefined;
    const testTimeoutMs = shared && shared.deadline ? shared.deadline.testTimeoutMs : 0;
    const snapshotSerializers = [];
    const SNAPSHOT_SETTINGS = {
      callToJSON: true, escapeRegex: true, escapeString: false, indent: '  ', maxDepth: Infinity,
      maxWidth: Infinity, min: false, printBasicPrototype: false, printFunctionName: false, spacingInner: '\n',
      spacingOuter: '\n', messages: false, mocks: true,
    };
    // Vitest's stringify: pretty-format's defaults to a depth of 10, strings unescaped
    const STRINGIFY_SETTINGS = {
      callToJSON: true, escapeRegex: false, escapeString: false, indent: '  ', maxDepth: 10, maxWidth: Infinity,
      min: false, printBasicPrototype: true, printFunctionName: true, spacingInner: '\n', spacingOuter: '\n', plugins: [],
      messages: false, mocks: false,
    };
    // (an error printing throws, from a getter or a toJSON, has it print again without toJSON, as Vitest's does)
    const stringify = (v) => toLF(vitestStringify(v));
    // a failure message's (messageSettings): pretty-format with min set, as Vitest's stringify(matcher, depth,
    // { min: true }), and messages set, so a matcher inside prints its message text (messageText)
    const MESSAGE_SETTINGS = {
      callToJSON: true, escapeRegex: false, escapeString: false, indent: '', maxDepth: 10, maxWidth: Infinity,
      min: true, printBasicPrototype: false, printFunctionName: true, spacingInner: ' ', spacingOuter: '', plugins: [],
      messages: true, mocks: false,
    };
    const quoteString = (s, escape) => '"' + (escape ? replaceMatches(s, /["\\]/g, (m) => '\\' + m[0]) : s) + '"';
    const escapeRegExpText = (s) => replaceMatches(s, /[$()*+.?[\\\]^{|}]/g, (m) => '\\' + m[0]);
    function stringTag(v) {
      try { const t = v[Symbol.toStringTag]; return typeof t === 'string' ? t : ''; } catch { return ''; }
    }
    // pretty-format prints a value as a Date when its string tag says so, else when it has a date value
    function isSnapshotDate(v) {
      const tag = stringTag(v);
      return tag !== '' ? tag === 'Date' : isDateValue(v);
    }
    // the name an object prints with: its constructor's, as pretty-format's getConstructorName reads it
    function constructorName(v) {
      const ctor = v.constructor, name = typeof ctor === 'function' ? ctor.name : '';
      return name ? String(name) : 'Object';
    }
    // what pretty-format prints as a list, by its string tag: a typed array of another type, or one that has lost its
    // tag, prints its properties
    const LIST_TAGS = ['[object Array]', '[object ArrayBuffer]', '[object DataView]', '[object Float32Array]',
      '[object Float64Array]', '[object Int8Array]', '[object Int16Array]', '[object Int32Array]',
      '[object Uint8Array]', '[object Uint8ClampedArray]', '[object Uint16Array]', '[object Uint32Array]'];
    // the name a list prints with, read from whatever its constructor is. Where a list has none, pretty-format throws,
    // and here it prints with its tag's
    function listName(v, tag) {
      const ctor = v.constructor;
      return ctor === undefined || ctor === null ? StringPrototypeSlice(tag, 8, -1) : String(ctor.name);
    }
    // basic: the type whose name is left out unless the settings ask for it
    const namePrefix = (name, basic, s) => (name === basic && !s.printBasicPrototype ? '' : name + ' ');
    function formatNumber(n) { return ObjectIs(n, -0) ? '-0' : String(n); }

    // the formatter's own serializers after the user's, as GocciaScript lists them (seven that never match, so a
    // serializer counting config.plugins sees the same list)
    const builtinSerializers = [];
    for (let i = 0; i < 7; i++) append(builtinSerializers, { test: () => false, serialize: () => '' });
    function formatSnapshot(value) {
      const settings = { ...SNAPSHOT_SETTINGS, plugins: concatLists(snapshotSerializers, builtinSerializers) };
      return toLF(format(value, settings, '', 0, [], false));
    }
    function readSettings(base, config) {
      const s = { ...base };
      if (!isObject(config)) return s;
      const flags = ['callToJSON', 'escapeRegex', 'escapeString', 'min', 'printBasicPrototype', 'printFunctionName'];
      for (let i = 0; i < flags.length; i++) if (config[flags[i]] !== undefined) s[flags[i]] = !!config[flags[i]];
      const texts = ['indent', 'spacingInner', 'spacingOuter'];
      for (let i = 0; i < texts.length; i++) if (config[texts[i]] !== undefined) s[texts[i]] = String(config[texts[i]]);
      if (typeof config.maxDepth === 'number') s.maxDepth = config.maxDepth;
      if (typeof config.maxWidth === 'number') s.maxWidth = config.maxWidth;
      if (isArray(config.plugins)) s.plugins = copyList(config.plugins);
      return s;
    }
    function configObject(s) {
      const colors = {};
      const names = ['comment', 'content', 'prop', 'tag', 'value'];
      for (let i = 0; i < names.length; i++) put(colors, names[i], { open: '', close: '' });
      return {
        callToJSON: s.callToJSON, colors, compareKeys: undefined, escapeRegex: s.escapeRegex,
        escapeString: s.escapeString, indent: s.indent, maxDepth: s.maxDepth, maxWidth: s.maxWidth, min: s.min,
        plugins: copyList(s.plugins), printBasicPrototype: s.printBasicPrototype, printFunctionName: s.printFunctionName,
        printShadowRoot: true, spacingInner: s.spacingInner, spacingOuter: s.spacingOuter, singleQuote: false,
        quoteKeys: true, maxOutputLength: 1 << 27, _outputLengthPerDepth: [],
      };
    }
    // a serializer whose test accepts the value prints it: serialize(value, config, indentation, depth, refs, printer)
    // or the older print(value, print, indent, options, colors)
    function formatWithSerializer(v, s, indentation, depth, refs) {
      for (let pi = 0; pi < s.plugins.length; pi++) {
        const plugin = s.plugins[pi];
        if (!isObject(plugin)) throw new Error('Snapshot serializer must be an object');
        if (typeof plugin.test !== 'function') throw new Error('Snapshot serializer test must be callable');
        if (!plugin.test(v)) continue;
        let printed;
        if (typeof plugin.serialize === 'function') {
          const printer = (val, config, ind, dep, rf, called) => format(val,
            config === undefined ? s : readSettings(s, config), ind === undefined ? indentation : String(ind),
            typeof dep === 'number' ? Math.trunc(dep) : depth, isArray(rf) ? copyList(rf) : refs, !!called);
          printed = apply(plugin.serialize, plugin, [v, configObject(s), indentation, depth, copyList(refs), printer]);
        } else {
          const print = (val) => format(val, s, indentation, depth, refs, false);
          const indent = (text) => {
            const ind = indentation + s.indent;
            return ind + ArrayPrototypeJoin(StringPrototypeSplit(String(text), '\n'), '\n' + ind);
          };
          const options = { edgeSpacing: s.spacingOuter, min: s.min, spacing: s.spacingInner };
          printed = apply(plugin.print, plugin, [v, print, indent, options, configObject(s).colors]);
        }
        if (typeof printed !== 'string') throw new TypeError('pretty-format: Plugin must return type "string"');
        return { printed };
      }
      return null;
    }
    function formatAsymmetric(m, s, indentation, depth, refs) {
      const spec = specOf(m);
      if (spec.kind === 'arrayContaining' || spec.kind === 'objectContaining') {
        // (a sample that holds the matcher, where pretty-format recurses until the stack runs out)
        if (ArrayPrototypeIncludes(refs, m)) return '[Circular]';
        const nextRefs = copyList(refs);
        append(nextRefs, m);
        return formatContaining(spec, s, indentation, depth, nextRefs);
      }
      if (spec.kind === 'stringContaining' || spec.kind === 'stringMatching')
        return spec.name + ' ' + format(spec.sample, s, indentation, depth, refs, false);
      if (spec.kind === 'schemaMatching') {
        const r = ObjectPrototypeHasOwnProperty(spec, 'validationResult') ? spec.validationResult : undefined;
        if (isObject(r) && isArray(r.issues) && r.issues.length > 0)
          return spec.name + ' ' + format(r, s, indentation, depth, refs, false);
        return spec.name;
      }
      return spec.display();
    }
    // an arrayContaining's or objectContaining's name and the items or properties of its sample, which stand one level
    // below the matcher: past the depth, its name in brackets
    function formatContaining(spec, s, indentation, depth, refs) {
      if (depth + 1 > s.maxDepth) return '[' + spec.name + ']';
      let sample = spec.sample;
      if (noCode(s) && sample !== null && typeof sample === 'object') {
        sample = shared.inspectTarget(sample);
        if (sample === null) return spec.name + ' <Revoked Proxy>';
      }
      return spec.name + ' ' + (spec.kind === 'arrayContaining' ?
        '[' + formatItems(sample, s, indentation, depth + 1, refs) + ']' :
        '{' + formatProperties(sample, s, indentation, depth + 1, refs) + '}');
    }
    // the items of a list as pretty-format writes them: spacingInner between them, and a comma after the last one unless
    // min is set. A list is cut at maxWidth and then ends with … alone; a caller passes Infinity for what
    // pretty-format never cuts (an object's properties, a BigInt64Array, BigUint64Array or Float16Array)
    function listBody(count, item, s, indentation, maxWidth = s.maxWidth) {
      if (!(count > 0)) return '';
      const next = indentation + s.indent;
      let out = s.spacingOuter;
      for (let i = 0; i < count; i++) {
        out += next;
        if (i === maxWidth) { out += '\u2026'; break; }
        out += item(i, next) + (i < count - 1 ? ',' + s.spacingInner : s.min ? '' : ',');
      }
      return out + s.spacingOuter + indentation;
    }
    // a list's items: an ArrayBuffer's and a DataView's are its bytes, signed, and a missing one prints as nothing
    function formatItems(v, s, indentation, depth, refs) {
      const items = isArrayBuffer(v) ? new Int8ArrayCtor(v) : !isDataView(v) ? v :
        new Int8ArrayCtor(apply(dataViewBuffer, v, []), apply(dataViewByteOffset, v, []), apply(dataViewByteLength, v, []));
      return listBody(items !== v ? taLength(items) : noCode(s) ? messageLength(v) : v.length, (i, next) => (noCode(s) ? messageItem(items, i, s, next, depth,
        refs) : i in items ? format(items[i], s, next, depth, refs, false) : ''), s, indentation);
    }
    // an object's own enumerable properties, its string keys sorted
    function formatProperties(o, s, indentation, depth, refs) {
      const keys = ArrayPrototypeSort(keysOf(o), (a, b) => (a < b ? -1 : a > b ? 1 : 0));
      const all = concatLists(keys, enumerableSymbols(o));
      return listBody(all.length, (i, next) => format(all[i], s, next, depth, refs, false) + ': ' +
        (noCode(s) ? messageProperty(o, all[i], s, next, depth, refs) : format(o[all[i]], s, next, depth, refs, false)),
        s, indentation, Infinity);
    }
    // A failure message's text, a matcher's sample in it included, runs none of the printed value's code (ADR 0331,
    // ADR 0334): an accessor prints as console.log prints it, a proxy as its innermost target and a revoked one as
    // <Revoked Proxy>, and a name, a string tag or an error's parts are read only where they are data
    // (a typed array's length from its slot, another list's from its own data property: no getter is called)
    function messageLength(v) {
      if (typedKind(v) !== undefined) return taLength(v);
      const d = getOwnPropertyDescriptor(v, 'length');
      return d !== undefined && ObjectPrototypeHasOwnProperty(d, 'value') ? d.value : 0;
    }
    const accessorText = (d) => (d.get !== undefined ? (d.set !== undefined ? '[Getter/Setter]' : '[Getter]')
      : d.set !== undefined ? '[Setter]' : 'undefined');
    function messageProperty(o, key, s, indentation, depth, refs) {
      const d = getOwnPropertyDescriptor(o, key);
      if (d !== undefined && !ObjectPrototypeHasOwnProperty(d, 'value')) return accessorText(d);
      return format(d === undefined ? undefined : d.value, s, indentation, depth, refs, false);
    }
    function messageItem(items, i, s, indentation, depth, refs) {
      if (items !== undefined && isArray(items) && i < shared.denseLength(items))
        return format(items[i], s, indentation, depth, refs, false);
      // (a typed array's elements are its own; another list's, an object tagged as one included, are read as data)
      if (typedKind(items) !== undefined) return format(items[i], s, indentation, depth, refs, false);
      const d = getOwnPropertyDescriptor(items, i);
      if (d === undefined) return '';
      if (!ObjectPrototypeHasOwnProperty(d, 'value')) return accessorText(d);
      return format(d.value, s, indentation, depth, refs, false);
    }
    function messageTag(v) {
      const tag = dataOf(v, SymbolToStringTag);
      if (typeof tag === 'string') return '[object ' + tag + ']';
      if (isArray(v)) return '[object Array]';
      const typed = typedKind(v);
      if (typed !== undefined) return '[object ' + typed + ']';
      if ((shared.objectKinds(v) >> shared.KINDS.SLOT_SHIFT) === shared.KINDS.SLOT_ARGUMENTS) return '[object Arguments]';
      // (a Map or Set whose tag is not data, which only its getter could tell, names its own kind)
      if (isMap(v)) return '[object Map]';
      return isSet(v) ? '[object Set]' : '[object Object]';
    }
    function messageName(v) {
      const ctor = dataOf(v, 'constructor');
      return typeof ctor === 'function' ? shared.ownName(ctor) : '';
    }
    const noCode = (s) => s.messages && shared && shared.inspectTarget !== undefined;
    function format(v, s, indentation, depth, refs, calledToJSON) {
      if (noCode(s) && v !== null && typeof v === 'object') {
        const target = shared.inspectTarget(v);
        if (target === null) return '<Revoked Proxy>';
        v = target;
      }
      const fromPlugin = formatWithSerializer(v, s, indentation, depth, refs);
      if (fromPlugin) return fromPlugin.printed;
      if (isAsym(v)) {
        if (s.messages) return memoText(v, () => ({ s, indentation, depth, refs }));
        // (pretty-format's printPlugin: what printing the matcher throws comes out as a PrettyFormatPluginError)
        try { return formatAsymmetric(v, s, indentation, depth, refs); }
        catch (error) { throw new PrettyFormatPluginError(error.message, error.stack); }
      }
      if (s.errorPlugin && isObject(v)) {
        let printed;
        try { if (hasPrototype(v, ErrorPrototype)) printed = formatErrorPlugin(v, s, indentation, depth, refs); }
        catch (error) { throw new PrettyFormatPluginError(error.message, error.stack); }
        if (printed !== undefined) return printed;
      }
      if (v === undefined) return 'undefined';
      if (v === null) return 'null';
      switch (typeof v) {
        case 'boolean': return String(v);
        case 'number': return formatNumber(v);
        case 'bigint': return String(v) + 'n';
        case 'string': return quoteString(v, s.escapeString);
        case 'symbol': return String(v);
      }
      if (s.mocks && isMock(v)) return formatMockValue(v, s, indentation, depth, refs);
      // pretty-format's printFunction: the name only when the settings ask for it, anonymous when it has none. In a
      // failure message, a function prints as the rest of the message prints it (console.js, displayFunction)
      if (typeof v === 'function') {
        if (s.messages && shared && shared.displayFunction) return shared.displayFunction(v);
        if (!s.printFunctionName) return '[Function]';
        const fnName = v.name;
        return '[Function ' + (typeof fnName === 'string' && fnName !== '' ? fnName : 'anonymous') + ']';
      }
      if (brand(symbolValueOf)(v)) return String(apply(symbolValueOf, v, []));
      if (isWeakMap(v)) return 'WeakMap {}';
      if (isWeakSet(v)) return 'WeakSet {}';
      if (isError(v)) {
        const quiet = noCode(s), givenName = quiet ? dataOf(v, 'name') : v.name;
        const givenMessage = quiet ? dataOf(v, 'message') : v.message;
        // (in a message, a name or message that is an object prints as one, its toString not called)
        const part = (x) => (quiet && x !== null && (typeof x === 'object' || typeof x === 'function') ?
          format(x, s, indentation, depth, refs, false) : String(x));
        const name = givenName === undefined ? 'Error' : part(givenName);
        const message = givenMessage === undefined ? '' : part(givenMessage);
        if (name === '') return '[' + message + ']';
        if (message === '') return '[' + name + ']';
        return '[' + name + ': ' + message + ']';
      }
      if (isRegExp(v)) {
        // (in a message, the pattern and flags as the RegExp holds them, read by no getter a script can replace)
        const text = noCode(s) ? '/' + patternSource(v) + '/' + patternFlags(v) : apply(regExpToString, v, []);
        return s.escapeRegex ? escapeRegExpText(text) : text;
      }
      if (noCode(s) ? isDateValue(v) : isSnapshotDate(v)) {
        // a user valueOf takes part in the invalid-date check, as pretty-format's NumberIsNaN(+value), except in a
        // message, which reads the time value itself
        if (NumberIsNaN(noCode(s) ? DatePrototypeGetTime(v) : +v)) return 'Date { NaN }';
        return String(apply(isDateValue(v) ? dateToISOString : v.toISOString, v, []));
      }
      if (ArrayPrototypeIncludes(refs, v)) return '[Circular]';
      const nextRefs = copyList(refs);
      append(nextRefs, v);
      const quiet = noCode(s), tag = quiet ? messageTag(v) : apply(objectToString, v, []);
      const isList = ArrayPrototypeIncludes(LIST_TAGS, tag);
      const kind = tag === '[object Arguments]' ? 'Arguments' : tag === '[object Map]' && isMap(v) ? 'Map' :
        tag === '[object Set]' && isSet(v) ? 'Set' : undefined;
      const named = () => (quiet ? messageName(v) || (isList ? StringPrototypeSlice(tag, 8, -1) : 'Object')
        : isList ? listName(v, tag) : constructorName(v));
      if (depth + 1 > s.maxDepth) return '[' + (isList ? named() : kind || named()) + ']';
      if (!quiet && s.callToJSON && !calledToJSON && typeof v.toJSON === 'function')
        return format(v.toJSON(), s, indentation, depth + 1, nextRefs, true);
      if (isList || kind === 'Arguments') {
        const prefix = s.min ? '' : namePrefix(isList ? named() : kind, 'Array', s);
        return prefix + '[' + formatItems(v, s, indentation, depth + 1, nextRefs) + ']';
      }
      if (kind === 'Map') {
        const entries = mapEntries(v);
        return 'Map {' + listBody(entries.length, (i, next) => format(entries[i][0], s, next, depth + 1, nextRefs,
          false) + ' => ' + format(entries[i][1], s, next, depth + 1, nextRefs, false), s, indentation) + '}';
      }
      if (kind === 'Set') {
        const items = setMembers(v);
        return 'Set {' + listBody(items.length, (i, next) => format(items[i], s, next, depth + 1, nextRefs, false), s,
          indentation) + '}';
      }
      const prefix = s.min ? '' : namePrefix(named(), 'Object', s);
      return prefix + '{' + formatProperties(v, s, indentation, depth + 1, nextRefs) + '}';
    }
    // pretty-format's ErrorPlugin, in Vitest's diff and in its runner's printing of each side: an error's message and
    // cause, then { message, cause, errors, ...rest } with rest its other own enumerable properties and errors an
    // AggregateError's, then its name, and its constructor's when the name is "Error"; each read before the depth
    // check, and the entries printed as pretty-format's printIteratorEntries prints them
    function formatErrorPlugin(v, s, indentation, depth, refs) {
      if (ArrayPrototypeIncludes(refs, v)) return '[Circular]';
      const nextRefs = copyList(refs);
      append(nextRefs, v);
      const message = v.message, cause = v.cause;
      const rest = { __proto__: null }, own = Reflect.ownKeys(v);
      for (let i = 0; i < own.length; i++) {
        if (own[i] === 'message' || own[i] === 'cause') continue;
        const d = getOwnPropertyDescriptor(v, own[i]);
        if (d !== undefined && d.enumerable) rest[own[i]] = v[own[i]];
      }
      const entries = { __proto__: null };
      entries.message = message;
      if (typeof cause !== 'undefined') entries.cause = cause;
      if (AggregateErrorPrototype !== null && hasPrototype(v, AggregateErrorPrototype)) entries.errors = v.errors;
      const restKeys = Reflect.ownKeys(rest);
      for (let i = 0; i < restKeys.length; i++) entries[restKeys[i]] = rest[restKeys[i]];
      const name = v.name !== 'Error' ? v.name : typeof v.constructor === 'function' && v.constructor.name || 'Object';
      const head = `${name}`;
      if (depth + 1 > s.maxDepth) return '[' + head + ']';
      const keys = keysOf(entries);
      return head + ' {' + listBody(keys.length, (i, next) => format(keys[i], s, next, depth + 1, nextRefs, false) + ': ' +
        format(entries[keys[i]], s, next, depth + 1, nextRefs, false), s, indentation) + '}';
    }
    function formatMockValue(fn, s, indentation, depth, refs) {
      const name = String(fn.getMockName());
      const suffix = name === 'mock' && fn.name === 'Mock' ? '' : ' ' + name;
      const m = fn.mock;
      if (m.calls.length === 0) return '[MockFunction' + suffix + ']';
      const next = indentation + s.indent;
      return '[MockFunction' + suffix + '] {' + s.spacingOuter + next + '"calls": ' +
        format(m.calls, s, next, depth, refs, false) + (s.min ? ', ' : ',') + s.spacingOuter + next + '"results": ' +
        format(m.results, s, next, depth, refs, false) + (s.min ? '' : ',') + s.spacingOuter + indentation + '}';
    }

    // ---------------- what Vitest's messages read ----------------
    // Vitest 4.1.10 reads the values its messages print: chai prints them with loupe (objDisplay) while it builds a
    // message, its spy matchers diff each recorded call with pretty-format, and its runner copies and diffs the two
    // sides a failed assertion carries (processError), then serializes the error. Each read runs a getter, a Proxy
    // trap or a toJSON there, and an error one of them throws propagates where Vitest lets it. This library's
    // messages are its own text, printed without calling a value's code, so a matcher makes Vitest's reads here as
    // well, in Vitest's order and at its moment, and throws away the text they make (ADR 0334)

    // chai's getMessage: objDisplay of the subject (#{this}), the actual value (#{act}) and the expected one (#{exp}),
    // as often as the message names each and in the order its replacements run
    function chaiMessage(template, subject, actual, expected) {
      const count = (token) => StringPrototypeSplit(template, token).length - 1;
      for (let i = count('#{this}'); i > 0; i--) objDisplay(subject);
      for (let i = count('#{act}'); i > 0; i--) objDisplay(actual);
      for (let i = count('#{exp}'); i > 0; i--) objDisplay(expected);
    }
    // chai's type(expected), which its getOperator reads for every failure whose message does not say " have ": the
    // value's Symbol.toStringTag, and its Object.prototype.toString class when that is not a string
    function chaiOperatorReads(expected) {
      if (expected === undefined || expected === null) return;
      if (typeof expected[SymbolToStringTag] !== 'string') ObjectPrototypeToString(expected);
    }
    // a failure of chai's Assertion#assert(ok, message, negatedMessage, ...rest): the message's reads, then the two
    // sides and showDiff the error carries for the runner. rest holds what the matcher passes after the messages:
    // the expected value, the actual one (the subject when it passes none) and showDiff. have is set for a matcher
    // whose message says " have ", where getOperator reads nothing
    function chaiFailure(template, subject, rest, have = false) {
      const expected = rest[0], actual = rest.length > 1 ? rest[1] : subject;
      chaiMessage(template, subject, actual, expected);
      if (!have) chaiOperatorReads(expected);
      return { actual, expected, showDiff: !(rest.length > 2 && rest[2] === false) && !(expected === undefined && rest[1] === undefined) };
    }

    // pretty-format as Vitest's diff (FORMAT_OPTIONS) and the runner's prettifyValue print, its ErrorPlugin included
    const DIFF_SETTINGS = {
      callToJSON: true, escapeRegex: false, escapeString: true, indent: '  ', maxDepth: 20, maxWidth: Infinity,
      min: false, printBasicPrototype: false, printFunctionName: true, spacingInner: '\n', spacingOuter: '\n', plugins: [],
      messages: false, mocks: false, errorPlugin: true,
    };
    const prettyFormat = (v, settings) => format(v, settings, '', 0, [], false);
    // Vitest's stringify(object, maxDepth, options): pretty-format to maxDepth, again without toJSON when that throws,
    // and again at half the depth while the text reaches 10,000 characters
    function vitestStringify(object, maxDepth = 10, settings = STRINGIFY_SETTINGS) {
      const base = { ...settings, plugins: [], maxDepth };
      let result;
      try { result = prettyFormat(object, base); } catch { result = prettyFormat(object, { ...base, callToJSON: false }); }
      if (result.length < 10000 || !(maxDepth > 1)) return result;
      return vitestStringify(object, Math.trunc((maxDepth > 9007199254740991 ? 9007199254740991 : maxDepth) / 2), settings);
    }
    // the diff's getType: an object's constructor read
    function diffType(value) {
      if (value === undefined) return 'undefined';
      if (value === null) return 'null';
      if (isArray(value)) return 'array';
      const t = typeof value;
      if (t !== 'object') return t;
      if (value.constructor === RegExpCtor) return 'regexp';
      if (value.constructor === MapCtor) return 'map';
      if (value.constructor === SetCtor) return 'set';
      if (value.constructor === DateCtor) return 'date';
      return 'object';
    }
    // Vitest's diff(a, b) as it reads: pretty-format of each side, again when the two texts differ; when that throws
    // or finds no difference, again without toJSON, where an error propagates. memo, when given, records each side
    // the diff printed (createMemorize), as the runner passes it
    function vitestDiff(a, b, memo) {
      if (ObjectIs(a, b)) return;
      const aType = diffType(a);
      let expectedType = aType, omitDifference = false;
      if (aType === 'object' && typeof a.asymmetricMatch === 'function') {
        // a script's own matcher has none of Vitest's $$typeof; expect.anything() has no expected type
        if (!isAsym(a)) { a.$$typeof; return; }
        expectedType = matcherExpectedType(specOf(a));
        if (expectedType === undefined) return;
        omitDifference = expectedType === 'string';
      }
      const keep = (side) => { if (memo !== undefined) memo[side] = true; };
      const fallback = { ...DIFF_SETTINGS, callToJSON: false, maxDepth: 8 };
      if (expectedType !== diffType(b)) {
        prettyFormat(a, fallback); keep('expected');
        prettyFormat(b, fallback); keep('actual');
        return;
      }
      if (omitDifference) return;
      switch (aType) {
        case 'string': return;
        case 'boolean': case 'number': keep('expected'); keep('actual'); return;
        case 'map': return compareObjects(sortedEntries(a, true), sortedEntries(b, true), keep, fallback);
        case 'set': return compareObjects(sortedEntries(a, false), sortedEntries(b, false), keep, fallback);
        default: return compareObjects(a, b, keep, fallback);
      }
    }
    // each matcher's getExpectedType() (expect.any(C): the type C names)
    function matcherExpectedType(spec) {
      switch (spec.kind) {
        case 'stringContaining': case 'stringMatching': return 'string';
        case 'objectContaining': case 'schemaMatching': return 'object';
        case 'arrayContaining': return 'array';
        case 'closeTo': return 'number';
        case 'any': {
          const c = spec.sample;
          if (c === StringCtor) return 'string';
          if (c === NumberCtor) return 'number';
          if (c === FunctionCtor) return 'function';
          if (c === ObjectCtor) return 'object';
          if (c === BooleanCtor) return 'boolean';
          return isObject(c) ? c.name : undefined;
        }
        case 'anything': return undefined;
        default: return 'any';
      }
    }
    // sortMap and sortSet: a new Map or Set of the entries in the order Array.prototype.sort's default puts them (by
    // their text, which calls a key's or member's toString)
    function sortedEntries(v, isMapValue) {
      const list = isMapValue ? mapEntries(v) : setMembers(v);
      ArrayPrototypeSort(list);
      const out = isMapValue ? new MapCtor() : new SetCtor();
      for (let i = 0; i < list.length; i++) {
        if (isMapValue) apply(mapSet, out, [list[i][0], list[i][1]]);
        else apply(setAdd, out, [list[i]]);
      }
      return out;
    }
    function compareObjects(a, b, keep, fallback) {
      let same, threw = false;
      try { same = objectsDifference(a, b, DIFF_SETTINGS, keep); } catch { threw = true; }
      if (threw || same) objectsDifference(a, b, fallback, keep);
    }
    // getObjectsDifference: true when the two print alike at no indentation, else both printed again
    function objectsDifference(a, b, settings, keep) {
      const flat = { ...settings, indent: '' };
      if (prettyFormat(a, flat) === prettyFormat(b, flat)) return true;
      prettyFormat(a, settings); keep('expected');
      prettyFormat(b, settings); keep('actual');
      return false;
    }
    // @vitest/utils' deepClone(value, { forceWritable: true }): an array from its last element down, a value whose
    // tag is [object Object] by its own properties, each read; anything else is kept as it is. A matcher of this
    // library stands for one of Vitest's, whose copy holds a copy of its sample: copies notes the copy its printing
    // in the diff uses
    function vitestClone(val, seen, copies) {
      if (WeakMapPrototypeHas(seen, val)) return WeakMapPrototypeGet(seen, val);
      if (isAsym(val)) {
        WeakMapPrototypeSet(seen, val, val);
        const spec = specOf(val);
        if (spec.hasSample) append(copies, [spec, vitestClone(spec.sample, seen, copies)]);
        return val;
      }
      if (isArray(val)) {
        let k = val.length;
        const out = [];
        out.length = k;
        WeakMapPrototypeSet(seen, val, out);
        while (k--) put(out, k, vitestClone(val[k], seen, copies));
        return out;
      }
      if (ObjectPrototypeToString(val) === '[object Object]') {
        const out = ObjectCreate(ObjectGetPrototypeOf(val));
        WeakMapPrototypeSet(seen, val, out);
        const props = val === ObjectPrototype || val === FunctionCtor.prototype || val === RegExpPrototype ? []
          : concatLists(ObjectGetOwnPropertyNames(val), getOwnPropertySymbols(val));
        for (let i = 0; i < props.length; i++) {
          const descriptor = getOwnPropertyDescriptor(val, props[i]);
          if (!descriptor) continue;
          const cloned = vitestClone(val[props[i]], seen, copies);
          ObjectDefineProperty(out, props[i], { __proto__: null, enumerable: descriptor.enumerable, configurable: true,
            writable: true, value: cloned });
        }
        return out;
      }
      return val;
    }
    // the runner's processError for an error that carries both sides: printDiffOrStringify (two strings are diffed
    // as text; otherwise each side is copied and the copies diffed, a library matcher in them printing its sample's
    // copy), then prettifyValue of each side the diff printed nothing for
    function vitestProcessError(actual, expected) {
      const memo = { expected: false, actual: false };
      if (!(typeof expected === 'string' && typeof actual === 'string' && expected.length > 0 && actual.length > 0 &&
        expected.length <= 20000 && actual.length <= 20000 && expected !== actual)) {
        const copies = [];
        const clonedExpected = vitestClone(expected, new WeakMapCtor(), copies);
        const clonedActual = vitestClone(actual, new WeakMapCtor(), copies);
        // replaceAsymmetricMatcher: an error's cause, read on the two errors, which deepClone keeps as they are
        if (hasPrototype(clonedActual, ErrorPrototype) && hasPrototype(clonedExpected, ErrorPrototype) &&
          typeof clonedActual.cause !== 'undefined') typeof clonedExpected.cause;
        const samples = mapList(copies, (c) => c[0].sample);
        for (let i = 0; i < copies.length; i++) copies[i][0].sample = copies[i][1];
        try { vitestDiff(clonedExpected, clonedActual, memo); } finally {
          for (let i = copies.length - 1; i >= 0; i--) copies[i][0].sample = samples[i];
        }
      }
      if (!memo.expected && typeof expected !== 'string') prettyFormat(expected, DIFF_SETTINGS);
      if (!memo.actual && typeof actual !== 'string') prettyFormat(actual, DIFF_SETTINGS);
    }
    // getUnserializableMessage: an error's message is read
    function unserializable(err) { if (hasPrototype(err, ErrorPrototype)) err.message; }
    // serializeValue, which the runner sends a failure through: the values a toJSON gives, an array's elements, and
    // every own property of an object and of its prototypes below Object.prototype, each read once. An error a read
    // throws is caught where Vitest catches it
    function vitestSerialize(val, seen) {
      if (!val || typeof val === 'string') return;
      if (hasPrototype(val, ErrorPrototype) && 'toJSON' in val && typeof val.toJSON === 'function') {
        const json = val.toJSON();
        if (json && json !== val && typeof json === 'object') {
          try { if (typeof val.message === 'string') json.message; } catch {}
          try { if (typeof val.stack === 'string') json.stack; } catch {}
          try { if (typeof val.name === 'string') json.name; } catch {}
          if (val.cause != null) json.cause;
        }
        return vitestSerialize(json, seen);
      }
      if (typeof val === 'function') { val.name; return; }
      if (typeof val !== 'object') return;
      if (hasPrototype(val, Uint8ArrayPrototype)) { val.length; return; }
      if (val['@@__IMMUTABLE_ITERABLE__@@'] || val['@@__IMMUTABLE_RECORD__@@']) return vitestSerialize(val.toJSON(), seen);
      if (isPromise(val) || (val.constructor && val.constructor.prototype === 'AsyncFunction')) return;
      if (typeof val.toJSON === 'function') return vitestSerialize(val.toJSON(), seen);
      if (WeakMapPrototypeHas(seen, val)) return;
      WeakMapPrototypeSet(seen, val, true);
      if (isArray(val)) {
        const n = val.length;
        for (let i = 0; i < n; i++) {
          if (!(i in val)) continue;
          try { vitestSerialize(val[i], seen); } catch (err) { unserializable(err); }
        }
        return;
      }
      const done = ObjectCreate(null);
      for (let o = val; o && o !== ObjectPrototype; o = ObjectGetPrototypeOf(o)) {
        const names = ObjectGetOwnPropertyNames(o);
        for (let i = 0; i < names.length; i++) {
          if (names[i] in done) continue;
          done[names[i]] = true;
          try { vitestSerialize(val[names[i]], seen); } catch (err) { unserializable(err); }
        }
      }
      if (hasPrototype(val, ErrorPrototype)) try { val.message; } catch {}
    }
    // the runner's handling of a failed assertion that carries both sides (showDiff as chai or Vitest set it, or
    // undefined where the error names none): the diff and prettified sides when it shows a diff, then the error's
    // serialization, which reaches the sides only when they were not printed, and anything else it carries
    function runnerReads(sides) {
      const diffed = sides.showDiff === true ||
        (sides.showDiff === undefined && sides.expected !== undefined && sides.actual !== undefined);
      if (diffed) vitestProcessError(sides.actual, sides.expected);
      const seen = new WeakMapCtor();
      if (!diffed) {
        try { vitestSerialize(sides.actual, seen); } catch (err) { unserializable(err); }
        try { vitestSerialize(sides.expected, seen); } catch (err) { unserializable(err); }
      }
      if (sides.meta !== undefined) try { vitestSerialize(sides.meta, seen); } catch (err) { unserializable(err); }
    }

    // Array.from(string): its code points
    function stringChars(text) {
      const out = [], it = StringPrototypeIterator(text);
      for (let r = StringIteratorNext(it); !r.done; r = StringIteratorNext(it)) append(out, r.value);
      return out;
    }
    // formatCalls: each recorded call diffed against the expected arguments, or printed when there are none
    function callsReads(calls, args) {
      for (let i = 0; i < calls.length; i++) {
        if (args !== undefined) vitestDiff(args, calls[i]);
        else vitestStringify(calls[i]);
      }
    }
    // formatReturns: each result's value diffed against the expected one, or the result printed when that is falsy
    function returnsReads(results, value) {
      for (let i = 0; i < results.length; i++) {
        if (value) vitestDiff(value, results[i].value);
        else vitestStringify(results[i]);
      }
    }
    // err.toString(), with the realm's Error.prototype.toString as captured when no object on the way to it has one
    function errorText(err) {
      for (let o = err; o !== null && o !== ErrorPrototype; o = ObjectGetPrototypeOf(o))
        if (ObjectPrototypeHasOwnProperty(o, 'toString')) return err.toString();
      return apply(ErrorPrototypeToString, err, []);
    }
    // toThrow's reads before its check, by the form of its expectation: chai's assertThrows, which Vitest uses for a
    // string, a RegExp or no expectation, names the thrown value whenever it checks that something was thrown (with
    // no expectation, or not negated); a class's name is read whenever something was thrown or the check is negated
    function throwReadsBefore(threw, thrown, e, negated) {
      if (e === undefined || typeof e === 'string' || isRegExp(e)) {
        if (e !== undefined && negated) return undefined;
        if (hasPrototype(thrown, ErrorPrototype)) return errorText(thrown);
        if (typeof thrown === 'function') return thrown.name;
        return thrown;
      }
      if (typeof e === 'function' && (threw || negated)) e.name || e.prototype.constructor.name;
      return undefined;
    }
    // a failed toThrow's message reads, as Vitest makes them by the form of its expectation, and the sides its error
    // carries. fn is the subject its message prints: the function, or for a rejected promise the one Vitest puts in
    // its place; named is what throwReadsBefore gave
    function throwFailureReads(fn, threw, thrown, e, negated, named, scripted) {
      if (e === undefined) return chaiFailure(threw && negated ? '#{this} #{act}' : '#{this}', fn, [undefined, named]);
      if (typeof e === 'string' || isRegExp(e)) {
        if (!threw) return chaiFailure('#{this}', fn, [null, named]);
        // the text chai says it got: the thrown value's message, read as it checks that there is one
        let got = '';
        if (thrown && thrown.message) got = thrown.message;
        else if (typeof thrown === 'string') got = thrown;
        return chaiFailure(negated ? '#{this} #{exp}' : '#{this} #{exp} #{act}', fn, [e === '' ? /^$/ : e, got]);
      }
      // Vitest's own failure when nothing was thrown carries no sides
      if (!threw) return undefined;
      if (typeof e === 'function' || isAsym(e) || scripted) return chaiFailure('', fn, [e, thrown]);
      return chaiFailure('#{exp}', fn, [e, thrown]);
    }

    // Vitest's getObjectKeys: own enumerable string keys, then own symbols whose descriptor is enumerable
    function subsetKeys(o) {
      const keys = keysOf(o), symbols = getOwnPropertySymbols(o);
      for (let i = 0; i < symbols.length; i++) {
        const d = getOwnPropertyDescriptor(o, symbols[i]);
        if (d !== undefined && d.enumerable) append(keys, symbols[i]);
      }
      return keys;
    }
    // hasPropertyInObject: an own key of the object or of a prototype before Object.prototype
    function inSubset(o, key) {
      if (!o || typeof o !== 'object' || o === ObjectPrototype) return false;
      return apply(hasOwn, o, [key]) || inSubset(ObjectGetPrototypeOf(o), key);
    }
    // Whether no read Vitest makes of v can run code, so that a matcher can leave out the reads it makes on every call:
    // v is a primitive, or a plain object, array or function with no accessor, symbol key or key that Vitest's
    // printing calls or looks for (READ_KEYS), and only such values inside it, and the prototypes it reaches have none
    // of those keys either. A matcher whose sample is such a value counts as one (ADR 0334)
    const READ_KEYS = ['toJSON', 'then', 'inspect', 'asymmetricMatch', '$$typeof', 'nodeType', 'constructor',
      '@@__IMMUTABLE_ITERABLE__@@', '@@__IMMUTABLE_RECORD__@@'];
    function quietPrototype(p, ctor, symbolCount, nameCount) {
      if (getOwnPropertySymbols(p).length !== symbolCount || ObjectGetOwnPropertyNames(p).length !== nameCount)
        return false;
      for (let i = 0; i < READ_KEYS.length; i++)
        if (READ_KEYS[i] !== 'constructor' && ObjectPrototypeHasOwnProperty(p, READ_KEYS[i])) return false;
      const d = getOwnPropertyDescriptor(p, 'constructor');
      if (d === undefined || !ObjectPrototypeHasOwnProperty(d, 'value') || d.value !== ctor) return false;
      // (Vitest's getObjectSubset reads constructor.name)
      const n = getOwnPropertyDescriptor(ctor, 'name');
      return n !== undefined && ObjectPrototypeHasOwnProperty(n, 'value');
    }
    // a primitive, whose Object.prototype.toString, which chai's objDisplay calls, reads its wrapper prototype's
    // Symbol.toStringTag: quiet while that is data or missing
    const WRAPPER_PROTOTYPES = { __proto__: null, number: NumberPrototype, string: StringPrototype,
      boolean: BooleanPrototype, bigint: BigIntPrototype, symbol: SymbolPrototype };
    function quietPrimitive(v) {
      const p = WRAPPER_PROTOTYPES[typeof v];
      if (p === undefined) return true;
      const d = getOwnPropertyDescriptor(p, SymbolToStringTag);
      return d === undefined ? quietPrototype(ObjectPrototype, ObjectCtor0, PROTO_SYMBOLS[0], PROTO_NAMES[0]) :
        ObjectPrototypeHasOwnProperty(d, 'value');
    }
    function quietReads(v) {
      if (!shared || shared.objectKeyKinds === undefined) return false;
      if (v === null || (typeof v !== 'object' && typeof v !== 'function')) return quietPrimitive(v);
      const K = shared.KINDS;
      // each intrinsic prototype is checked once, when the walk first meets a value that inherits from it
      let seen = null, checked = 0;
      const quietProto = (bit, p, ctor, symbolCount, nameCount) => {
        if ((checked & bit) !== 0) return true;
        if (!quietPrototype(p, ctor, symbolCount, nameCount)) return false;
        checked |= bit;
        return true;
      };
      const objectProto = () => quietProto(1, ObjectPrototype, ObjectCtor0, PROTO_SYMBOLS[0], PROTO_NAMES[0]);
      const walk = (x) => {
        if (x === null || (typeof x !== 'object' && typeof x !== 'function')) return true;
        if (seen === null) seen = new SetCtor();
        else if (apply(setHas, seen, [x])) return true;
        apply(setAdd, seen, [x]);
        if (isAsym(x)) {
          // (the keys Vitest looks up on the matcher itself reach Object.prototype)
          const spec = specOf(x);
          return objectProto() && (!spec.hasSample || walk(spec.sample));
        }
        // (the key bits cost a list only of an object's own keys other than its elements)
        const kinds = shared.objectKeyKinds(x);
        if ((kinds & (K.PROXY_KEYS | K.ACCESSORS | K.SYMBOL_KEYS)) !== 0 || (kinds >> K.SLOT_SHIFT) !== 0) return false;
        const proto = ObjectGetPrototypeOf(x);
        if (typeof x === 'function')
          return proto === FunctionPrototype && (kinds & K.NAMED_KEYS) === 0 &&
            quietProto(4, FunctionPrototype, FunctionCtor0, PROTO_SYMBOLS[2], PROTO_NAMES[2]) && objectProto() &&
            quietFunctionName(x);
        if (isArray(x)) {
          const n = x.length;
          if (proto !== ArrayPrototype || shared.denseLength(x) !== n || (kinds & K.NAMED_KEYS) !== 0 ||
            !quietProto(2, ArrayPrototype, ArrayCtor0, PROTO_SYMBOLS[1], PROTO_NAMES[1]) || !objectProto()) return false;
          for (let i = 0; i < n; i++) {
            const item = x[i];
            if (item !== null && (typeof item === 'object' || typeof item === 'function') && !walk(item)) return false;
          }
          return true;
        }
        if (proto !== null && (proto !== ObjectPrototype || !objectProto())) return false;
        // (loupe reads every own string key, enumerable or not)
        const keys = ObjectGetOwnPropertyNames(x);
        for (let i = 0; i < keys.length; i++)
          if (ArrayPrototypeIncludes(READ_KEYS, keys[i]) || !quietObjectKey(keys[i]) || !walk(x[keys[i]])) return false;
        return true;
      };
      return walk(v);
    }
    // a descriptor's own field: a field it lacks is not looked up on Object.prototype
    const descriptorField = (d, k) => (ObjectPrototypeHasOwnProperty(d, k) ? d[k] : undefined);
    const sameProperty = (d, start) => d !== undefined &&
      descriptorField(d, 'value') === descriptorField(start, 'value') &&
      descriptorField(d, 'get') === descriptorField(start, 'get') && descriptorField(d, 'set') === descriptorField(start, 'set');
    // a key of a plain object that Object.prototype also has: Vitest's getObjectSubset reads it on the expected value,
    // which reaches Object.prototype's property when that value lacks it, so that property must be as it started
    function quietObjectKey(key) {
      const at = ArrayPrototypeIndexOf(OBJECT_PROTO_KEYS, key);
      return at < 0 || sameProperty(getOwnPropertyDescriptor(ObjectPrototype, key), OBJECT_PROTO_PROPERTIES[at]);
    }
    // loupe reads a function's name, which a function without its own reaches on Function.prototype
    function quietFunctionName(fn) {
      const d = getOwnPropertyDescriptor(fn, 'name');
      if (d !== undefined) return ObjectPrototypeHasOwnProperty(d, 'value');
      return sameProperty(getOwnPropertyDescriptor(FunctionPrototype, 'name'), FUNCTION_PROTO_NAME);
    }

    // getObjectSubset(actual, expected): the part of the received value toMatchObject prints, which Vitest makes on
    // every call before it checks the result
    // A pair of arrays met again is walked once: Vitest maps it again on every path that reaches it, which takes 2^n
    // steps through n arrays that each hold the next one twice
    function vitestSubset(object, subset) {
      const seen = new WeakMapCtor(), arrays = new WeakMapCtor();
      const walk = (object, subset) => {
        if (isArray(object)) {
          if (isArray(subset) && subset.length === object.length) {
            let bySubset = WeakMapPrototypeGet(arrays, object);
            if (bySubset === undefined) WeakMapPrototypeSet(arrays, object, bySubset = new WeakMapCtor());
            else if (WeakMapPrototypeHas(bySubset, subset)) return WeakMapPrototypeGet(bySubset, subset);
            const out = [];
            WeakMapPrototypeSet(bySubset, subset, out);
            // (subset.map: a hole in the subset stays one, and each element is read before the received one)
            for (let i = 0; i < subset.length; i++) {
              if (!(i in subset)) continue;
              const sub = subset[i];
              put(out, i, walk(object[i], sub));
            }
            return out;
          }
        } else if (hasPrototype(object, DatePrototype)) {
          return object;
        } else if (isPropertyShape(object) && isPropertyShape(subset)) {
          if (partialMatch(object, subset)) return subset;
          const trimmed = {};
          WeakMapPrototypeSet(seen, object, trimmed);
          if (typeof object.constructor === 'function' && typeof object.constructor.name === 'string')
            ObjectDefineProperty(trimmed, 'constructor', { __proto__: null, enumerable: false, value: object.constructor });
          const keys = subsetKeys(object);
          for (let i = 0; i < keys.length; i++) {
            const key = keys[i];
            if (inSubset(subset, key)) {
              put(trimmed, key, WeakMapPrototypeHas(seen, object[key]) ? WeakMapPrototypeGet(seen, object[key])
                : walk(object[key], subset[key]));
            } else if (!WeakMapPrototypeHas(seen, object[key])) {
              if (isPropertyShape(object[key])) subsetKeys(object[key]);
              walk(object[key], subset[key]);
            }
          }
          if (subsetKeys(trimmed).length > 0) return trimmed;
        }
        return object;
      };
      return walk(object, subset);
    }

    // a snapshot's text: one line break before and after a multi-line value (AddSnapshotLineBreaks)
    const addSnapshotLineBreaks = (t) => (StringPrototypeIncludes(t, '\n') ? '\n' + t + '\n' : t);
    const isPropertyShape = (v) => v !== null && typeof v === 'object';
    const isMergeObject = (v) => isPropertyShape(v) && !isArray(v);
    // the received value with the matcher's property shape put over it, for printing, as Vitest's deepMergeSnapshot
    // puts it: at the top or under a key, a received value that is not an object other than an array keeps its place
    // below such an object shape (a shape without keys matches a primitive, a shape with index keys an array; its
    // isObject excludes arrays), while an array element takes the shape's place (its deepMergeArray; an element that is
    // itself an array below an object shape makes Vitest throw, and the shape is stored)
    function mergePropertyShape(actual, shape, element) {
      if (isAsym(shape)) return shape;
      if (isArray(actual) && isArray(shape)) {
        const merged = copyList(actual);
        for (let i = 0; i < shape.length; i++) if (i in shape) put(merged, i, mergePropertyShape(actual[i], shape[i], true));
        return merged;
      }
      if (isMergeObject(actual) && isMergeObject(shape)) {
        const merged = {};
        const ak = keysOf(actual), as = getOwnPropertySymbols(actual), sk = keysOf(shape);
        for (let i = 0; i < ak.length; i++) put(merged, ak[i], actual[ak[i]]);
        for (let i = 0; i < as.length; i++) if (apply(propertyIsEnumerable, actual, [as[i]])) put(merged, as[i], actual[as[i]]);
        for (let i = 0; i < sk.length; i++) put(merged, sk[i], mergePropertyShape(actual[sk[i]], shape[sk[i]], false));
        return merged;
      }
      if (!element && isMergeObject(shape)) return actual;
      return shape;
    }
    // an inline snapshot's common indentation removed, as Vitest's dedent does
    function stripInlineIndentation(value) {
      const text = toLF(value);
      const lines = StringPrototypeSplit(text, '\n');
      if (lines.length <= 2 || StringPrototypeTrim(lines[0]) !== '' || StringPrototypeTrim(lines[lines.length - 1]) !== '') return text;
      let indentation = '';
      for (let i = 1; i < lines.length - 1; i++)
        if (StringPrototypeTrim(lines[i]) !== '') { indentation = RegExpPrototypeExec(/^[ \t]*/, lines[i])[0]; break; }
      if (indentation === '') return text;
      for (let i = 1; i < lines.length - 1; i++)
        if (lines[i] !== '') {
          if (!StringPrototypeStartsWith(lines[i], indentation)) return text;
          lines[i] = StringPrototypeSlice(lines[i], indentation.length);
        }
      lines[lines.length - 1] = '';
      return ArrayPrototypeJoin(lines, '\n');
    }
    let snapshotTestName = '';
    function requireSnapshots(name) {
      if (!snapshotNatives || !snapshotNatives.available())
        throw new Error(`${name} is only available when a snapshot host is installed`);
    }
    // the snapshot text a toMatchSnapshot or toMatchInlineSnapshot compares, reached as Vitest 4.1.10's
    // SnapshotClient.match and SnapshotState.match reach it. A step that ends the match early first counts the
    // snapshot's key and marks it checked, so its stored entry is neither obsolete nor removed by -u: a received value
    // that is no object under a property shape, and a comparison of the shape that throws or does not match, call
    // check(false), as SnapshotClient.match calls markAsChecked; a serializer that throws calls check(inline), as
    // SnapshotState.match has counted the key by then and, for an inline matcher, left an external entry of that key
    // unchecked. The shape is put over the value between them, where an error counts nothing, as in Vitest. The key is
    // taken after the comparison and the serializer run. Vitest's SnapshotState.match takes it before serializing, so
    // a snapshot taken inside a serializer gets the number before the outer one's here, after it in Vitest; and
    // Vitest's probeExpectedSnapshot names the key before the comparison, so when an asymmetricMatch takes a snapshot
    // and then fails, Vitest marks the key the inner snapshot used and leaves the next one unchecked, where this marks
    // the next key
    function snapshotText(actual, properties, hasProperties, hint, inline, message) {
      const check = (keepExternal) => snapshotNatives.check(snapshotTestName, hint, keepExternal);
      let value = actual;
      if (hasProperties) {
        if (!isPropertyShape(actual)) {
          check(false);
          throw new Error('Received value must be an object when the matcher has properties');
        }
        let matched;
        try { matched = partialMatch(actual, properties); } catch (e) { check(false); throw e; }
        if (!matched) {
          check(false);
          failed(prefixed(message, 'Snapshot properties mismatched'));
        }
        value = mergePropertyShape(actual, properties);
      }
      try { return addSnapshotLineBreaks(formatSnapshot(value)); } catch (e) { check(inline); throw e; }
    }

    let addCustomMatcher, runPromiseMatcher, forwardPromiseMatcher;
    // the promise of a Promise of the realm's (a subclass's included) settled by p's own state: the handlers' result,
    // or their exception. The realm's then registers them, as on main, whatever a script made of then; the Promise
    // that then makes through p's species (a constructor a script put on Promise.prototype.constructor or
    // Promise[Symbol.species]) is left unread, so no species decides the outcome. A value that only inherits
    // Promise.prototype makes then throw here, before any handler is registered
    function settledByState(p, handlers) {
      let resolve, reject;
      const settled = new PromiseIntrinsic((res, rej) => { resolve = res; reject = rej; });
      const settle = (f) => (x) => {
        try {
          resolve(f(x));
        } catch (e) {
          reject(e);
        }
      };
      apply(promiseThen, p, [settle(handlers[0]), settle(handlers[1])]);
      return settled;
    }

    // the subject of .resolves or .rejects, as Vitest 4.1.10's (@vitest/expect) takes it when the property is read: a
    // value whose then is not a function is refused. .rejects calls no function it is given, where Vitest's does
    function thenable(actual, mode) {
      if (typeof (actual === null || actual === undefined ? undefined : actual.then) !== 'function')
        throw new TypeError(`You must provide a Promise to expect() when using .${mode}, not '${typeof actual}'.`);
      return actual;
    }

    class Expectation {
      #actual; #not; #rejection; #message;
      constructor(actual, negated, rejection, message) {
        this.#actual = actual; this.#not = negated; this.#rejection = rejection; this.#message = message;
      }
      get not() { return new Expectation(this.#actual, true, this.#rejection, this.#message); }
      get resolves() { return new PromiseExpectation(thenable(this.#actual, 'resolves'), this.#not, 'resolves', this.#message); }
      get rejects() { return new PromiseExpectation(thenable(this.#actual, 'rejects'), this.#not, 'rejects', this.#message); }
      // a matcher's verdict: pass, or fail with the message for its polarity. vitest, when given, makes the reads
      // Vitest's message makes on that failure and returns the sides its error carries for the runner
      #check(ok, message, vitest) {
        if (ok !== this.#not) return;
        // the text, which runs no code, prints the value as it is before the reads Vitest's message makes, as
        // Vitest's inspector meets each property before reading it
        const text = message(this.#not ? ' not' : '');
        let sides;
        // (a read that throws ends the message the text began)
        try { sides = vitest === undefined ? undefined : vitest(this.#not); } catch (e) { endMessage(); throw e; }
        this.#fail(text, sides);
      }
      // a failure of the expectation's own, its message first (expect(actual, message))
      #fail(text, sides) { failed(prefixed(this.#message, text), sides); }
      #mock(name) {
        if (isMock(this.#actual)) return this.#actual.mock;
        this.#fail('Value must be a mock or spy function');
      }

      toBe(...args) {
        requireExactly(args, 1, 'toBe');
        const a = this.#actual, e = arg(args, 0);
        const same = ObjectIs(a, e);
        // on a mismatch Vitest names the deep equality that would pass, trying toStrictEqual's, then toEqual's, and
        // its message then prints the received value twice
        const deep = !same && (strictEquals(a, e) || looseEquals(a, e));
        this.#check(same, (n) => `Expected ${show(a)}${n} to be ${show(e)}`,
          (n) => chaiFailure(!n && deep ? '#{this} #{exp} #{this}' : '#{this} #{exp}', a, [e, a]));
      }
      toEqual(...args) {
        requireExactly(args, 1, 'toEqual');
        const a = this.#actual, e = arg(args, 0);
        this.#check(looseEquals(a, e), (n) => unequal(a, e, n, 'to equal'), () => chaiFailure('#{this} #{exp}', a, [e, a]));
      }
      toStrictEqual(...args) {
        requireExactly(args, 1, 'toStrictEqual');
        const a = this.#actual, e = arg(args, 0);
        this.#check(strictEquals(a, e), (n) => unequal(a, e, n, 'to strictly equal'),
          () => chaiFailure('#{this} #{exp}', a, [e, a]));
      }
      toMatchSnapshot(...args) {
        if (this.#not) throw new Error('toMatchSnapshot cannot be used with "not"');
        requireSnapshots('toMatchSnapshot');
        let properties, hasProperties = false, hint = '';
        if (args.length > 0) {
          if (isPropertyShape(arg(args, 0)) || arg(args, 0) === null) { properties = arg(args, 0); hasProperties = true; }
          else if (typeof arg(args, 0) === 'string') hint = arg(args, 0);
        }
        if (args.length > 1 && typeof arg(args, 0) !== 'string' && arg(args, 1)) hint = String(arg(args, 1));
        const received = snapshotText(this.#actual, properties, hasProperties, hint, false, this.#message);
        const outcome = snapshotNatives.matchExternal(snapshotTestName, hint, received), ok = outcome[0], message = outcome[1];
        if (!ok) this.#fail(message);
      }
      toMatchInlineSnapshot(...args) {
        if (this.#not) throw new Error('toMatchInlineSnapshot cannot be used with "not"');
        requireSnapshots('toMatchInlineSnapshot');
        let properties, hasProperties = false, inline = '', hasInline = false, hint = '', argumentIndex = 0;
        if (args.length > 0) {
          if (isPropertyShape(arg(args, 0)) || arg(args, 0) === null) {
            properties = arg(args, 0); hasProperties = true; argumentIndex = 1;
          } else if (typeof arg(args, 0) === 'string') { inline = stripInlineIndentation(arg(args, 0)); hasInline = true; }
        }
        if (args.length > 1) {
          const a = arg(args, 1);
          if (typeof arg(args, 0) === 'string' && a) hint = String(a);
          else if (typeof a === 'string' && a !== '') {
            inline = stripInlineIndentation(a); hasInline = true; argumentIndex = 1;
          } else if (a) throw new Error('toMatchInlineSnapshot inline snapshot must be a string');
        }
        if (args.length > 2 && arg(args, 2)) hint = String(arg(args, 2));
        const received = snapshotText(this.#actual, properties, hasProperties, hint, true, this.#message);
        const outcome = snapshotNatives.matchInline(snapshotTestName, hint, received, inline, hasInline, argumentIndex);
        const ok = outcome[0], message = outcome[1];
        if (!ok) this.#fail(message);
      }
      toContainEqual(...args) {
        requireExactly(args, 1, 'toContainEqual');
        const a = this.#actual, e = arg(args, 0);
        if (!isArray(a) && !isSet(a)) {
          if (this.#not) return;
          return this.#fail('Expected an array or a Set but received ' + show(a));
        }
        const items = isSet(a) ? setMembers(a) : a;
        let found = false;
        for (let i = 0; i < items.length && !found; i++) found = plainEquals(items[i], e);
        this.#check(found, (n) => `Expected ${show(a)}${n} to contain equal ${show(e)}`,
          () => chaiFailure('#{this} #{exp}', a, [e]));
      }
      toMatchObject(...args) {
        requireExactly(args, 1, 'toMatchObject');
        const a = this.#actual, e = arg(args, 0);
        const ok = partialMatch(a, e);
        // Vitest makes the part of the received value its message prints on every call, then prints the received
        // value and the expected one, and its error carries that part. When no read of either value can run code,
        // the part is made only for a failure
        const quiet = quietReads(a) && quietReads(e);
        let early;
        if (!quiet) early = vitestSubset(a, e);
        this.#check(ok, (n) => unequal(a, e, n, 'to match object'), () => {
          const subset = quiet ? vitestSubset(a, e) : early;
          chaiMessage('#{this} #{exp}', a, subset, e);
          chaiOperatorReads(e);
          return { actual: subset, expected: e, showDiff: true };
        });
      }
      toMatch(...args) {
        requireExactly(args, 1, 'toMatch');
        const a = this.#actual, e = arg(args, 0);
        if (typeof a !== 'string') return this.#not ? undefined : this.#fail('Expected a string but received ' + show(a));
        const regExp = isRegExp(e);
        if (typeof e !== 'string' && !regExp)
          return this.#not ? undefined : this.#fail('Expected a string pattern or RegExp but received ' + show(e));
        const description = regExp ? String(e) : e;
        this.#check(regExp ? firstMatch(e, a) : StringPrototypeIncludes(a, e), (n) => `Expected ${show(a)}${n} to match ${description}`,
          () => chaiFailure('#{this} #{exp}', a, [e, a]));
      }
      // each prints the received value, and its error carries the value it compares with as the expected side
      toBeNull() {
        const a = this.#actual;
        this.#check(a === null, (n) => `Expected ${show(a)}${n} to be null`, () => chaiFailure('#{this}', a, [null, a]));
      }
      toBeUndefined() {
        const a = this.#actual;
        this.#check(a === undefined, (n) => `Expected ${show(a)}${n} to be undefined`,
          () => chaiFailure('#{this}', a, [undefined, a]));
      }
      toBeDefined() {
        const a = this.#actual;
        this.#check(a !== undefined, (n) => `Expected ${show(a)}${n} to be defined`, () => chaiFailure('#{this}', a, [a]));
      }
      toBeTruthy() {
        const a = this.#actual;
        this.#check(!!a, (n) => `Expected ${show(a)}${n} to be truthy`, () => chaiFailure('#{this}', a, [true, a]));
      }
      toBeFalsy() {
        const a = this.#actual;
        this.#check(!a, (n) => `Expected ${show(a)}${n} to be falsy`, () => chaiFailure('#{this}', a, [false, a]));
      }
      // NaN after ToNumber, so a non-numeric string is NaN too
      toBeNaN() {
        const a = this.#actual;
        let nan = false;
        try { nan = NumberIsNaN(Number(a)); } catch {}
        this.#check(nan, (n) => `Expected ${show(a)}${n} to be NaN`, () => chaiFailure('#{this}', a, [NaN, a]));
      }
      toBeGreaterThan(...args) { this.#compare(args, 'toBeGreaterThan', 'greater than', (a, e) => a > e); }
      toBeGreaterThanOrEqual(...args) {
        this.#compare(args, 'toBeGreaterThanOrEqual', 'greater than or equal to', (a, e) => a >= e);
      }
      toBeLessThan(...args) { this.#compare(args, 'toBeLessThan', 'less than', (a, e) => a < e); }
      toBeLessThanOrEqual(...args) {
        this.#compare(args, 'toBeLessThanOrEqual', 'less than or equal to', (a, e) => a <= e);
      }
      #compare(args, name, words, op) {
        requireExactly(args, 1, name);
        const a = this.#actual, e = arg(args, 0);
        // (Vitest's message writes the two numbers into its text, and its error shows no diff)
        this.#check(op(a, e), (n) => `Expected ${show(a)}${n} to be ${words} ${show(e)}`, () => chaiFailure('', a, [e, a, false]));
      }
      toContain(...args) {
        requireExactly(args, 1, 'toContain');
        const a = this.#actual, e = arg(args, 0);
        let found = false;
        if (typeof a === 'string') found = StringPrototypeIncludes(a, typeof e === 'string' ? e : showData(e));
        else if (isArray(a)) found = ArrayPrototypeIncludes(a, e);
        else if (isSet(a)) found = apply(setHas, a, [e]);
        // Vitest compares two strings itself; otherwise chai's include searches a copy of the elements, building
        // both its messages with the item's text on every call, and its error carries the copy and no diff
        let vitest;
        if (typeof a === 'string' && typeof e === 'string') vitest = () => chaiFailure('#{this} #{exp}', a, [e, a]);
        else if (typeof a === 'string' || isArray(a) || isSet(a)) {
          const copy = typeof a === 'string' ? stringChars(a) : isSet(a) ? setMembers(a) : copyList(a);
          if (!quietReads(e)) {
            loupeText(e, 40);
            loupeText(e, 40);
          }
          vitest = () => chaiFailure('#{this}', copy, []);
        }
        this.#check(found, (n) => `Expected ${show(a)}${n} to contain ${show(e)}`, vitest);
      }
      // Vitest's message prints the received value and the type it expects, and its error carries the type and the
      // received value's typeof
      toBeTypeOf(...args) {
        requireExactly(args, 1, 'toBeTypeOf');
        const a = this.#actual, e = arg(args, 0), type = typeof a;
        this.#check(type === e, (n) => `Expected ${show(a)}${n} to be type of ${show(e)}`,
          () => chaiFailure('#{this} #{exp}', a, [e, type]));
      }
      toBeInstanceOf(...args) {
        requireExactly(args, 1, 'toBeInstanceOf');
        const a = this.#actual, C = arg(args, 0);
        let ok = false;
        // the wrapper constructors match primitives, Object any object, Function anything callable
        if (C === FunctionCtor) ok = typeof a === 'function';
        else if (C === Array) ok = isArray(a);
        else if (C === ObjectCtor) ok = isObject(a);
        else if (C === StringCtor) ok = typeof a === 'string';
        else if (C === NumberCtor) ok = typeof a === 'number';
        else if (C === BooleanCtor) ok = typeof a === 'boolean';
        else if (typeof C === 'function' && isObject(a)) ok = a instanceof C;
        // chai reads the class's name for its message on every call (getName)
        if (typeof C === 'function') C.name;
        this.#check(ok, (n) => `Expected ${describeInstance(a)}${n} to be an instance of ${describeConstructor(C)}`,
          () => chaiFailure('#{this}', a, []));
      }
      toHaveLength(...args) {
        requireExactly(args, 1, 'toHaveLength');
        const a = this.#actual, e = arg(args, 0);
        const n = Number(e);
        // chai reads an object's length as a property, checks that it has one, and reads it again for the count it
        // prints (a Set's and a Map's size is read inside)
        let count = isSet(a) || isMap(a) ? sizeOf(a) : typeof a === 'string' ? a.length : undefined, counted = false;
        if (isObject(a) && !isSet(a) && !isMap(a)) {
          a.length;
          if ('length' in a) { count = a.length; counted = true; }
        } else counted = count !== undefined;
        let ok;
        // a Set and a Map report their entry count as size rather than length
        if (isArray(a)) ok = a.length === n;
        else if (isSet(a) || isMap(a)) ok = sizeOf(a) === n;
        else if (isObject(a)) ok = ObjectGetOwnPropertyNames(a).length === n;
        else if (typeof a === 'string') ok = a.length === n;
        else ok = Number(a) === n;
        this.#check(ok, (m) => `Expected ${show(a)}${m} to have length ${show(e)}`,
          counted ? (m) => chaiFailure(m ? '#{this} #{act}' : '#{this} #{exp} #{act}', a, [e, count], true) : undefined);
      }
      toHaveProperty(...args) {
        if (args.length < 1 || args.length > 2)
          throw new Error(`toHaveProperty expects between 1 and 2 arguments but got ${args.length}`);
        const a = this.#actual, path = arg(args, 0);
        if (!isObject(a)) return this.#not ? undefined : this.#fail('Expected an object but received ' + show(a));
        if (typeof path !== 'string' && typeof path !== 'number' && !isArray(path))
          throw new TypeError('toHaveProperty expects a string or number path, or an array of path segments');
        const segments = pathSegments(path);
        let description = ArrayPrototypeJoin(segments, '.');
        let r;
        // a string or number path is first tried as one own key, so { 'a.b': 5 } has property 'a.b'
        if (!isArray(path) && ObjectPrototypeHasOwnProperty(a, String(path))) {
          r = { found: true, value: a[String(path)] };
          description = String(path);
        } else r = segments.length === 0 ? { found: false, value: undefined } : resolvePath(a, segments);
        const expectsValue = args.length === 2, e = arg(args, 1);
        // Vitest compares the expected value with the property's: equals(expected, value)
        const ok = r.found && (!expectsValue || plainEquals(e, r.value));
        // Vitest prints the expected value into both its messages on every call
        if (expectsValue && !quietReads(e)) objDisplay(e);
        this.#check(ok, (n) => {
          if (!expectsValue) return `Expected ${show(a)}${n} to have property ${description}`;
          if (n) return `Expected ${show(a)} not to have property ${description} with value ${show(e)}`;
          return `Expected ${show(a)} to have property ${description} with value ${show(e)} but received ` +
            show(r.value);
        }, () => chaiFailure('#{this}', a, [e, r.found ? r.value : undefined], true));
      }
      toThrow(...args) {
        // toThrow(undefined) is the no-argument form
        const hasExpectation = args.length > 0 && arg(args, 0) !== undefined, e = arg(args, 0);
        if (hasExpectation && typeof e !== 'string' && !isObject(e))
          throw new TypeError('toThrow expects a string, RegExp, error class, or Error instance');
        let threw = false, thrown;
        if (this.#rejection) { threw = true; thrown = this.#actual; } else {
          // (the expectation's message first, as Vitest's "expected 5 to be a function" starts with it)
          if (typeof this.#actual !== 'function')
            throw new TypeError(prefixed(this.#message, 'toThrow expects actual value to be a function'));
          try { apply(this.#actual, undefined, []); } catch (x) { threw = true; thrown = x; }
        }
        const named = throwReadsBefore(threw, thrown, hasExpectation ? e : undefined, this.#not);
        // (Vitest's check that the expectation is a matcher comes once something threw, or under .not)
        const scripted = hasExpectation && (threw || this.#not) && throwsMatcher(e);
        const ok = threw && (!hasExpectation || thrownMatches(thrown, e, scripted));
        if (ok !== this.#not) return;
        const sides = throwFailureReads(this.#rejection ? () => { throw thrown; } : this.#actual, threw, thrown,
          hasExpectation ? e : undefined, this.#not, named, scripted);
        const subject = this.#rejection ? 'the rejected promise' : 'the function';
        const what = hasExpectation ? ' to throw ' + throwExpectation(e) : ' to throw an exception';
        if (this.#not) this.#fail(`Expected ${subject} not${what} but it threw: ${describeThrown(thrown)}`, sides);
        if (threw) this.#fail(`Expected ${subject}${what} but it threw: ${describeThrown(thrown)}`, sides);
        this.#fail(`Expected ${subject}${what} but it did not throw`, sides);
      }
      toBeCloseTo(...args) {
        if (args.length < 1) throw new Error('toBeCloseTo expects at least 1 argument but got 0');
        const a = this.#actual, e = arg(args, 0);
        let precision = args.length >= 2 ? Number(arg(args, 1)) : 2;
        if (NumberIsNaN(precision)) precision = 0;
        const x = Number(a), y = Number(e);
        let ok;
        if (NumberIsNaN(x) || NumberIsNaN(y)) ok = NumberIsNaN(x) && NumberIsNaN(y);
        else if (!NumberIsFinite(x) || !NumberIsFinite(y)) ok = x === y;
        else {
          let tolerance;
          if (!NumberIsFinite(precision)) tolerance = precision > 0 ? 0 : Infinity;
          else if (precision > 308) tolerance = 0;
          else if (precision < -308) tolerance = Infinity;
          else tolerance = 0.5 * Math.pow(10, -precision);
          ok = tolerance === Infinity || Math.abs(x - y) < tolerance;
        }
        // (Vitest's error carries the expected number as its actual side, and shows no diff)
        this.#check(ok, (n) => `Expected ${show(a)}${n} to be close to ${show(e)} (precision: ${precision})`,
          () => chaiFailure('#{this} #{exp}', a, [e, a, false]));
      }

      // ---- mocks ----
      toHaveBeenCalled(...args) {
        requireExactly(args, 0, 'toHaveBeenCalled');
        const recorded = this.#mock().calls, calls = recorded.length;
        if ((calls > 0) !== this.#not) return;
        // Vitest's message for a mock that was called lists each call
        if (this.#not) callsReads(recorded, undefined);
        this.#fail(this.#not ? `Expected mock not to have been called but it was called ${calls} time(s)`
          : 'Expected mock to have been called but it was not called');
      }
      toHaveBeenCalledOnce(...args) {
        requireExactly(args, 0, 'toHaveBeenCalledOnce');
        const calls = this.#mock().calls.length;
        if ((calls === 1) !== this.#not) return;
        this.#fail(this.#not ? 'Expected mock not to have been called exactly once'
          : `Expected mock to have been called exactly once but was called ${calls} time(s)`);
      }
      toHaveBeenCalledTimes(...args) {
        const state = this.#mock();
        requireExactly(args, 1, 'toHaveBeenCalledTimes');
        if (!positiveInt(arg(args, 0), 0)) throw new TypeError('toHaveBeenCalledTimes expects a non-negative integer');
        const n = Number(arg(args, 0)), calls = state.calls.length;
        if ((calls === n) !== this.#not) return;
        this.#fail(this.#not ? `Expected mock not to have been called ${n} time(s)`
          : `Expected mock to have been called ${n} time(s) but was called ${calls} time(s)`);
      }
      toHaveBeenCalledWith(...args) {
        const calls = this.#mock().calls;
        const found = someList(calls, (c) => isArray(c) && argsEqual(c, args));
        // Vitest prints the expected arguments into its message on every call, and on a failure diffs each call
        // against them
        if (!quietReads(args)) objDisplay(args);
        if (found !== this.#not) return;
        callsReads(calls, args);
        this.#fail(this.#not ? 'Expected mock not to have been called with the specified arguments'
          : `Expected mock to have been called with the specified arguments (${calls.length} call(s) recorded)`);
      }
      // as toHaveBeenCalledWith, which Vitest's compares every call as, and the mock called exactly once
      toHaveBeenCalledExactlyOnceWith(...args) {
        const calls = this.#mock().calls;
        const found = someList(calls, (c) => isArray(c) && argsEqual(c, args)) && calls.length === 1;
        if (!quietReads(args)) objDisplay(args);
        if (found !== this.#not) return;
        callsReads(calls, args);
        this.#fail(this.#not ? 'Expected mock not to have been called exactly once with the specified arguments'
          : `Expected mock to have been called exactly once with the specified arguments (${calls.length} call(s) recorded)`);
      }
      toHaveBeenLastCalledWith(...args) {
        const calls = this.#mock().calls;
        // a failure prints the expected arguments, and its error carries them and the last call
        const last = calls.length === 0 ? undefined : calls[calls.length - 1];
        const sides = () => chaiFailure('#{exp}', undefined, [args, last], true);
        if (calls.length === 0)
          return this.#not ? undefined : this.#check(false, () => 'Expected mock to have been called but it was not called', sides);
        this.#check(argsEqual(last, args), (n) => (n ? 'Expected mock not to have been last called with the specified arguments'
          : 'Expected mock to have been last called with the specified arguments'), sides);
      }
      toHaveBeenNthCalledWith(...args) {
        const calls = this.#mock().calls;
        if (args.length < 1) throw new TypeError('toHaveBeenNthCalledWith requires at least 1 argument (call index)');
        if (!positiveInt(arg(args, 0), 1)) throw new TypeError('toHaveBeenNthCalledWith expects a positive integer index');
        const n = Number(arg(args, 0)), expected = filterList(args, (x, i) => i > 0);
        // a failure prints the expected arguments, and its error carries them and that call, showing a diff when
        // the mock was called that often
        const sides = () => chaiFailure('#{exp}', undefined, [expected, calls[n - 1], n <= calls.length], true);
        if (n > calls.length) {
          if (this.#not) return;
          return this.#check(false, () => `Call index ${n} is out of range (mock was called ${calls.length} time(s))`, sides);
        }
        this.#check(argsEqual(calls[n - 1], expected), (m) => (m ? `Expected call ${n} not to have the specified arguments`
          : `Expected call ${n} to have the specified arguments`), sides);
      }
      toHaveReturned(...args) {
        requireExactly(args, 0, 'toHaveReturned');
        const ok = someList(this.#mock().results, returned);
        if (ok !== this.#not) return;
        this.#fail(this.#not ? 'Expected mock not to have returned' : 'Expected mock to have returned at least once');
      }
      toHaveReturnedTimes(...args) {
        const state = this.#mock();
        requireExactly(args, 1, 'toHaveReturnedTimes');
        if (!positiveInt(arg(args, 0), 0)) throw new TypeError('toHaveReturnedTimes expects a non-negative integer');
        const n = Number(arg(args, 0)), count = filterList(state.results, returned).length;
        if ((count === n) !== this.#not) return;
        this.#fail(this.#not ? `Expected mock not to have returned ${n} time(s)`
          : `Expected mock to have returned ${n} time(s) but returned ${count} time(s)`);
      }
      toHaveReturnedWith(...args) {
        const state = this.#mock();
        requireExactly(args, 1, 'toHaveReturnedWith');
        const e = arg(args, 0);
        // Vitest compares the expected value with each result's: equals(value, result)
        const ok = someList(state.results, (r) => returned(r) && plainEquals(e, r.value));
        if (ok !== this.#not) return;
        // Vitest's message prints the expected value and diffs each result against it
        objDisplay(e);
        returnsReads(state.results, e);
        this.#fail(`Expected mock${this.#not ? ' not' : ''} to have returned with ${show(e)}`);
      }
      toHaveLastReturnedWith(...args) {
        const results = this.#mock().results;
        requireExactly(args, 1, 'toHaveLastReturnedWith');
        const e = arg(args, 0);
        const last = results.length === 0 ? undefined : results[results.length - 1];
        // a failure prints the expected value, and its error carries it and the last result's value
        const sides = () => chaiFailure('#{exp}', undefined, [e, last === undefined ? undefined : last.value]);
        if (results.length === 0)
          return this.#not ? undefined : this.#check(false, () => 'Expected mock to have returned but it was never called', sides);
        this.#check(returned(last) && plainEquals(last.value, e),
          (n) => `Expected mock${n} to have last returned with ${show(e)}`, sides);
      }
      toHaveNthReturnedWith(...args) {
        const results = this.#mock().results;
        requireExactly(args, 2, 'toHaveNthReturnedWith');
        if (!positiveInt(arg(args, 0), 1)) throw new TypeError('toHaveNthReturnedWith expects a positive integer index');
        const n = Number(arg(args, 0)), e = arg(args, 1);
        const r = results[n - 1];
        // a failure prints the expected value, and its error carries it and that result's value
        const sides = () => chaiFailure('#{exp}', undefined, [e, r === undefined ? undefined : r.value]);
        if (n > results.length) {
          if (this.#not) return;
          return this.#check(false, () => `Return index ${n} is out of range (mock returned ${results.length} time(s))`, sides);
        }
        this.#check(returned(r) && plainEquals(r.value, e), (m) => `Expected return ${n}${m} to be ${show(e)}`, sides);
      }

      // Vitest's matchers beyond GocciaScript's own set
      toBeOneOf(...args) {
        requireExactly(args, 1, 'toBeOneOf');
        const a = this.#actual, list = arg(args, 0);
        // Vitest's message prints the list, then the received value
        this.#check(asymMatch(toBeOneOf(list, false), a, plainEquals),
          (n) => `Expected ${show(a)}${n} to be one of ${show(list)}`, () => { vitestStringify(list); vitestStringify(a); });
      }
      toSatisfy(...args) {
        requireExactly(args, 1, 'toSatisfy');
        const a = this.#actual;
        // Vitest's message prints the predicate, then the received value
        this.#check(asymMatch(toSatisfy(arg(args, 0), false), a, looseEquals),
          (n) => `Expected ${show(a)}${n} to satisfy the predicate`, () => { vitestStringify(arg(args, 0)); vitestStringify(a); });
      }

      // custom matchers (expect.extend) run with the actual value and the polarity. A result that is an object with
      // a then method, such as an async matcher's Promise, is settled as Vitest's JestExtendPlugin settles it: the
      // assertion returns what result.then(settle) returns, and settle reads pass and message from the value it is
      // given, throwing the matcher's message when that fails. The then is the first one found on the result or its
      // prototypes below Object.prototype, so a then a script puts on Object.prototype makes no result a thenable.
      // When that is Promise.prototype's (an async matcher's Promise, or a subclass's that keeps it), the then is not
      // looked up, and the assertion returns a Promise of the library's own that settles in the turn
      // result.then(settle) would. A Promise whose prototype is Promise.prototype, with no constructor of its own, is
      // awaited while Promise.prototype.constructor is still the realm's Promise as a data property: for a Promise,
      // Await then asks no species and no then, so no script's built-in reaches the verdict (no script runs between
      // that check and the await). An object that only inherits Promise.prototype is no Promise: Await looks up its
      // then, as Vitest calls it. Any other is settled through the then the realm started with, whose species (another
      // constructor's, or a replaced Promise[Symbol.species]) builds only that then's own Promise: a species that
      // throws fails the assertion, but none can make a failing matcher pass. Its expect call has counted (see
      // expect), so one nobody awaits counts for its own test and never for a later one. It is made in the static
      // block (a script reaches the class through any expectation's constructor, so the library calls no member of it)
      static { addCustomMatcher = (name, fn) => {
        // the first object on o's chain below Object.prototype that has an own then, or null
        const thenHolder = (o) => {
          for (let p = o; p !== null && p !== ObjectPrototype; p = ObjectGetPrototypeOf(p))
            if (ObjectPrototypeHasOwnProperty(p, 'then')) return p;
          return null;
        };
        const awaited = async (p, settle) => settle(await p);
        const constructorIntact = () => {
          const d = getOwnPropertyDescriptor(PromisePrototype, 'constructor');
          return d !== undefined && ObjectPrototypeHasOwnProperty(d, 'value') && d.value === PromiseIntrinsic;
        };
        const settledThroughRealm = (p, settle) => new PromiseIntrinsic((resolve, reject) => {
          apply(promiseThen, p, [(v) => {
            try {
              resolve(settle(v));
            } catch (e) {
              reject(e);
            }
          }, reject]);
        });
        put(Expectation.prototype, name, function (...args) {
          const callArgs = [this.#actual];
          for (let i = 0; i < args.length; i++) append(callArgs, args[i]);
          const r = apply(fn, extendContext(this.#not), callArgs);
          // Vitest's JestExtendPlugin reads the result's pass, message, actual, expected and meta, in that order, and
          // its error carries actual and expected for the runner, with meta in its context
          const matcherOutcome = (v) => {
            const pass = v.pass, msg = v.message, actual = v.actual, expected = v.expected, meta = v.meta;
            return { pass, msg, result: v, sides: { actual, expected, showDiff: undefined, meta } };
          };
          const message = (o) => (typeof o.msg === 'function' ? apply(o.msg, o.result, []) : String(o.msg || name));
          const holder = r !== null && typeof r === 'object' ? thenHolder(r) : null;
          if (holder !== null) {
            const realm = holder === PromisePrototype;
            const thenable = realm || typeof r.then === 'function';
            if (thenable) {
              const negated = this.#not, own = this.#message;
              const settle = (v) => {
                const outcome = matcherOutcome(v);
                if (!!outcome.pass === negated) {
                  const e = new AssertionError(prefixed(own, message(outcome)));
                  WeakMapPrototypeSet(assertionSides, e, outcome.sides);
                  throw e;
                }
              };
              if (!realm) return r.then(settle);
              return ObjectGetPrototypeOf(r) === PromisePrototype && !ObjectPrototypeHasOwnProperty(r, 'constructor') &&
                constructorIntact() ? awaited(r, settle) : settledThroughRealm(r, settle);
            }
          }
          const outcome = matcherOutcome(r);
          this.#check(!!outcome.pass, () => message(outcome), () => outcome.sides);
        });
        forwardPromiseMatcher(name);
      }; }
    }
    // (by index: a for-of over an array would call the array iterator, which a script may have replaced)
    const ALIASES = [['toBeCalled', 'toHaveBeenCalled'], ['toBeCalledTimes', 'toHaveBeenCalledTimes'],
      ['toBeCalledWith', 'toHaveBeenCalledWith'], ['toThrowError', 'toThrow']];
    for (let i = 0; i < ALIASES.length; i++) put(Expectation.prototype, ALIASES[i][0], Expectation.prototype[ALIASES[i][1]]);

    // expect(promise).resolves / .rejects: each matcher waits for the outcome, then runs on the value or the reason
    // (made in its static block, as Expectation's custom matchers are: a script reaches the class through the
    // expectation's constructor)
    class PromiseExpectation {
      #actual; #not; #mode; #message;
      constructor(actual, negated, mode, message) {
        this.#actual = actual; this.#not = negated; this.#mode = mode; this.#message = message;
      }
      get not() { return new PromiseExpectation(this.#actual, true, this.#mode, this.#message); }
      static { runPromiseMatcher = (pe, name, args) => {
        const actual = pe.#actual, negated = pe.#not, mode = pe.#mode, message = pe.#message;
        // Vitest's messages: chai's inspect of the value, cut at 40 characters
        const handlers = [
          (v) => {
            if (mode === 'rejects')
              failed(`promise resolved "${loupeText(v, 40)}" instead of rejecting`,
                { actual: v, expected: new Error('rejected promise'), showDiff: true });
            const ex = new Expectation(v, negated, false, message);
            return apply(ex[name], ex, args);
          },
          (e) => {
            if (mode === 'resolves') {
              const error = new AssertionError(`promise rejected "${loupeText(e, 40)}" instead of resolving`);
              put(error, 'cause', e);
              throw error;
            }
            const ex = new Expectation(e, negated, true, message);
            return apply(ex[name], ex, args);
          }];
        // a Promise of the realm by its own state; anything else, a thenable or another realm's Promise, adopted as
        // Vitest's Promise.resolve adopts it, through its then
        if (isPromise(actual)) {
          try { return settledByState(actual, handlers); } catch (e) {
            // then refused a value that only inherits Promise.prototype, which is adopted; or a getter of a Promise's
            // (its constructor, its species) threw, and that throw stands, as Vitest's Promise.resolve(obj).then
            // throws it. Which of the two is told by the value's own slots (promiseState), not by reading a getter again
            if (promiseState === undefined || promiseState(actual) !== undefined) throw e;
            return settledByState(PromiseResolve(actual), handlers);
          }
        }
        return settledByState(new PromiseIntrinsic((resolve) => resolve(actual)), handlers);
      }; }
    }
    // expect.soft(value): expect(value)'s matchers, each of which records what it throws as a failure of the test the
    // expectation was made in and returns, as Vitest's soft assertion does (record, the test's softFailure); a
    // Promise one returns records its rejection and fulfils with undefined. One made outside a test throws from each
    // matcher before the matcher runs, as Vitest's does. Made in the static block, as Expectation's custom matchers are
    let addSoftMatcher;
    const ignore = () => undefined;
    class SoftExpectation {
      #inner; #record;
      constructor(inner, record) { this.#inner = inner; this.#record = record; }
      get not() { return new SoftExpectation(this.#inner.not, this.#record); }
      get resolves() { return new SoftExpectation(this.#inner.resolves, this.#record); }
      get rejects() { return new SoftExpectation(this.#inner.rejects, this.#record); }
      static { addSoftMatcher = (name) => {
        put(SoftExpectation.prototype, name, function (...args) {
          const inner = this.#inner, record = this.#record;
          if (record === null) throw new Error('expect.soft() can only be used inside a test');
          let r;
          try {
            r = apply(inner[name], inner, args);
          } catch (e) {
            record(e);
            return undefined;
          }
          if (isPromise(r)) return settledByState(r, [ignore, record]);
          // (an expect.extend matcher's thenable, settled through its own then, as Vitest settles it)
          if (r !== null && typeof r === 'object' && typeof r.then === 'function') return r.then(ignore, record);
          return r;
        });
      }; }
    }
    forwardPromiseMatcher = (name) => {
      put(PromiseExpectation.prototype, name, function (...args) { return runPromiseMatcher(this, name, args); });
      addSoftMatcher(name);
    };
    const matcherNames = ObjectGetOwnPropertyNames(Expectation.prototype);
    for (let i = 0; i < matcherNames.length; i++) {
      const name = matcherNames[i];
      if (name !== 'constructor' && name !== 'not' && name !== 'resolves' && name !== 'rejects')
        forwardPromiseMatcher(name);
    }

    // each call counts for expect.assertions and expect.hasAssertions before anything else runs, as Vitest counts its
    // expect calls: whatever the matcher then does, passes, fails, throws or is never called
    // expect(actual, message): Vitest 4.1.10's second argument, the message its failures start with (prefixed);
    // what follows it is ignored, as Vitest ignores it
    function expect(...args) {
      assertionCount++;
      if (args.length < 1) requireExactly(args, 1, 'expect');
      if (observeHeap !== undefined) apply(observeHeap, snapshotNatives, [arg(args, 0)]);
      return new Expectation(arg(args, 0), false, false, arg(args, 1));
    }
    put(expect, 'soft', (...args) => new SoftExpectation(apply(expect, undefined, args), softFailure));
    put(expect, 'anything', () => anything());
    put(expect, 'addSnapshotSerializer', (...args) => {
      requireExactly(args, 1, 'expect.addSnapshotSerializer');
      const before = copyList(snapshotSerializers);
      snapshotSerializers.length = 0;
      append(snapshotSerializers, arg(args, 0));
      for (let i = 0; i < before.length; i++) append(snapshotSerializers, before[i]);
    });
    put(expect, 'any', any);
    put(expect, 'arrayContaining', (s) => arrayContaining(s, false));
    put(expect, 'objectContaining', (s) => objectContaining(s, false));
    put(expect, 'stringContaining', (s) => stringContaining(s, false));
    put(expect, 'stringMatching', (s) => stringMatching(s, false));
    put(expect, 'closeTo', (s, p) => closeTo(s, p, false));
    put(expect, 'schemaMatching', (s) => schemaMatching(s, false));
    put(expect, 'toBeOneOf', (s) => toBeOneOf(s, false));
    put(expect, 'toSatisfy', (s) => toSatisfy(s, false));
    put(expect, 'toBeFasterThan', (s, o) => toBeFasterThan(s, o, false));
    put(expect, 'toBeSlowerThan', (s, o) => toBeSlowerThan(s, o, false));
    // expect.not holds the inverse matchers; there is no inverse of any or anything
    const expectNot = {
        arrayContaining: (s) => arrayContaining(s, true),
        objectContaining: (s) => objectContaining(s, true),
        stringContaining: (s) => stringContaining(s, true),
        stringMatching: (s) => stringMatching(s, true),
        closeTo: (s, p) => closeTo(s, p, true),
        schemaMatching: (s) => schemaMatching(s, true),
        toBeOneOf: (s) => toBeOneOf(s, true),
        toSatisfy: (s) => toSatisfy(s, true),
        toBeFasterThan: (s, o) => toBeFasterThan(s, o, true),
        toBeSlowerThan: (s, o) => toBeSlowerThan(s, o, true),
    };
    ObjectDefineProperty(expect, 'not', { __proto__: null, value: expectNot, configurable: true });
    put(expect, 'assertions', (n) => { expectedAssertions = n; });
    put(expect, 'hasAssertions', () => { needAssertions = true; });
    // expect.extend adds each matcher to every expectation and, as Vitest does, as an asymmetric matcher on expect and
    // expect.not, replacing what either already holds under its name
    put(expect, 'extend', (obj) => {
      const keys = keysOf(obj);
      for (let i = 0; i < keys.length; i++) {
        const name = keys[i], fn = obj[name];
        addCustomMatcher(name, fn);
        // Vitest makes a class for each matcher it adds, so two of its asymmetric matchers are of the same class only
        // when one call added both
        const family = new (class {})();
        WeakMapPrototypeSet(matcherFamilies, family, true);
        put(expect, name, (...sample) => customMatcher(name, fn, family, copyList(sample), false));
        put(expectNot, name, (...sample) => customMatcher(name, fn, family, copyList(sample), true));
      }
    });
    // expect.name(...sample) matches a value the matcher passes for: it is called with the value and the sample, and
    // this as in the assertion, with isNot set for expect.not.name, which matches a value the matcher fails for.
    // Vitest reads only pass from what it returns, so a result without one, or a matcher's Promise, does not match.
    // It prints as name<sample> in a message and toAsymmetricMatcher, its toString as name (not.name for expect.not).
    // A sample that holds the matcher prints it there as [Circular], as pretty-format prints a value it is inside of
    // (stringify starts afresh for each sample, so its own check for that cannot see the matcher). The guard belongs to
    // the matcher, not to one printing: a message that a getter in the sample prints while the matcher is printed shows
    // the matcher there as [Circular] too
    function customMatcher(name, fn, family, sample, inverse) {
      let printing = false;
      return matcher('custom', [name, 'not.' + name], sample, inverse, function match(v) {
        const callArgs = [v];
        for (let i = 0; i < sample.length; i++) append(callArgs, sample[i]);
        return not(this, !!apply(fn, extendContext(this.inverse), callArgs).pass);
      }, (spec) => ({
        display: () => {
          if (printing) return '[Circular]';
          printing = true;
          try { return spec.name + '<' + ArrayPrototypeJoin(mapList(sample, stringify), ', ') + '>'; }
          finally { printing = false; }
        },
        text: () => spec.name,
        // in a failure message each argument as Vitest's stringify prints it, with the depth of the message's place
        describe: (ctx) => {
          if (pastDepth(ctx)) return '[' + spec.text() + ']';
          const s = ctx.s.min ? { ...STRINGIFY_SETTINGS, messages: true, maxDepth: ctx.s.maxDepth } : ctx.s;
          return spec.name + '<' + toLF(ArrayPrototypeJoin(mapList(sample, (x) => format(x, s, '', ctx.depth + 1, [], false)),
            ', ')) + '>';
        },
        family,
        // Vitest compares two of them as objects: their polarity and sample, and under toStrictEqual their class
        equivalent: (other, eq) => other.kind === 'custom' && other.inverse === spec.inverse && eq(family, other.family) &&
          eq(sample, other.sample),
      }));
    }

    // ---------------- mocks ----------------
    const nameFunction = (f, value) => ObjectDefineProperty(f, 'name', { __proto__: null, value, configurable: true });
    function mock(...args) {
      if (args.length > 0 && typeof arg(args, 0) !== 'function')
        throw new TypeError('mock() expects a function argument or no arguments');
      return makeMock(arg(args, 0), 'Mock', 'mock');
    }
    const emptyImplementation = function () {};
    // functionName: the function's own name; mockName: what getMockName answers until the mock is given a name
    function makeMock(impl, functionName, mockName) {
      const state = { calls: [], results: [], instances: [], contexts: [], lastCall: undefined };
      let implementation = impl;
      const once = [];
      let name = mockName;
      // each call records its receiver as its context and its instance, as @vitest/spy 4.1.10 records them; a call
      // with new records what the implementation (an empty function without one) constructed for the mock, once it
      // has, and undefined when that threw
      const f = function (...args) {
        append(state.calls, args);
        state.lastCall = args;
        const context = new.target ? undefined : this;
        const at = state.contexts.length, instanceAt = state.instances.length;
        append(state.contexts, context);
        append(state.instances, context);
        const result = { type: 'incomplete', value: undefined };
        append(state.results, result);
        const fn = once.length ? ArrayPrototypeShift(once) : implementation;
        try {
          const v = new.target ? Reflect.construct(fn || emptyImplementation, args, new.target)
            : fn ? apply(fn, this, args) : undefined;
          result.type = 'return'; result.value = v;
          if (new.target) { state.contexts[at] = v; state.instances[instanceAt] = v; }
          return v;
        } catch (e) {
          result.type = 'throw'; result.value = e;
          throw e;
        }
      };
      ObjectDefineProperty(f, 'mock', { __proto__: null, get: () => state });
      nameFunction(f, functionName);
      put(f, MOCK, true);
      put(f, 'mockImplementation', (fn) => { implementation = fn; return f; });
      put(f, 'mockImplementationOnce', (fn) => { append(once, fn); return f; });
      put(f, 'mockReturnValue', (v) => f.mockImplementation(() => v));
      put(f, 'mockReturnValueOnce', (v) => f.mockImplementationOnce(() => v));
      put(f, 'mockResolvedValue', (v) => f.mockImplementation(() => PromiseResolve(v)));
      put(f, 'mockResolvedValueOnce', (v) => f.mockImplementationOnce(() => PromiseResolve(v)));
      put(f, 'mockRejectedValue', (v) => f.mockImplementation(() => PromiseReject(v)));
      put(f, 'mockRejectedValueOnce', (v) => f.mockImplementationOnce(() => PromiseReject(v)));
      put(f, 'mockReturnThis', () => f.mockImplementation(function () { return this; }));
      put(f, 'mockClear', () => {
        state.calls.length = 0; state.results.length = 0; state.instances.length = 0; state.contexts.length = 0;
        state.lastCall = undefined;
        return f;
      });
      // mockReset reinstates the implementation the mock was made with (a spy's the method it replaced) and its name
      put(f, 'mockReset', () => { f.mockClear(); implementation = impl; once.length = 0; name = mockName; return f; });
      put(f, 'mockRestore', () => { f.mockReset(); if (ObjectPrototypeHasOwnProperty(f, '__restore')) f.__restore(); return f; });
      put(f, 'getMockImplementation', () => implementation);
      put(f, 'mockName', (n) => { name = n; return f; });
      put(f, 'getMockName', () => name || 'mock');
      return f;
    }
    // a spy has the name of the function it replaces, if there is one and it has a name, and its mock name is the same
    function spy(orig) {
      const name = orig !== undefined && orig.name ? String(orig.name) : 'Mock';
      return makeMock(orig, name, name);
    }
    function spyOn(...args) {
      if (args.length < 2) requireExactly(args, 2, 'spyOn');
      return spyUnless(undefined, arg(args, 0), arg(args, 1), arg(args, 2));
    }
    // spyOn, but the function it would wrap stays in place and is the answer when stays(function) says so. As in
    // @vitest/spy 4.1.10 the spy is defined, not assigned: it takes the place of the getter, setter or value, or a
    // method's getter answers it, and the property keeps the rest as it was, its setter too, which is never called
    function spyUnless(stays, obj, key, access) {
      if (!isObject(obj)) throw new TypeError('spyOn expects first argument to be an object');
      if (typeof key !== 'string') throw new TypeError('spyOn expects second argument to be a string (method name)');
      if (!(key in obj)) throw new TypeError(`spyOn: cannot spy on non-existent property "${key}"`);
      const own = getOwnPropertyDescriptor(obj, key);
      let found = own;
      // a prototype is asked for only while the property is not found: that can run a proxy's trap
      for (let o = obj; found === undefined && (o = ObjectGetPrototypeOf(o)) !== null;)
        found = getOwnPropertyDescriptor(o, key);
      // none: a proxy that has the property and describes no such one
      const desc = ObjectAssign({ __proto__: null }, found === undefined ? { writable: true } : found);
      const isAccessor = access === 'get' || access === 'set';
      const orig = isAccessor ? desc[access] : obj[key];
      if (!isAccessor && typeof orig !== 'function') throw new TypeError(`spyOn: property "${key}" is not a function`);
      if (stays !== undefined && stays(orig)) return orig;
      const m = spy(orig);
      if (isAccessor) {
        // a data property's value and writable cannot stand beside a getter or setter
        delete desc.value;
        delete desc.writable;
        desc[access] = m;
      } else if (desc.get !== undefined) desc.get = () => m;
      else desc.value = m;
      // what the object does not have itself can be removed again, also when the one it inherits is not configurable
      if (own === undefined) desc.configurable = true;
      ObjectDefineProperty(obj, key, desc);
      put(m, '__restore', () => { if (own) ObjectDefineProperty(obj, key, ObjectAssign({ __proto__: null }, own)); else delete obj[key]; });
      return m;
    }

    // ---------------- running ----------------
    // which tests run, as Vitest 4.1.10's interpretTaskModes (@vitest/runner) decides it once the file is collected,
    // decided again at each run into runMode (mode stays as registered): a skip or todo suite makes each run test and suite in it skipped or todo, down
    // to a suite with a mode of its own, whose tests do not run; with a .only anywhere in the file, the innermost
    // .only of each suite runs and the rest is skipped; a suite none of whose children runs is skipped, so its hooks
    // do not run
    function resetModes(suite) {
      suite.runMode = suite.mode;
      const c = suite.children;
      for (let i = 0; i < c.length; i++) {
        if (c[i].kind === 'suite') resetModes(c[i].suite);
        else c[i].runMode = c[i].mode;
      }
    }
    // Vitest's someTasksAreOnly: a .only in the suite, at any depth
    function someOnly(suite) {
      const c = suite.children;
      for (let i = 0; i < c.length; i++)
        if (c[i].kind === 'test' ? c[i].runMode === 'only' : c[i].suite.runMode === 'only' || someOnly(c[i].suite)) return true;
      return false;
    }
    // Vitest's skipAllTasks and todoAllTasks
    function markAll(suite, to) {
      const c = suite.children;
      for (let i = 0; i < c.length; i++) {
        const o = c[i].kind === 'test' ? c[i] : c[i].suite;
        if (o.runMode !== 'run') continue;
        o.runMode = to;
        if (c[i].kind === 'suite') markAll(o, to);
      }
    }
    function interpretModes(suite, parentIsOnly) {
      const suiteIsOnly = parentIsOnly || suite.runMode === 'only';
      const c = suite.children;
      const hasSomeTasksOnly = hasOnly && someOnly(suite);
      let running = false;
      for (let i = 0; i < c.length; i++) {
        const isSuite = c[i].kind === 'suite';
        const o = isSuite ? c[i].suite : c[i];
        const inner = hasOnly && isSuite && someOnly(o);
        const include = hasSomeTasksOnly ? o.runMode === 'only' || inner : suiteIsOnly || o.runMode === 'only';
        if (hasOnly) {
          if (isSuite && include) { if (o.runMode === 'only') o.runMode = 'run'; }
          else if (o.runMode === 'run' && !include) o.runMode = 'skip';
          else if (o.runMode === 'only') o.runMode = 'run';
        }
        if (isSuite) {
          if (o.runMode === 'skip' || o.runMode === 'todo') markAll(o, o.runMode);
          else interpretModes(o, include);
        }
        if (o.runMode === 'run') running = true;
      }
      if (suite.runMode === 'run' && c.length > 0 && !running) suite.runMode = 'skip';
    }
    // hooks one after another; the first that fails ends them. returned gets what each hook that passed gave, and owners
    // each hook's owner, under which its timers are known. A hook that fails gives up what it left pending, its timers
    // and, when it threw at once, its jobs, before any of it runs, unless something of its suite or test runs after it
    // (followed), which may wait for that work: its timers are given up once that has run (ADR 0418). over: a test's
    // beforeEach hooks, which a hook nothing can settle ends without a failure of its own (the test has one), and so
    // does a test that ended meanwhile (its deadline expired, and a later test runs now), whether the hook it waited on
    // fulfilled or rejected
    // argsOf(i) gives the arguments of the hook at i
    async function runHooks(list, argsOf, returned, followed, owners, over) {
      for (let i = 0; i < list.length; i++) {
        const owner = { __proto__: null, passed: false, failed: false, gone: false, over: false, late: false };
        append(owners, owner);
        const point = work ? work.point() : undefined;
        let threw = true;
        try {
          const r = shared && shared.timers ? shared.timers.callOwned(owner, list[i], argsOf(i)) : apply(list[i], undefined, argsOf(i));
          threw = false;
          const waited = untilStalled(r);
          const v = await waited;
          if (over !== undefined && over()) return;
          if (stuckTest) {
            if (over === undefined) throw stuckHook();
            owner.failed = true;
            if (!followed()) abandonFailed(owners);
            return;
          }
          owner.passed = true;
          append(returned, waitedValue(r, waited, v));
        } catch (e) {
          // (one that skips its test has not failed, and what it started goes on)
          if (!isPendingError(e) && (over === undefined || !over())) {
            owner.failed = true;
            if (!followed()) {
              // once a hook has waited, its jobs have run, and what is queued may be another's
              if (threw && point !== undefined) work.discard(point[0], point[1], point[2]);
              abandonFailed(owners);
            }
          }
          throw e;
        }
      }
    }
    function abandonFailed(owners) { if (shared && shared.timers) shared.timers.abandonFailed(owners); }
    // the failure of a hook that waited on what nothing can settle, or whose wait spent the timer limit: the wait ended,
    // and what follows the hook has a whole limit again. Its timers go as those of a hook that threw do (runHooks), and
    // those of the hooks that passed stay, though one of them may have spent the limit: each later wait ends at a limit
    // of its own, so the run still ends
    function stuckHook() {
      const reason = stuckReason;
      stuckTest = false;
      stuckReason = undefined;
      if (reason === undefined) return new Error('Hook did not finish: it waits on work that never comes');
      shared.timers.refill();
      return reason;
    }
    // the teardown that follows a suite or a test: its after hooks, then the functions its before hooks returned, each
    // the last registered first. One list, so a hook that throws ends what is left of both, as in
    // Vitest 4.1.10 (runSuite and runTest: callSuiteHook, then callCleanupHooks, in one try)
    function teardownOf(afterHooks, returned) {
      const out = [];
      for (let i = afterHooks.length - 1; i >= 0; i--) append(out, afterHooks[i]);
      for (let i = returned.length - 1; i >= 0; i--) if (typeof returned[i] === 'function') append(out, returned[i]);
      return out;
    }
    const NONE = {};
    // the reporter's console lines (GocciaTestRunner's markers), unless the run reports JSON
    // quiet: runTests({ showTestResults: false }) of the module-only API, which prints none of its report
    let quiet = false;
    function reportLine(text) {
      if (!quiet && shared && shared.deadline && shared.deadline.reporter) shared.deadline.print(text);
    }
    // a thrown value as a failure shows it (Goccia's FormatThrowValueDetail): its stack, else its message
    function throwValueDetail(v) {
      if (isObject(v) && !isAsym(v)) {
        let stack, message;
        try { stack = v.stack; message = v.message; } catch { return show(v); }
        if (typeof stack === 'string' && stack !== '') return stack;
        if (typeof message === 'string') return message;
      }
      return show(v);
    }
    // a rejection's reason (Goccia's DescribeRejectionReason): a subclass of Error that inherits Error's name is
    // named by its class, which takes the place of the "Error" its text starts with
    function describeRejection(v) {
      const text = describeThrown(v);
      if (!isObject(v) || isAsym(v)) return text;
      // (what a getter, trap or toString of the value's throws leaves the text as it is: naming a reason never
      // replaces the failure it belongs to)
      try {
        const name = v.name, message = v.message, ctor = v.constructor;
        if (typeof name !== 'string' || typeof message !== 'string' || name !== 'Error') return text;
        let owner = v;
        while (owner !== null && !ObjectPrototypeHasOwnProperty(owner, 'name')) owner = ObjectGetPrototypeOf(owner);
        if (owner !== Error.prototype || typeof ctor !== 'function') return text;
        const ctorName = ctor.name;
        if (typeof ctorName === 'string' && ctorName !== '' &&
            StringPrototypeStartsWith(FunctionPrototypeToString(ctor), 'class')) return ctorName + StringPrototypeSlice(text, 5);
      } catch {}
      return text;
    }
    // the line Vitest's reporter prints after an error whose cause is an object with a name (here an own data
    // property cause, as .resolves' failure holds the rejection's reason): the cause as a rejection is named; none for
    // any other cause, and none when asking for its name throws
    function causeLine(e) {
      const d = getOwnPropertyDescriptor(e, 'cause');
      if (d === undefined || !ObjectPrototypeHasOwnProperty(d, 'value')) return undefined;
      const cause = d.value;
      if (cause === null || typeof cause !== 'object') return undefined;
      try { if (!('name' in cause)) return undefined; } catch { return undefined; }
      return describeRejection(cause);
    }
    // --test-timeout: run() and the work it waits for under a deadline of ms (the native deadline.callWithin), done
    // called with the native's result; a promise settled once done returned. The native runs that work in an event
    // loop of its own, so it is entered as a job of the file's event loop, with no frame of this library live: one
    // live below it would leave the test and every job it waits for one nested call fewer than they have without
    // the option. The job is the native bound to its arguments, and neither a bound function nor a native takes a
    // frame. The native calls run() from one frame (start), as runSuite does without the option, so what run() does
    // before it first waits counts the same too. It calls done before it returns, because a body the deadline ended
    // leaves jobs behind and the runner has to act on the result before they run; the job's promise is resolved
    // with what done returns, so done returns nothing (a then would be looked up on an object). The captured then
    // queues the job on a fulfilled promise whose own constructor is undefined: then looks there for the species of
    // the promise it makes (ES2026 §7.3.22 SpeciesConstructor(O, defaultConstructor) step 2), so it reads nothing a
    // script made of Promise.prototype.constructor or Promise[Symbol.species]
    const fulfilled = testTimeoutMs > 0
      ? ObjectDefineProperty(PromiseResolve(), 'constructor', { __proto__: null, value: undefined }) : undefined;
    // What a test or a hook returned, waited on as await waits on it; when the event loop has nothing left to run while
    // it waits (the host's work.stalled calls stallFired), nothing can settle it, so stuckTest is set and the wait ends:
    // the test or hook fails alone and the run goes on, where Vitest's ends it at its timeout. Only a returned object is
    // waited on this way, so a synchronous test or hook costs nothing more. The current wait is waiter, which each test
    // clears as it starts, so a wait left by a test that timed out ends no later test's. The native holds stallFired
    // until it calls it, so it is armed again only after that. The value is read only by an await, which asks a native
    // promise for its constructor and nothing else; the promise returned is settled with the value in a record without a
    // prototype ({ value }; undefined when the wait ended without one), so no then is asked of the result, and has its
    // own constructor, so the caller's await reads nothing a script made of Promise.prototype.constructor. A host
    // without the native has the value alone
    const stalled = work && typeof work.stalled === 'function' ? work.stalled : undefined;
    // stuckReason: the error the host hands it when the wait spent the timer limit instead (an interval that keeps
    // the event loop busy), which the test fails with (#3694); undefined when nothing was left to run
    let stuckTest = false, waiter = null, stallArmed = false, stuckReason = undefined;
    function stallFired(reason) {
      stallArmed = false;
      const resolve = waiter;
      waiter = null;
      if (resolve !== null) { stuckTest = true; stuckReason = reason; resolve(); }
    }
    // what r came to, from what the wait untilStalled(r) gave
    function waitedValue(r, waited, v) { return waited === r ? v : isObject(v) ? v.value : undefined; }
    function untilStalled(p) {
      if (stalled === undefined || p === null || (typeof p !== 'object' && typeof p !== 'function')) return p;
      const waiting = new PromiseIntrinsic((resolve, reject) => {
        waiter = resolve;
        if (!stallArmed) { stallArmed = true; stalled(stallFired); }
        (async () => {
          let value;
          try { value = await p; } catch (e) { if (waiter === resolve) waiter = null; reject(e); return; }
          if (waiter === resolve) waiter = null;
          resolve({ __proto__: null, value });
        })();
      });
      return ObjectDefineProperty(waiting, 'constructor', { __proto__: null, value: PromiseIntrinsic });
    }
    function underDeadline(run, ms, done) {
      const start = () => run();
      const job = FunctionPrototypeBind(shared.deadline.callWithin, undefined, start, ms, done);
      return apply(promiseThen, fulfilled, [job]);
    }
    // HTML's notification about what a unit left rejected, before the runner decides (ADR 0282): while a rejection
    // waits to be notified about, only once the jobs the unit queued are drained, as a microtask checkpoint notifies
    // only when its queue is empty, so a handler they attach fires nothing; then each rejection task and the jobs it
    // queued, so a listener's exception, a rejection it makes and a handler it attaches from a job all count for the
    // unit. Called only while one waits: awaiting it otherwise would add microtask turns at every unit's end and
    // move the jobs those turns run into a unit that did not leave them, so a unit with none is decided as before
    async function notifyRejections() {
      let ran = false;
      while (ran || work.rejectionsPending()) {
        while (work.pendingJobs() > 0) await undefined;
        ran = work.notify();
      }
    }
    // a hook list: its error, else a rejection it left unhandled, else a queued job of it that threw, else a timer
    // callback of it that threw. owners: those of the hooks of the suite that ends with it, whose timers run before it
    // ends, as a test's do, for tests follow it (ADR 0353)
    async function runUnit(run, owners) {
      const mark = work ? work.mark() : 0;
      if (shared && shared.timers) shared.timers.begin();
      // skipped: a hook of a suite called the skip of a context that a test kept, which ends the hooks and fails nothing
      let error = NONE, skipped = false;
      try { await run(); } catch (e) { if (isPendingError(e)) skipped = true; else error = e; }
      const threw = shared && shared.timers ? (owners !== undefined ? await shared.timers.drainTest(owners) : shared.timers.takeError()) : null;
      const timerError = threw !== null ? threw.error : NONE;
      if (!work) return { error, skipped, rejection: NONE, jobError: NONE, timerError };
      if (work.rejectionsPending()) await notifyRejections();
      const left = work.unhandled(work.take(mark));
      const jobError = work.jobError(true);
      return { error, skipped, rejection: left[0] ? left[1] : NONE, jobError: jobError[0] ? jobError[1] : NONE, timerError };
    }
    function chainHooks(suite, kind) {
      const out = [];
      // the outermost suite's hooks first
      const chain = [];
      for (let s = suite; s; s = s.parent) append(chain, s);
      for (let c = chain.length - 1; c >= 0; c--) { const l = chain[c][kind]; for (let i = 0; i < l.length; i++) append(out, l[i]); }
      return out;
    }
    // registration opens again once a run ends: a file's own runTests() call (GocciaTestRunner calls it once more) or
    // the module-only API's, after which what is registered is collected by the next run
    // One run at a time: a run started while another goes on (a file's runTests() it does not await, then the
    // runner's) starts once that one has ended, so neither collects or runs inside the other
    let running = null;
    async function runTests() {
      while (running !== null) { try { await running; } catch { /* that run's caller is told */ } }
      const run = shared && shared.timers ? shared.timers.unowned(runOnce) : runOnce();
      running = run;
      try { return await run; } finally { if (running === run) running = null; }
    }
    async function runOnce() {
      try { return await runRegistered(); } finally { registration = 'open'; inTest = false; }
    }
    async function runRegistered() {
      const result = {
        totalTests: 0, passed: 0, failed: 0, skipped: 0, totalRunTests: 0, assertions: 0, suiteErrors: 0,
        failedTests: [],
      };
      // the result returned: a soft failure that comes later throws, as a plain matcher's assertion does
      let reported = false;
      const outsideATest = (e) => {
        result.suiteErrors++;
        append(result.failedTests, { name: 'Uncaught exception outside a test: ' + describeThrown(e), error: '' });
      };
      // a timer that threw while the file loaded is no test's
      const loading = shared && shared.timers ? shared.timers.takeError() : null;
      if (loading !== null) outsideATest(loading.error);
      // from here a queued job that throws is recorded, not the work dropped: the collection's own awaits are jobs too
      if (work) work.collected();
      // the suites' callbacks, now that the file's own code has run (collectSuites)
      registration = 'open';
      for (let first = true; first || pendingFactories > 0; first = false) {
        const called = factoriesCalled;
        const pass = collectSuites(root, 0);
        if (pass !== undefined) await pass;
        // (what is left pending is in aborted suites, which never run)
        if (!first && factoriesCalled === called) break;
        if (shared && shared.timers) {
          // the jobs the callbacks queued, then the fetch tasks and timers they started, run before the first test, as
          // what the file's own code left ran while it loaded; the intervals stay, and an exception a callback threw is
          // no test's. A suite that work registers is collected by the next pass
          // (fetch is set up when a script first reads it, so its tasks are looked up now)
          while (work && work.pendingJobs() > 0) await undefined;
          const fetchTasks = shared.fetchTasks;
          const threw = shared.timers.count() > 0 || (fetchTasks !== undefined && fetchTasks.pending())
            ? await shared.timers.drainTest() : shared.timers.takeError();
          if (threw !== null) outsideATest(threw.error);
        }
      }
      for (let i = 0; i < collectedTimerErrors.length; i++) outsideATest(collectedTimerErrors[i]);
      collectedTimerErrors.length = 0;
      // the collection's one limit ends with it (drainTest() leaves it spent): what runs next has a whole one
      if (shared && shared.timers) shared.timers.refill();
      registration = 'running';
      for (let i = 0; i < suiteErrors.length; i++) {
        result.suiteErrors++;
        append(result.failedTests, { name: suiteErrors[i], error: '' });
      }
      if (suiteErrors.length > 0) {
        // an aborted suite is no part of the run: its tests are not counted, and a .only in it decides nothing
        pruneAborted(root);
        resetModes(root);
        hasOnly = someOnly(root);
      }
      if (collectionError !== null) {
        result.suiteErrors++;
        append(result.failedTests, { name: collectionError, error: '' });
        return result;
      }
      // a failed beforeAll or afterAll is a suite error, not a failed test: it fails the file
      const hookFailure = (kind, suite, u) => {
        let message;
        if (u.error !== NONE) message = 'Callback threw an exception: ' + describeThrown(u.error);
        else if (u.rejection !== NONE) message = 'Unhandled promise rejection: ' + describeThrown(u.rejection);
        else if (u.jobError !== NONE) message = 'Callback threw an exception: ' + describeThrown(u.jobError);
        else message = 'Uncaught exception in a timer callback: ' + describeThrown(u.timerError);
        result.suiteErrors++;
        append(result.failedTests, { name: `Hook "${kind}" in suite "${fullName(suite)}" failed: ${message}`, error: '' });
      };
      const unitFailed = (u) => u.error !== NONE || u.rejection !== NONE || u.jobError !== NONE || u.timerError !== NONE;
      // what the describe bodies and the file's top level left: suite errors, and the tests still run
      if (work) {
        // what the describe bodies and the top level left rejected is notified about before any of it is decided
        if (work.rejectionsPending()) await notifyRejections();
        for (let thrown = work.jobError(false); thrown[0]; thrown = work.jobError(false)) outsideATest(thrown[1]);
        let left = [false];
        for (let i = 0; i < describeRejections.length && !left[0]; i++) left = work.unhandled(describeRejections[i]);
        if (left[0]) {
          result.suiteErrors++;
          append(result.failedTests, { name: 'Unhandled promise rejection outside a test: ' + describeThrown(left[1]),
            error: '' });
        }
      }
      async function runSuite(suite, skipped) {
        // a suite whose mode is not run (interpretModes) runs no hook and no test
        const runs = !skipped && suite.runMode === 'run';
        let skipAll = !runs;
        let runnable = false;
        const items = suite.children;
        // a failed beforeAll skips the suite's tests and its descendants, and the suite is torn down all the same; one
        // that threw ends the beforeAll hooks, and what the earlier ones returned is not called (Vitest 4.1.10 loses it
        // with the list)
        const owners = [];
        // a unit that failed by what it left behind, which may be any hook's: the timers of all its hooks, the owners
        // since from, are given up
        const giveUp = (u, from) => { if (u.error === NONE) for (let i = from; i < owners.length; i++) owners[i].failed = true; };
        let returned = [], teardown = [];
        // Vitest's arguments: a suite's hooks get what its fixtures made, none here, and the suite; a cleanup gets none
        const suiteArgs = [{}, suiteTask(suite)];
        const teardownArgs = (i) => i < suite.afterAll.length ? suiteArgs : [];
        if (runs) {
          const u = await runUnit(() => runHooks(suite.beforeAll, () => suiteArgs, returned, () => suite.afterAll.length > 0, owners));
          teardown = teardownOf(suite.afterAll, u.error === NONE && !u.skipped ? returned : []);
          if (u.skipped) skipAll = true;
          if (unitFailed(u)) {
            hookFailure('beforeAll', suite, u);
            skipAll = true;
            giveUp(u, 0);
            if (teardown.length === 0) abandonFailed(owners);
          }
        }
        for (let ii = 0; ii < items.length; ii++) {
          const item = items[ii];
          if (item.kind === 'suite') { await runSuite(item.suite, skipAll); continue; }
          result.totalTests++;
          result.totalRunTests++;
          const suiteName = fullName(suite);
          snapshotTestName = suiteName !== '' ? suiteName + ' > ' + item.name : String(item.name);
          if (skipAll || item.runMode !== 'run') {
            result.skipped++;
            // a test that does not run keeps its snapshots
            if (snapshotNatives) snapshotNatives.preserve(snapshotTestName);
            const where = suiteName !== '' ? ` in ${suiteName}` : '';
            if (item.runMode === 'todo') reportLine(`    \u{1F4DD} ${item.name}${where}: TODO`);
            else reportLine(`    \u23F8\uFE0F ${item.name}${where}: SKIPPED`);
            continue;
          }
          runnable = true;
          inTest = true;
          assertionCount = 0; expectedAssertions = null; needAssertions = false; endMessage();
          const run = { __proto__: null, finished: [], failed: [], pending: false, state: 'run', errors: undefined, takesFinished: null, takesFailed: null };
          runningTest = run;
          const context = newContext(item, run, snapshotTestName);
          // task.result shows the state and the errors; what the runner goes by is run's, which no test reaches
          const shown = context.task.result;
          const setState = (state) => { run.state = state; setMember(shown, 'state', state); };
          const hookArgs = [context];
          const testMark = work ? work.mark() : 0;
          // a test has a whole budget of virtual timers, its beforeEach hooks included (ADR 0347)
          // owner: the test's function's, under which its timers are known
          const owner = { __proto__: null, failed: false, gone: false, over: false, late: false };
          if (shared && shared.timers) { shared.timers.begin(owner); shared.timers.refill(); }
          const label = suiteName !== '' ? `Test "${item.name}" in suite "${suiteName}"` : `Test "${item.name}"`;
          // the test's failures for failedTests: each soft one, and the first other one (hard), as Vitest lists a
          // test's errors; a console line for each failure, as the old reporter prints them
          const details = [];
          let hard = false;
          // every failure adds one to the report's assertion total, as the old library's AssertionFailed counts it,
          // except an assertion's that the test or a soft matcher threw, whose expect call has counted (an assertion a
          // hook throws counts again). expect.assertions reads only the calls of expect (assertionCount), not these
          let otherFailures = 0;
          // ended: the test's result is written; passedAtEnd, skippedAtEnd: as a pass or a skip. A soft matcher's failure can still come after
          // that, from an expectation the test made (kept for afterAll or another test, or a rejection that settles
          // later): until the file's result is returned it fails the test there, as Vitest records it on the test
          let ended = false, passedAtEnd = false, skippedAtEnd = false;
          // causeText: a line of its own after the console line (causeLine)
          // errors: what failed the test, for task.result.errors (errorsOf what was thrown, undefined being a value too)
          const fail = (consoleText, detailText, counted, soft, causeText, errors = [new Error(consoleText)]) => {
            // (what a body that a deadline ended throws later is no failure of its skipped test)
            if (skippedAtEnd && !soft) return;
            const detail = detailText === undefined ? `${label}: ${consoleText}` : `${label}: ${detailText}`;
            reportLine(`    \u274C ${item.name}${suiteName !== '' ? ' in ' + suiteName : ''}: ${consoleText}`);
            if (causeText !== undefined) reportLine(`      Caused by: ${causeText}`);
            endMessage();
            if (ended) {
              if (passedAtEnd) { result.passed--; result.failed++; passedAtEnd = false; }
              else if (skippedAtEnd) { result.skipped--; result.failed++; skippedAtEnd = false; }
              append(result.failedTests, { name: detail, error: '' });
              if (!counted) result.assertions++;
              return;
            }
            if (!counted) otherFailures++;
            setState('fail');
            if (run.errors === undefined) setMember(shown, 'errors', run.errors = []);
            for (let i = 0; i < errors.length; i++) setMember(run.errors, run.errors.length, errors[i]);
            if (soft || !hard) append(details, detail);
            if (!soft) hard = true;
          };
          // context.skip's error skips the test it ends, whichever test's context threw it
          const skippedBy = (e) => {
            if (!isPendingError(e)) return false;
            run.pending = true;
            setState('skip');
            return true;
          };
          // what a test or hook threw, or a soft assertion recorded: an assertion keeps its message, anything else its
          // stack
          const thrownFailure = (e, soft) => {
            if (skippedBy(e)) return;
            const replaced = isAssertionError(e) ? assertionReads(e) : undefined;
            if (replaced !== undefined) fail(throwValueDetail(replaced.error), undefined, false, soft, undefined, errorsOf(e));
            else if (isAssertionError(e)) assertionFailure(e, soft);
            else fail(throwValueDetail(e), undefined, false, soft, undefined, errorsOf(e));
          };
          // an assertion's message, and the line naming its cause (.resolves' rejection reason, which the message cuts
          // at 40 characters)
          const assertionFailure = (e, soft) => {
            fail(e.message, undefined, true, soft, causeLine(e), errorsOf(e));
          };
          softFailure = (e) => {
            if (reported) throw e;
            thrownFailure(e, true);
          };
          // an exception or rejection that the test left. It fails the test, and the file when the test is skipped, before
          // it or after it: a skipped test has no failure to add it to
          const leftBehind = [];
          const leftFailure = (e, consoleText, detailText) => {
            append(leftBehind, e);
            if (!run.pending) fail(consoleText, detailText, false, false, undefined, errorsOf(e));
          };
          const timerFailure = (timerError) => {
            if (timerError === null) return;
            const reason = describeRejection(timerError.error);
            leftFailure(timerError.error, 'Uncaught exception in a timer callback: ' + reason,
              'uncaught exception in a timer callback: ' + reason);
          };
          const drainTimers = async (ending, body) => {
            timerFailure(shared && shared.timers ? await shared.timers.drainTest(ending, body) : null);
          };
          const afterHooks = chainHooks(suite, 'afterEach');
          // what the test's beforeEach hooks returned, once all of them passed
          let cleanups = [];
          // its function's owner and its hooks'
          const owners = [owner];
          const hookThrew = (e) => {
            if (!skippedBy(e)) fail('Callback threw an exception: ' + describeThrown(e), undefined, false, false, undefined, errorsOf(e));
          };
          const body = async () => {
            // a failed beforeEach skips the body, and what is pending waits for the test's teardown
            const given = [];
            try {
              await runHooks(chainHooks(suite, 'beforeEach'), () => hookArgs, given,
                () => afterHooks.length > 0 || run.finished.length > 0 || run.failed.length > 0, owners, () => timedOut);
            } catch (e) { hookThrew(e); return; }
            // a test whose deadline expired while it waited starts nothing more: the test that runs now owns the
            // stall wait and the timers
            if (stuckTest || timedOut) return;
            cleanups = given;
            let ret;
            // skippedOut: the test ended where it called context.skip, and has no assertions to count
            let threw = false, skippedOut = false;
            // --max-stack counts from the test function's frame, not the runner's
            const callTest = shared && shared.deadline && shared.deadline.callTest;
            const entered = shared && shared.timers ? shared.timers.enter(owner) : undefined;
            try { ret = callTest ? callTest(item.fn, context) : apply(item.fn, undefined, [context]); } catch (e) { threw = true; skippedOut = isPendingError(e); thrownFailure(e); }
            if (entered !== undefined) shared.timers.leave(entered);
            if (!threw && isPromise(ret)) {
              try { await untilStalled(ret); } catch (rejection) {
                const replaced = isAssertionError(rejection) ? assertionReads(rejection) : undefined;
                const e = replaced !== undefined ? replaced.error : rejection;
                if (isAssertionError(e)) assertionFailure(e);
                else if (skippedBy(e)) skippedOut = true;
                else {
                  const reason = describeRejection(e);
                  fail('Returned Promise rejected: ' + reason, 'Promise rejected: ' + reason, false, false, undefined, errorsOf(e));
                }
              }
              if (stuckTest || timedOut) return;
            }
            // the timeouts its function started run before it ends; one a callback threw fails it. Its intervals and its
            // hooks' timers are for its teardown, which may wait for them or clear them (ADR 0433)
            await drainTimers([owner], true);
            // (a soft failure leaves the count to be checked, as in Vitest)
            if (hard || skippedOut) return;
            if (expectedAssertions !== null && assertionCount !== expectedAssertions)
              fail(`Expected ${expectedAssertions} assertions, got ${assertionCount}`);
            if (!hard && needAssertions && assertionCount === 0) fail('Expected at least one assertion');
          };
          let timedOut = false;
          stuckTest = false;
          stuckReason = undefined;
          waiter = null;
          try {
            // --test-timeout: the body and the work it waits for run under the test's own deadline
            if (testTimeoutMs > 0) {
              let r;
              const outer = shared.timers ? shared.timers.running() : null;
              await underDeadline(body, testTimeoutMs, (result) => {
                r = result;
                // the timeout is the test's first failure: the body the deadline ended reports its own later
                if (r[0] === 'timeout') {
                  timedOut = true;
                  // a beforeEach hook that had not ended has failed
                  const last = owners[owners.length - 1];
                  if (last !== owner && !last.passed) last.failed = true;
                  // what its body still waits on is no longer this test's to fail
                  waiter = null;
                  // its timers end with it, as the drain after a body that returned leaves none. An exception one threw
                  // before the deadline is still the test's
                  const threw = shared.timers ? shared.timers.takeError() : null;
                  if (shared.timers) {
                    shared.timers.interrupted(outer);
                    shared.timers.abandonTest();
                    shared.timers.refill();
                  }
                  fail(`Test exceeded per-test timeout of ${testTimeoutMs}ms`, `TIMEOUT after ${testTimeoutMs}ms`);
                  timerFailure(threw);
                } else if (r[0] === 'threw') {
                  // an exception a timer of the test threw before its timers spent the limit comes first, as a stuck
                  // test reports it (the host kept it for that: Goccia.HostAPI TimerBudgetSpent)
                  if (shared.timers && isTimerLimit(r[1])) timerFailure(shared.timers.takeError());
                  thrownFailure(r[1]);
                }
              });
              // (the deadline's own loop ends once nothing is left, so a body still pending then waits for no time)
              if (r[0] === 'ok') await r[1];
              // the jobs it had queued ran meanwhile, and the timers they started are its own too
              else if (timedOut && shared.timers) shared.timers.abandonTest();
            } else await body();
            if (stuckTest) {
              // what its body waited on stays unsettled, and what it left waiting for a turn ends with it, as after a
              // timeout; its afterEach hooks and onTestFinished callbacks run, and the next test
              // (an exception a timer of its threw first, as the drain it did not reach reports one). A wait whose
              // timers spent the limit fails with the limit's error, and only the timers the test's function started go
              // (#3694): its hooks', one that waited so included, stay for its teardown (ADR 0418)
              const reason = stuckReason;
              stuckTest = false;
              stuckReason = undefined;
              if (shared.timers) {
                timerFailure(shared.timers.takeError());
                shared.timers.abandonTest();
                shared.timers.refill();
              }
              if (reason !== undefined) thrownFailure(reason);
              else fail('Test did not finish: it waits on work that never comes');
            }
          } catch (e) { thrownFailure(e); }
          if (run.state === 'run') setState('pass');
          const teardown = teardownOf(afterHooks, cleanups);
          try {
            await runHooks(teardown, (i) => i < afterHooks.length ? hookArgs : [], [],
              () => run.finished.length > 0 || run.failed.length > 0, owners);
          } catch (e) { hookThrew(e); }
          // the test's own callbacks of a kind, the last registered first, as the afterEach hooks (teardownOf), and each
          // runs whatever another threw. The context takes no other meanwhile, as in Vitest 4.1.10 (callTestHooks)
          const runTestHooks = async (kind, followed) => {
            const list = ArrayPrototypeReverse(run[kind]);
            run[kind] = null;
            if (list.length === 0) return false;
            setMember(context, 'onTestFailed', refuseTestHook('onTestFailed'));
            setMember(context, 'onTestFinished', refuseTestHook('onTestFinished'));
            for (let i = 0; i < list.length; i++) {
              try {
                await runHooks([list[i]], () => [context], [], () => i < list.length - 1 || followed(), owners);
              } catch (e) { hookThrew(e); }
            }
            setMember(context, 'onTestFailed', run.takesFailed);
            setMember(context, 'onTestFinished', run.takesFinished);
            return true;
          };
          let ran = await runTestHooks('finished', () => run.failed.length > 0);
          if (run.state === 'fail') ran = await runTestHooks('failed', () => false) || ran;
          // the timers its hooks scheduled are the test's too, and none of the test's stays
          if (owners.length > 1 || shared && shared.timers && shared.timers.count() > 0) await drainTimers(owners);
          // what the test left: a rejection with no handler, or a queued job that threw, fails it
          const takeLeft = async () => {
            if (!work) return;
            if (work.rejectionsPending()) await notifyRejections();
            const rejected = work.take(testMark);
            let left = work.unhandled(rejected);
            // the error a deadline ended an async function with is the timeout again: the next one is asked for
            while (timedOut && left[0] && isHostLimit(left[1], 'Execution timed out after ')) left = work.unhandled(rejected);
            const jobError = work.jobError(true);
            if (left[0]) {
              const reason = describeRejection(left[1]);
              leftFailure(left[1], 'Unhandled promise rejection: ' + reason, 'unhandled promise rejection: ' + reason);
            } else if (jobError[0])
              leftFailure(jobError[1], 'Uncaught exception in a queued job: ' + describeThrown(jobError[1]));
          };
          await takeLeft();
          // a test that only what it left failed has its onTestFailed callbacks called then, and what they leave is its too
          if (run.state === 'fail' && run.failed !== null && await runTestHooks('failed', () => false)) {
            await drainTimers(owners);
            await takeLeft();
          }
          // what a hook of it that failed left behind starts no timer in a later test
          abandonFailed(owners);
          softFailure = null;
          inTest = false;
          runningTest = null;
          ended = true;
          result.assertions += assertionCount + otherFailures;
          if (run.pending) {
            // the test's context skipped it: whatever it threw or asserted, before or after that, is no failure, as in
            // Vitest 4.1.10, which reports what a test left behind for the whole run
            skippedAtEnd = true;
            setState('skip');
            result.skipped++;
            for (let i = 0; i < leftBehind.length; i++) outsideATest(leftBehind[i]);
            if (snapshotNatives) snapshotNatives.preserve(snapshotTestName);
            reportLine(`    \u23F8\uFE0F ${item.name}${suiteName !== '' ? ' in ' + suiteName : ''}: SKIPPED`);
          } else if (details.length > 0) {
            result.failed++;
            for (let di = 0; di < details.length; di++) append(result.failedTests, { name: details[di], error: '' });
          } else {
            result.passed++;
            passedAtEnd = true;
          }
        }
        if (runs) {
          const passed = [], from = owners.length;
          // the timers its hooks left run before the next suite, and go. What the file's own hooks leave runs once the
          // report is done
          const u = await runUnit(() => runHooks(teardown, teardownArgs, passed, () => false, owners),
            suite !== root && owners.length + teardown.length > 0 ? owners : undefined);
          if (unitFailed(u)) {
            // the hook or cleanup that threw is named; what the teardown left behind is any's of it
            const afterAlls = suite.afterAll.length, both = afterAlls > 0 && teardown.length > afterAlls;
            hookFailure(u.error !== NONE ? (passed.length < afterAlls ? 'afterAll' : 'beforeAll cleanup')
              : both ? 'afterAll or beforeAll cleanup' : teardown.length > afterAlls ? 'beforeAll cleanup' : 'afterAll', suite, u);
            giveUp(u, from);
            // (a hook's error is the suite's; an exception a timer of its hooks threw as well is told apart)
            if (suite !== root && u.error !== NONE && u.timerError !== NONE) outsideATest(u.timerError);
          }
          abandonFailed(owners);
        }
        return runnable;
      }
      resetModes(root);
      interpretModes(root, false);
      await runSuite(root, false);
      // what a timer that beforeAll or the file's own code left threw later is no test's either
      const strays = shared && shared.timers ? shared.timers.strays : [];
      for (let i = 0; i < strays.length; i++) outsideATest(strays[i].error);
      strays.length = 0;
      // the file's snapshots written, the obsolete ones pruned or reported: each problem fails the file
      if (snapshotNatives && snapshotNatives.available()) {
        const errors = snapshotNatives.finish(true);
        if (errors.length > 0) {
          result.totalTests++;
          result.failed++;
          for (let ei = 0; ei < errors.length; ei++) append(result.failedTests, { name: errors[ei], error: '' });
        }
      }
      reported = true;
      return result;
    }

    const api = {
      describe, test, it: test, expect, beforeAll, afterAll, beforeEach, afterEach, onTestFinished, onTestFailed, mock, spyOn, runTests,
    };
    // goccia:test outside the test runner (GocciaRunner imports it): no globals, and nothing runs what describe and
    // test register but runTests, which runs it all before it returns (docs/testing-api.md, "Running an imported
    // suite outside the runner")
    const moduleOnly = !!(shared && shared.moduleOnly);
    if (!moduleOnly) {
      const names = keysOf(api);
      for (let i = 0; i < names.length; i++) ObjectDefineProperty(global, names[i], { __proto__: null, value: api[names[i]], writable: true, configurable: true });
      // the generated test262 wrappers' private aliases: a conformance test may declare its own describe or test
      ObjectDefineProperty(global, '__gocciaTest262Describe', { __proto__: null, value: describe, writable: false, configurable: false });
      ObjectDefineProperty(global, '__gocciaTest262Test', { __proto__: null, value: test, writable: false, configurable: false });
    }
    // runTests({ exitOnFirstFailure, showTestResults }) of the module-only API: the whole registry run again (the
    // counts start over), its result returned, and the results block printed unless showTestResults is false or the
    // host mutes the reporter (--silent, JSON output). The result reports; the script decides what a failure means.
    function runTestsNow(options) {
      const show = !(options && options.showTestResults === false);
      const started = shared.deadline.clock();
      let r;
      quiet = !show;
      try { r = shared.deadline.settle(runTests()); } finally { quiet = false; }
      const failedTests = mapList(r.failedTests, f => (f.error ? f.name + ': ' + f.error : f.name));
      const suites = mapList(filterList(root.children, c => c.kind === 'suite'), c => c.suite.name);
      let summary = `Tests: ${r.totalRunTests} total, ${r.passed} passed, ${r.failed} failed, ${r.skipped} skipped`;
      if (suites.length > 0) summary += ' (Suites: ' + ArrayPrototypeJoin(suites, ', ') + ')';
      const result = {
        passed: r.passed, failed: r.failed, skipped: r.skipped, totalTests: r.totalTests, totalRunTests: r.totalRunTests,
        assertions: r.assertions, duration: shared.deadline.clock() - started, suiteErrors: r.suiteErrors, failedTests,
        summary,
      };
      if (show && shared.deadline.reporter) {
        const out = ['', '=== Test Results ===', summary, 'Total Assertions: ' + r.assertions];
        if (failedTests.length > 0) {
          append(out, '');
          append(out, 'Failed Tests:');
          for (let i = 0; i < failedTests.length; i++) append(out, '  \u2022 ' + failedTests[i]);
        }
        if (r.failed === 0 && r.suiteErrors === 0)
          append(out, r.skipped > 0 ? `\u2705 All tests passed! (${r.skipped} skipped)` : '\u2705 All tests passed!');
        else append(out, '\u274c Some tests failed!');
        append(out, '==================');
        for (let i = 0; i < out.length; i++) shared.deadline.print(out[i]);
      }
      return result;
    }
    const exported = moduleOnly ? { ...api, runTests: runTestsNow } : api;
    if (shared && shared.hostModules) shared.hostModules['goccia:test'] = () => exported;
    // the vitest shim's: vi.isMockFunction, a mock or spy this library made, and what its vi.spyOn is made of
    if (shared) { put(shared, 'isMockFunction', isMock); put(shared, 'spyUnless', spyUnless); }
    return {
      api: exported,
      report(done) {
        const running = runTests();
        return (async () => {
          let r;
          try { r = await running; } catch (e) { return done(undefined, String(e)); }
          // the report as JSON, every object in it without a prototype: JSON.stringify reads each one's toJSON, which a
          // script may have put on Object.prototype or Array.prototype. Each text is well-formed before it is
          // serialized: JSON.stringify escapes an unpaired surrogate as \uXXXX, which a reader decodes back to the lone
          // surrogate; the report carries U+FFFD instead
          const wellFormed = (v) => typeof v === 'string' ? StringPrototypeToWellFormed(v) : v;
          const failedTests = ObjectSetPrototypeOf([], null);
          for (let i = 0; i < r.failedTests.length; i++) {
            const f = r.failedTests[i];
            append(failedTests, { __proto__: null, name: wellFormed(f.name), error: wellFormed(f.error) });
          }
          return done(JSON.stringify({ __proto__: null, totalTests: r.totalTests, passed: r.passed, failed: r.failed,
            skipped: r.skipped, totalRunTests: r.totalRunTests, assertions: r.assertions, suiteErrors: r.suiteErrors,
            failedTests }));
        })();
      }
    };
  };
})
