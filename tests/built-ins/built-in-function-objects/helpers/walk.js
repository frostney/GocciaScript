// The built-in functions a script can reach, for the test that only the standards' constructors construct.
//
// reachableFunctions() follows every own property of every object it reaches (string- and symbol-keyed; values,
// getters and setters) and every [[Prototype]], with a seen-set and no depth limit, from the global object and from
// the hidden roots below: the intrinsics a script reaches only through a value (the iterator prototypes, the
// generator and async function constructors, %TypedArray%) and the functions a built-in hands to a script or returns
// (a Promise executor, the functions a Promise combinator passes to an element's then, the functions
// Proxy.revocable and Promise.withResolvers return, the bound functions of the Intl getters). A function that
// reaches a script only that way is checked only once it is a hidden root: one that property and prototype
// traversal cannot find, and no root captures, is not covered. Each function comes with the first path that reached
// it, named as a script would write it ("RegExp.prototype.compile", "get Temporal.PlainDate.prototype.year"). The
// test framework's globals are left out: no standard describes them.

const isObjectLike = (v) => v !== null && (typeof v === "object" || typeof v === "function");

export const isConstructor = (f) => {
  try {
    Reflect.construct(Object, [], f);
    return true;
  } catch {
    return false;
  }
};

// the realm's globals that are not built-ins: the test framework's
const FRAMEWORK = [
  "describe", "test", "it", "expect", "beforeEach", "afterEach", "beforeAll", "afterAll", "vi", "jest", "mock",
  "fn", "spyOn", "onTestFinished", "onTestFailed", "bench", "suite",
];

// the executors a Promise subclass's constructor receives from each combinator that makes a promise capability
const executorsOf = (combinator, argument) => {
  const executors = [];
  class Capture extends Promise {
    constructor(executor) {
      executors.push(executor);
      super(executor);
    }
  }
  Promise.prototype.then.call(Promise[combinator].call(Capture, argument), undefined, () => {});
  return executors;
};

// the built-in functions a combinator passes to the then of an element, which the constructor's resolve returned
// as it was given; the capability's own resolve and reject, made here, are left out
const elementFunctionsOf = (combinator, argumentOf) => {
  const functions = [];
  const resolve = () => {}, reject = () => {};
  class Constructor {
    constructor(executor) {
      executor(resolve, reject);
    }
    static resolve(value) {
      return value;
    }
  }
  const element = {
    then(onFulfilled, onRejected) {
      for (const f of [onFulfilled, onRejected]) if (f !== resolve && f !== reject) functions.push(f);
    },
  };
  Promise[combinator].call(Constructor, argumentOf(element));
  return functions;
};

// { roots: [name, object] for each hidden root this realm has, missing: the names of the others }
const hiddenRoots = () => {
  const roots = [], missing = [];
  const add = (name, get) => {
    let v;
    try {
      v = get();
    } catch {
      // the realm does not have it (a ShadowRealm has none of the host's web globals)
    }
    // a capture is an array of functions: one that caught nothing, or something that is no function, covers
    // nothing, so it counts as missing too
    const present = Array.isArray(v) ? v.length > 0 && v.every((f) => typeof f === "function") : isObjectLike(v);
    if (present) roots.push([name, v]);
    else missing.push(name);
  };
  const proto = Object.getPrototypeOf;
  add("%ArrayIteratorPrototype%", () => proto([][Symbol.iterator]()));
  add("%MapIteratorPrototype%", () => proto(new Map()[Symbol.iterator]()));
  add("%SetIteratorPrototype%", () => proto(new Set()[Symbol.iterator]()));
  add("%StringIteratorPrototype%", () => proto(""[Symbol.iterator]()));
  add("%RegExpStringIteratorPrototype%", () => proto("a".matchAll(/a/g)));
  add("%IteratorHelperPrototype%", () => proto([].values().map((x) => x)));
  add("%WrapForValidIteratorPrototype%", () => proto(Iterator.from({ next: () => ({ done: true }) })));
  add("%IteratorZipPrototype%", () => proto(Iterator.zip([])));
  add("%SegmentsPrototype%", () => proto(new Intl.Segmenter().segment("a")));
  add("%SegmentIteratorPrototype%", () => proto(new Intl.Segmenter().segment("a")[Symbol.iterator]()));
  add("%GeneratorFunction%", () => proto({ *g() {} }.g).constructor);
  add("%AsyncGeneratorFunction%", () => proto({ async *g() {} }.g).constructor);
  add("%AsyncFunction%", () => proto(async () => {}).constructor);
  add("%TypedArray%", () => proto(Int8Array));
  add("%URLSearchParamsIteratorPrototype%", () => proto(new URLSearchParams("a=1").entries()));
  add("%HeadersIteratorPrototype%", () => proto(new Headers().entries()));
  add("the Promise executor's resolving functions", () => {
    let functions;
    new Promise((resolve, reject) => { functions = [resolve, reject]; });
    return functions;
  });
  add("Promise.withResolvers()", () => Promise.withResolvers());
  add("Proxy.revocable()", () => Proxy.revocable({}, {}));
  add("Promise.all's executor", () => executorsOf("all", []));
  add("Promise.allKeyed's executor", () => executorsOf("allKeyed", {}));
  add("Promise.allSettledKeyed's executor", () => executorsOf("allSettledKeyed", {}));
  add("Promise.all's element functions", () => elementFunctionsOf("all", (element) => [element]));
  add("Promise.allSettled's element functions", () => elementFunctionsOf("allSettled", (element) => [element]));
  add("Promise.any's element functions", () => elementFunctionsOf("any", (element) => [element]));
  add("Promise.allKeyed's element functions", () => elementFunctionsOf("allKeyed", (element) => ({ a: element })));
  add("Promise.allSettledKeyed's element functions", () =>
    elementFunctionsOf("allSettledKeyed", (element) => ({ a: element })));
  add("new Intl.Collator().compare", () => new Intl.Collator().compare);
  add("new Intl.DateTimeFormat().format", () => new Intl.DateTimeFormat().format);
  add("new Intl.NumberFormat().format", () => new Intl.NumberFormat().format);
  add("new AbortController().signal", () => new AbortController().signal);
  return { roots, missing };
};

// the names of the hidden roots this realm lacks: none in the main realm
export const missingHiddenRoots = () => hiddenRoots().missing;

const keyPath = (path, k) => {
  if (typeof k === "symbol") return `${path}[${k.description}]`;
  return /^[A-Za-z_$][\w$]*$/.test(k) ? `${path}.${k}` : `${path}[${JSON.stringify(k)}]`;
};

// [path, function] for every function reached
export const reachableFunctions = () => {
  const roots = [];
  for (const k of Reflect.ownKeys(globalThis)) {
    if (typeof k !== "string" || k === "globalThis" || FRAMEWORK.includes(k)) continue;
    const d = Reflect.getOwnPropertyDescriptor(globalThis, k);
    if ("value" in d) roots.push([k, d.value]);
    if (d.get !== undefined) roots.push([`get ${k}`, d.get]);
    if (d.set !== undefined) roots.push([`set ${k}`, d.set]);
  }
  for (const root of hiddenRoots().roots) roots.push(root);
  const seen = new Set([globalThis]);
  for (const k of FRAMEWORK) if (isObjectLike(globalThis[k])) seen.add(globalThis[k]);
  const queue = [];
  const visit = (path, v) => {
    if (!isObjectLike(v) || seen.has(v)) return;
    seen.add(v);
    queue.push([path, v]);
  };
  for (const [path, v] of roots) visit(path, v);
  const found = [];
  // the queue grows while it is walked: for...of reads its length at each step
  for (const [path, v] of queue) {
    if (typeof v === "function") found.push([path, v]);
    for (const k of Reflect.ownKeys(v)) {
      const d = Reflect.getOwnPropertyDescriptor(v, k);
      const p = keyPath(path, k);
      if ("value" in d) visit(p, d.value);
      if (d.get !== undefined) visit(`get ${p}`, d.get);
      if (d.set !== undefined) visit(`set ${p}`, d.set);
    }
    visit(`${path}.[[Prototype]]`, Object.getPrototypeOf(v));
  }
  return found;
};

// The functions the standards identify as constructors, by the path reachableFunctions() names them with. ECMA-262's
// constructors include Symbol and BigInt, which throw when constructed, and the abstract %TypedArray% and Iterator;
// the web platform's are its interface objects, which Web IDL 3.7.1 makes constructors whether or not the interface
// has a constructor operation: one without it, such as AbortSignal, throws when it is constructed. PermissionDenied
// is GocciaScript's own Error subclass. A new constructor goes here; any other built-in function is written so that
// it is not a constructor (docs/adding-built-in-types.md).
export const CONSTRUCTORS = [
  "AbortController", "AbortSignal", "AggregateError", "Array", "ArrayBuffer", "AsyncDisposableStack", "BigInt",
  "BigInt64Array", "BigUint64Array", "Blob", "Boolean", "CustomEvent", "DOMException", "DataView", "Date",
  "DisposableStack", "Error", "ErrorEvent", "EvalError", "Event", "EventTarget", "File", "FinalizationRegistry",
  "Float16Array", "Float32Array", "Float64Array", "Function", "Headers", "Int16Array", "Int32Array", "Int8Array",
  "Intl.Collator", "Intl.DateTimeFormat", "Intl.DisplayNames", "Intl.DurationFormat", "Intl.ListFormat",
  "Intl.Locale", "Intl.NumberFormat", "Intl.PluralRules", "Intl.RelativeTimeFormat", "Intl.Segmenter", "Iterator",
  "Map", "Number", "Object", "PermissionDenied", "Promise", "PromiseRejectionEvent", "Proxy", "RangeError",
  "ReferenceError", "RegExp", "Response", "Set", "ShadowRealm", "SharedArrayBuffer", "String", "SuppressedError",
  "Symbol", "SyntaxError",
  "Temporal.Duration", "Temporal.Instant", "Temporal.PlainDate", "Temporal.PlainDateTime", "Temporal.PlainMonthDay",
  "Temporal.PlainTime", "Temporal.PlainYearMonth", "Temporal.ZonedDateTime", "TextDecoder", "TextEncoder",
  "TypeError", "URIError", "URL", "URLSearchParams", "Uint16Array", "Uint32Array", "Uint8Array",
  "Uint8ClampedArray", "WeakMap", "WeakRef", "WeakSet", "%AsyncFunction%", "%AsyncGeneratorFunction%",
  "%GeneratorFunction%", "%TypedArray%",
];

// ECMA-262 28.2.2: the Proxy constructor "does not have a "prototype" property"
export const CONSTRUCTORS_WITHOUT_PROTOTYPE = ["Proxy"];

// interface objects of the web platform that GocciaScript does not make constructors yet. Performance has no
// constructor operation, so Web IDL 3.7.1 has it throw "both as a function and as a constructor", but it is a
// constructor with a "prototype" there all the same; GocciaScript's has the "prototype" and is not a constructor
// yet, so neither the lists above nor the walk's findings cover it.
export const INTERFACE_OBJECTS_WITHOUT_CONSTRUCTOR = ["Performance"];

// what the walk found, as JSON text (a ShadowRealm hands back only primitives and callables): the paths of the
// functions outside the lists above that are constructors or have an own "prototype"
export const findingsText = () => {
  const constructors = [], prototypes = [];
  for (const [path, f] of reachableFunctions()) {
    if (CONSTRUCTORS.includes(path) || INTERFACE_OBJECTS_WITHOUT_CONSTRUCTOR.includes(path)) continue;
    if (isConstructor(f)) constructors.push(path);
    if (Object.hasOwn(f, "prototype")) prototypes.push(path);
  }
  return JSON.stringify({ constructors, prototypes });
};
