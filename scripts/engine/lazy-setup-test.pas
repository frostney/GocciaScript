program LazySetupTest;

{ Deferred set-up (Goccia.LazySetup, ADR 0266) is not observable. Each probe makes its first use of the built-ins that
  are set up on first use (Temporal, Intl and the locale methods Intl defines on Number, BigInt, Date and String) in a
  different way: listing keys, testing attributes, reading a descriptor, deleting, defining, assigning, freezing,
  declaring a global over one, a first use that throws, at a script's deepest call by frames and by registers. Each
  runs in a fresh engine with deferred set-up and in one without it (SetLazySetup(False): each build at the end of its
  install, as the engine set them up before), in the recommended profile, with every compatibility flag, in the zero
  profile and in bare mode (a probe that needs every compatibility flag only there), under a deadline and with its
  instructions counted: what it prints, the outcome and the instruction count must be the same. A second pass gives
  each probe exactly the instructions the engine without deferred set-up counted: a first use charged for its set-up
  would run out. A third runs each with no limit, where compiled code may run: the output and the outcome must be the
  same.

  Then the limits around a build, which a script cannot reach: a build slowed past the run's deadline (the deadline
  waits for it), a host's abort requested inside a build, and inside a build another build runs (Intl's, in the one
  that defines toLocaleString on Temporal's prototypes): the request is held until the outer build ends, then ends the
  run, a run the host ended before its first use (it ends there, as
  the engine without deferred set-up ends it at its next call), and a memory refusal waiting for the next call when
  the first use comes (thrown at that call, not at the read). Prints "Lazy set-up: passed". With the argument
  --first-uses it stops before the limits.

  Each engine is made afresh, so what the test costs is what making one costs. Linked against the runner's units it
  reads the host's preludes from their snapshot (Goccia.Snapshot), as the shipped programs do. The engine target's
  units have no snapshot of them: every engine then parses and compiles them, and a build at a first use of one parses
  its functions from source. Temporal and Intl, the builds the limits are checked around, are in both snapshots. CI runs
  the whole test with the runner's units and --first-uses with the engine target's.

  Four probes do the same for the host modules set up on their first import (ADR 0267: goccia:json5, jsonl, csv, tsv,
  yaml, toml, semver and node:async_hooks): their first imports with the global listing before and after, first uses
  that throw, first imports after a script changed the intrinsics, and first imports with Object.prototype answering
  every name the preludes their builds run spell.

  Five more do the same for the web platform set up on first use (ADR 0269: URL and URLSearchParams, TextEncoder and
  TextDecoder, DOMException, the events, Blob and File, Headers, Response and fetch): listings and attributes before
  each first use, the globals deleted, defined or assigned first, first uses that throw, errors reported first, and
  first uses with Object.prototype answering every name the web preludes spell. One more holds RegExp's legacy statics
  (RegExp.$1, input, lastMatch and the others) at a script's start and around first uses to the eager engine's: a
  build's own matches are not the script's. }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils,
  Goccia.Core,
  Goccia.Instructions,
  Goccia.VM,
  Goccia.Embed,
  Goccia.LazySetup;

type
  TProbe = record
    Name: UnicodeString;
    Source: UnicodeString;
    { needs every compatibility flag (function and var declarations, Annex B): run only with them }
    CompatOnly: Boolean;
  end;

  TOutcome = record
    Output: UnicodeString;
    Ok: Boolean;
    Aborted: TGocciaAbort;
    Error: UnicodeString;
    Instructions: QWord;
  end;

  { the recommended profile; with every compatibility flag (compat-all); the zero profile (the conformance host's);
    bare mode }
  TMode = (mRecommended, mCompat, mUnrestricted, mBare);

  TSink = class
    Lines: TStringList;
    constructor Create;
    destructor Destroy; override;
    procedure Line(const Method, Text: UnicodeString);
  end;

const
  { what each probe shares: a property's descriptor as text, and an object's own keys }
  HELPERS =
    { what a probe prints, returned as the run's completion value (bare mode has no console) }
    'const out = []; const log = (...a) => { out.push(a.map(String).join(" ")); };' + LineEnding +
    'const show = (o, k) => { const d = Object.getOwnPropertyDescriptor(o, k); if (d === undefined) return `${String(k)}: absent`; ' +
    'const v = "value" in d ? (typeof d.value === "function" ? `function ${d.value.name}/${d.value.length}` : typeof d.value) : `get ${typeof d.get} set ${typeof d.set}`; ' +
    'return `${String(k)}: ${v} ${d.writable} ${d.enumerable} ${d.configurable}`; };' + LineEnding +
    'const keys = (o) => Reflect.ownKeys(o).map(String).join(",");' + LineEnding +
    'const LOCALE = [[Number.prototype, "toLocaleString"], [BigInt.prototype, "toLocaleString"], [Date.prototype, "toLocaleString"], ' +
    '[Date.prototype, "toLocaleDateString"], [Date.prototype, "toLocaleTimeString"], [String.prototype, "localeCompare"], ' +
    '[String.prototype, "toLocaleLowerCase"], [String.prototype, "toLocaleUpperCase"]];' + LineEnding +
    'const listing = () => [keys(globalThis), Object.getOwnPropertyNames(globalThis).join(), Object.keys(globalThis).join(), ' +
    'keys(Number.prototype), keys(BigInt.prototype), keys(Date.prototype), keys(String.prototype)].join("\n");' + LineEnding +
    'const tests = () => ["Temporal" in globalThis, "Intl" in globalThis, Object.hasOwn(globalThis, "Temporal"), ' +
    'globalThis.propertyIsEnumerable("Intl"), Reflect.has(Number.prototype, "toLocaleString"), ' +
    'Number.prototype.propertyIsEnumerable("toLocaleString"), Object.isFrozen(Number.prototype), Object.isSealed(Date.prototype), ' +
    'Object.isExtensible(globalThis)].join();' + LineEnding;

  PROBES: array[0..49] of TProbe = (
    (Name: 'keys and attribute tests, then the first use';
     Source: 'const before = listing(), testsBefore = tests();' + LineEnding +
       'log(before); log(testsBefore);' + LineEnding +
       'log(typeof Temporal, typeof Intl, (1).toLocaleString("en"));' + LineEnding +
       'log(listing() === before, tests() === testsBefore);'; CompatOnly: False),
    (Name: 'descriptors first';
     Source: 'log(show(globalThis, "Temporal"), show(globalThis, "Intl"));' + LineEnding +
       'for (const [o, k] of LOCALE) log(show(o, k));' + LineEnding +
       { the attributes ECMA-262 and ECMA-402 give them, which both modes take from the same declarations }
       'const expect = "Temporal: object true false true,Intl: object true false true,toLocaleString: function toLocaleString/0 true false true,' +
       'toLocaleString: function toLocaleString/0 true false true,toLocaleString: function toLocaleString/0 true false true,' +
       'toLocaleDateString: function toLocaleDateString/0 true false true,toLocaleTimeString: function toLocaleTimeString/0 true false true,' +
       'localeCompare: function localeCompare/1 true false true,toLocaleLowerCase: function toLocaleLowerCase/0 true false true,' +
       'toLocaleUpperCase: function toLocaleUpperCase/0 true false true";' + LineEnding +
       'const got = [show(globalThis, "Temporal"), show(globalThis, "Intl"), ...LOCALE.map(([o, k]) => show(o, k))].join();' + LineEnding +
       'if (got !== expect) throw new Error(`declared attributes: ${got}`);'; CompatOnly: False),
    (Name: 'all descriptors of the global object and the prototypes first';
     Source: 'for (const o of [globalThis, Number.prototype, BigInt.prototype, Date.prototype, String.prototype]) {' + LineEnding +
       '  const ds = Object.getOwnPropertyDescriptors(o);' + LineEnding +
       '  log(Reflect.ownKeys(ds).map((k) => show(o, k)).join("; "));' + LineEnding +
       '}'; CompatOnly: False),
    (Name: 'typeof first';
     Source: 'log(typeof Temporal, typeof Intl, typeof Temporal.Now, Temporal[Symbol.toStringTag], Intl[Symbol.toStringTag]);' + LineEnding +
       'log(keys(Temporal)); log(keys(Intl)); log(keys(Temporal.PlainDate.prototype));'; CompatOnly: False),
    (Name: 'delete Temporal first';
     Source: 'log(delete globalThis.Temporal, typeof globalThis.Temporal, "Temporal" in globalThis, keys(globalThis).includes("Temporal"));' + LineEnding +
       'log(typeof Intl, new Intl.DateTimeFormat("en", { timeZone: "UTC" }).format(0), listing());'; CompatOnly: False),
    (Name: 'delete Intl first, then the locale methods';
     Source: 'log(delete globalThis.Intl, (1234.5).toLocaleString("de"), new Date(0).toLocaleDateString("en", { timeZone: "UTC" }));' + LineEnding +
       'log("a".localeCompare("b"), "I".toLocaleLowerCase("tr"), typeof Intl, typeof Temporal, listing());'; CompatOnly: False),
    (Name: 'delete a locale method first';
     Source: 'log(delete Number.prototype.toLocaleString, (1).toLocaleString === Object.prototype.toLocaleString);' + LineEnding +
       'log(typeof Intl, keys(Number.prototype), (1).toLocaleString());' + LineEnding +
       'log(delete Date.prototype.toLocaleString, keys(Date.prototype), new Date(0).toLocaleTimeString("en", { timeZone: "UTC" }));'; CompatOnly: False),
    (Name: 'defineProperty first';
     Source: 'Object.defineProperty(globalThis, "Temporal", { value: 1 });' + LineEnding +
       'log(show(globalThis, "Temporal"), typeof Intl, typeof Intl.DateTimeFormat.prototype.formatRange, listing());' + LineEnding +
       'Object.defineProperty(String.prototype, "localeCompare", { enumerable: true });' + LineEnding +
       'log(show(String.prototype, "localeCompare"), "a".localeCompare("b"));'; CompatOnly: False),
    (Name: 'assignment first';
     Source: 'globalThis.Temporal = 5; Intl = 6;' + LineEnding +
       'log(Temporal, Intl, show(globalThis, "Temporal"), show(globalThis, "Intl"), (1).toLocaleString("en"));' + LineEnding +
       'Number.prototype.toLocaleString = 7; log(show(Number.prototype, "toLocaleString"), listing());'; CompatOnly: False),
    (Name: 'Reflect.set and Reflect.defineProperty first';
     Source: 'const r = {}; log(Reflect.set(globalThis, "Temporal", 1, r), show(r, "Temporal"), show(globalThis, "Temporal"));' + LineEnding +
       'log(Reflect.defineProperty(globalThis, "Intl", { get() { return 2; } }), show(globalThis, "Intl"), Intl, listing());'; CompatOnly: False),
    (Name: 'a refused set through an inheriting receiver first';
     Source: 'const g = Object.preventExtensions(Object.create(globalThis));' + LineEnding +
       'try { g.Temporal = 1; log("set"); } catch (e) { log(e.name, e.message); }' + LineEnding +
       'try { (1).toLocaleString = 2; log("set"); } catch (e) { log(e.name, e.message); }' + LineEnding +
       'log(show(globalThis, "Temporal"), show(Number.prototype, "toLocaleString"), Object.hasOwn(g, "Temporal"));'; CompatOnly: False),
    (Name: 'a refused set on a primitive and a frozen receiver first';
     Source: 'try { "a".localeCompare = 1; log("set"); } catch (e) { log(e.name, e.message); }' + LineEnding +
       'const f = Object.freeze(Object.create(globalThis));' + LineEnding +
       'try { f.Temporal = 2; log("set"); } catch (e) { log(e.name, e.message); }' + LineEnding +
       'log(show(String.prototype, "localeCompare"), Object.hasOwn(f, "Temporal"));'; CompatOnly: False),
    (Name: 'Reflect.set refused first';
     Source: 'log(Reflect.set(globalThis, "Temporal", 1, Object.freeze({})), Reflect.set(Date.prototype, "toLocaleString", 2, 3));' + LineEnding +
       'log(show(globalThis, "Temporal"), show(Date.prototype, "toLocaleString"));'; CompatOnly: False),
    (Name: 'a refused set in sloppy code first';
     Source: '(1).toLocaleString = 2;' + LineEnding +
       'Object.preventExtensions(Object.create(globalThis)).Intl = 3;' + LineEnding +
       'var g = Object.freeze(Object.create(globalThis)); g.Temporal = 4;' + LineEnding +
       'log(typeof (1).toLocaleString, Object.hasOwn(g, "Temporal"), show(globalThis, "Temporal"));'; CompatOnly: True),
    (Name: 'freeze and seal first';
     Source: 'Object.freeze(Number.prototype);' + LineEnding +
       'log(Object.isFrozen(Number.prototype), show(Number.prototype, "toLocaleString"), (1).toLocaleString("en"));' + LineEnding +
       'Object.seal(globalThis); log(Object.isSealed(globalThis), show(globalThis, "Temporal"), show(globalThis, "Intl"), tests());'; CompatOnly: False),
    (Name: 'preventExtensions first';
     Source: 'Object.preventExtensions(globalThis); Object.preventExtensions(Date.prototype);' + LineEnding +
       'log(tests(), Object.isFrozen(Date.prototype), typeof Temporal, typeof Date.prototype.toTemporalInstant, listing());'; CompatOnly: False),
    (Name: 'a lexical global over one first';
     Source: 'let Temporal = 1; const Intl = 2;' + LineEnding +
       'log(Temporal, Intl, typeof globalThis.Temporal, typeof globalThis.Intl, show(globalThis, "Temporal"));'; CompatOnly: False),
    (Name: 'global function and var declarations over one first';
     Source: 'function Temporal() { return 1; }' + LineEnding +
       'var Intl;' + LineEnding +
       'log(typeof Temporal, typeof Intl, show(globalThis, "Temporal"), show(globalThis, "Intl"), listing());'; CompatOnly: True),
    (Name: 'a var declaration with an initializer over one first';
     Source: 'var Intl = 5;' + LineEnding +
       'log(Intl, show(globalThis, "Intl"), (1234.5).toLocaleString("en"), listing());'; CompatOnly: True),
    (Name: 'Temporal''s namespace changed between its first use and Intl''s';
     Source: 'log(typeof Temporal.Now);' + LineEnding +
       'Temporal.PlainDate = { prototype: {} }; delete Temporal.Instant; Temporal.Duration = class {};' + LineEnding +
       'Object.defineProperty(Temporal, "ZonedDateTime", { get() { log("a getter ran"); return 1; }, configurable: true });' + LineEnding +
       'log((1234.5).toLocaleString("en"), typeof Intl, keys(Temporal));' + LineEnding +
       'log(Temporal.PlainTime.from("12:00").toLocaleString("en"), keys(Temporal.PlainDate.prototype));'; CompatOnly: False),
    (Name: 'Annex B accessor lookups first';
     Source: 'log(typeof globalThis.__lookupGetter__("Temporal"), typeof globalThis.__lookupSetter__("Intl"),' + LineEnding +
       '  typeof Number.prototype.__lookupGetter__("toLocaleString"), typeof Date.prototype.__lookupSetter__("toLocaleString"));' + LineEnding +
       'globalThis.__defineGetter__("Temporal", () => 3); log(Temporal, show(globalThis, "Temporal"));'; CompatOnly: True),
    (Name: 'a first use that throws';
     Source: 'try { Temporal.PlainDate.from("bad"); } catch (e) { log(e.name, e.message); }' + LineEnding +
       'try { new Intl.Locale(""); } catch (e) { log(e.name, e.message); }' + LineEnding +
       'try { (1).toLocaleString("x-!!"); } catch (e) { log(e.name, e.message); }' + LineEnding +
       'log(Temporal.PlainDate.from("2020-01-02").day, new Intl.Locale("de").language);'; CompatOnly: False),
    (Name: 'a locale method that throws first';
     Source: 'try { "a".localeCompare("b", "x-!!"); } catch (e) { log(e.name, e.message); }' + LineEnding +
       'try { new Date(NaN).toLocaleDateString("en", { timeZone: "Nowhere/Nothing" }); } catch (e) { log(e.name, e.message); }' + LineEnding +
       'log(typeof Intl, keys(Intl));'; CompatOnly: False),
    (Name: 'structuredClone first';
     Source: 'if (typeof structuredClone !== "function") log("no structuredClone"); else {' + LineEnding +
       'try { structuredClone(Temporal.Now.instant()); } catch (e) { log(e.name, e.message); }' + LineEnding +
       'try { structuredClone(new Intl.Collator("en")); } catch (e) { log(e.name, e.message); }' + LineEnding +
       'try { structuredClone(Temporal.PlainDate.prototype); } catch (e) { log(e.name, e.message); }' + LineEnding +
       'log(structuredClone(new Date(0)).getTime()); }' + LineEnding + 'log(typeof Temporal, typeof Intl);'; CompatOnly: False),
    (Name: 'a proxy over the global object first';
     Source: 'const p = new Proxy(globalThis, {});' + LineEnding +
       'log(typeof p.Temporal, Reflect.getOwnPropertyDescriptor(p, "Intl").writable, Object.keys(p).length, Reflect.ownKeys(p).length);'; CompatOnly: False),
    (Name: 'object spread, assign and entries first';
     Source: 'log(Object.keys({ ...globalThis }).join(), Object.entries(globalThis).length, Object.keys(Object.assign({}, Number.prototype)).length);' + LineEnding +
       'log(JSON.stringify(Object.entries(Object.getOwnPropertyDescriptors(Number.prototype)).map(([k, d]) => [k, typeof d.value, d.enumerable])));'; CompatOnly: False),
    (Name: 'Temporal first, then Intl through it';
     Source: 'const d = Temporal.PlainDate.from("2020-01-02");' + LineEnding +
       'log(keys(Temporal.PlainDate.prototype)); log(keys(Temporal.Duration.prototype));' + LineEnding +
       'log(d.toLocaleString("en"), Temporal.Duration.from("PT1H").toLocaleString("en"), new Intl.DateTimeFormat("en").format(d));'; CompatOnly: False),
    (Name: 'the first use of Temporal by Intl';
     Source: 'const F = new Intl.DateTimeFormat("en", { timeZone: "UTC" }), D = new Date(0);' + LineEnding +
       'log(F.format(0), F.format(D), F.formatRange(0, D), F.format({ valueOf: () => 0 }));' + LineEnding +
       'Object.defineProperty(D, Symbol.toPrimitive, { value: () => 86400000 }); log(F.format(D));' + LineEnding +
       'log(new Intl.DateTimeFormat("en-u-ca-chinese", { month: "numeric", timeZone: "UTC" }).format(1679486400000));' + LineEnding +
       'log(new Intl.DurationFormat("en").format({ hours: 1 }), new Intl.DurationFormat("en").format("PT2M"), listing());'; CompatOnly: False),
    (Name: 'a Temporal prototype''s locale method first, its Intl not used yet';
     Source: 'const M = Temporal.PlainDate.prototype.toLocaleString; log(typeof M, M.length, M.name);' + LineEnding +
       'log(delete Temporal.PlainTime.prototype.toLocaleString, keys(Temporal.PlainTime.prototype));' + LineEnding +
       'log(M.call(Temporal.PlainDate.from("2020-01-02"), "en"), Temporal.Duration.from("PT1H").toLocaleString("en"), listing());'; CompatOnly: False),
    (Name: 'Intl first, then Temporal';
     Source: 'log(new Intl.DateTimeFormat("en", { timeZone: "UTC" }).format(new Date(0)), keys(Intl), (1.5).toLocaleString("de"));' + LineEnding +
       'log(Temporal.PlainDate.from("2020-01-02").toLocaleString("en"), keys(Temporal.PlainDate.prototype));' + LineEnding +
       'log(new Intl.DurationFormat("en").format(Temporal.Duration.from("PT1H")));'; CompatOnly: False),
    (Name: 'a locale method first';
     Source: 'log((12345.678).toLocaleString("de-DE"), (10n ** 20n).toLocaleString("en"));' + LineEnding +
       'log(new Date(0).toLocaleString("en", { timeZone: "UTC" }), "Straße".toLocaleUpperCase("de"));' + LineEnding +
       'log(typeof Intl, typeof Temporal, show(globalThis, "Intl"));'; CompatOnly: False),
    (Name: 'Temporal from Date first';
     Source: 'const i = new Date(0).toTemporalInstant();' + LineEnding +
       'log(i.toString(), Object.getPrototypeOf(i) === Temporal.Instant.prototype, typeof Temporal.PlainMonthDay.compare, keys(Temporal.PlainMonthDay));'; CompatOnly: False),
    (Name: 'Temporal deleted before Intl, then the PlainMonthDay hook';
     Source: 'const T = Temporal; delete globalThis.Temporal; log(typeof Intl, typeof T.PlainMonthDay.compare, keys(T.PlainMonthDay));'; CompatOnly: False),
    (Name: 'constructors, names and lengths';
     Source: 'for (const ns of [Temporal, Intl]) for (const k of Reflect.ownKeys(ns)) {' + LineEnding +
       '  const v = ns[k]; if (typeof v === "function") log(String(k), v.name, v.length, keys(v), v.prototype === undefined ? "no prototype" : keys(v.prototype));' + LineEnding +
       '}'; CompatOnly: False),
    (Name: 'a getter of Temporal first';
     Source: 'const g = Object.getOwnPropertyDescriptor(Temporal.PlainDate.prototype, "year").get;' + LineEnding +
       'log(g.name, g.length, g.call(Temporal.PlainDate.from("2020-01-02")));'; CompatOnly: False),
    (Name: 'a ShadowRealm first';
     Source: 'if (typeof ShadowRealm === "function") {' + LineEnding +
       '  const r = new ShadowRealm();' + LineEnding +
       '  log(r.evaluate("typeof Temporal + typeof Intl + Reflect.ownKeys(globalThis).length + (1).toLocaleString(\"en\")"));' + LineEnding +
       '} else log("no ShadowRealm");' + LineEnding +
       'log(typeof Temporal, listing());'; CompatOnly: False),
    (Name: 'the host modules, first imported';
     Source: 'const SPECS = ["goccia:json5", "goccia:jsonl", "goccia:csv", "goccia:tsv", "goccia:yaml", "goccia:toml", "goccia:semver", "node:async_hooks"];' + LineEnding +
       'if (typeof console === "undefined") log("bare: no host modules", listing(), tests());' + LineEnding +
       { the global object's keys and the locale methods' prototypes, with their attributes, before the first imports
         and after they settle: a build that defined or changed anything shared would show here }
       'else {' + LineEnding +
       '  const attrs = () => Reflect.ownKeys(globalThis).map((k) => show(globalThis, k)).join("|");' + LineEnding +
       '  console.log("before:", listing(), tests(), attrs());' + LineEnding +
       '  Promise.all(SPECS.map((s) => import(s).then((m) => `${s} ${Reflect.ownKeys(m).map(String).join()} ${typeof m.parse === "function" ? m.parse.name + m.parse.length : ""}`)))' + LineEnding +
       '    .then((rows) => { for (const r of rows) console.log(r); console.log("after:", listing(), tests(), attrs()); });' + LineEnding +
       '}'; CompatOnly: False),
    (Name: 'a host module whose first use throws';
     Source: 'if (typeof console === "undefined") log("bare: no host modules");' + LineEnding +
       'else {' + LineEnding +
       '  import("goccia:json5").then((m) => m.parse("{a:")).catch((e) => console.log(e.name, e.message, e.lineNumber, e.columnNumber));' + LineEnding +
       '  import("goccia:semver").then((m) => new m.SemVer("not a version")).catch((e) => console.log(e.name, e.message));' + LineEnding +
       '  import("goccia:csv").then((m) => m.parse(1, 2, 3)).catch((e) => console.log(e.name, e.message));' + LineEnding +
       '}'; CompatOnly: False),
    (Name: 'host modules first imported after a script changed the intrinsics';
     Source: 'if (typeof console === "undefined") log("bare: no host modules");' + LineEnding +
       'else {' + LineEnding +
       '  const ownKeys = Reflect.ownKeys, log2 = console.log;' + LineEnding +
       '  Object.keys = () => ["changed"]; Object.defineProperty = () => { throw new Error("changed defineProperty"); };' + LineEnding +
       '  Boolean.prototype.valueOf = () => "changed";' + LineEnding +
       '  Reflect.defineProperty(Object.prototype, "satisfies", { set(v) { log2("a setter saw satisfies"); }, configurable: true });' + LineEnding +
       '  import("goccia:json5").then((m) => log2(m.stringify({ a: [1, new Boolean(true)], b: "x" }), JSON.stringify(m.parse("{a: [1,], b: .5}"))));' + LineEnding +
       '  import("goccia:semver").then((m) => log2(ownKeys(m.functions).length, m.satisfies("1.2.3", "^1"), m.parse.length));' + LineEnding +
       '  import("goccia:csv").then((m) => log2(JSON.stringify(m.parse("a,b\n1,2")), m.stringify([{ a: 1 }])));' + LineEnding +
       '  import("node:async_hooks").then((m) => log2(Object.prototype.toString.call(new m.AsyncLocalStorage())));' + LineEnding +
       '}'; CompatOnly: False),
    (Name: 'host modules first imported with Object.prototype answering every name their preludes use';
     Source: '#host-names'; CompatOnly: False),
    (Name: 'the web platform: keys and attribute tests, then each first use';
     Source: 'const W = ["URL", "URLSearchParams", "TextEncoder", "TextDecoder", "DOMException", "ErrorEvent", "PromiseRejectionEvent", "Event", "CustomEvent", "AbortController", "AbortSignal", "Blob", "File", "Headers", "Response", "fetch"];' + LineEnding +
       'const before = listing();' + LineEnding +
       'log(W.map((k) => `${k in globalThis}${Object.hasOwn(globalThis, k)}${globalThis.propertyIsEnumerable(k)}`).join());' + LineEnding +
       'for (const k of W) { const v = globalThis[k]; log(k, typeof v, typeof v === "function" ? `${v.name}/${v.length} ${keys(v)}` : "", v && v.prototype ? keys(v.prototype) : ""); }' + LineEnding +
       'log(listing() === before, W.map((k) => show(globalThis, k)).join("|"));' + LineEnding +
       'if (typeof EventTarget === "function") log(Object.getPrototypeOf(globalThis) === EventTarget.prototype, Object.getPrototypeOf(Event.prototype) === Object.prototype,' + LineEnding +
       '  Object.getPrototypeOf(File) === Blob, Object.getPrototypeOf(AbortSignal.prototype) === EventTarget.prototype, Object.getPrototypeOf(DOMException.prototype) === Error.prototype,' + LineEnding +
       '  Object.getPrototypeOf(CustomEvent) === Event, new File([], "f") instanceof Blob, AbortSignal.abort() instanceof EventTarget);'; CompatOnly: False),
    (Name: 'web globals deleted, defined and assigned before their first use';
     Source: 'log(delete globalThis.URL, delete globalThis.DOMException, typeof globalThis.URL, typeof globalThis.DOMException);' + LineEnding +
       'Object.defineProperty(globalThis, "TextEncoder", { value: 1 }); globalThis.Event = 5; globalThis.Blob = 6;' + LineEnding +
       'log(show(globalThis, "TextEncoder"), show(globalThis, "Event"), show(globalThis, "Blob"), listing());' + LineEnding +
       'try { atob("!"); } catch (e) { log(e.name, e.code, Object.prototype.toString.call(e), e instanceof Error); }' + LineEnding +
       'if (typeof fetch === "function") {' + LineEnding +
       '  const r = new Response("hi", { headers: { "x-a": "1" } }); log(r.headers.get("x-a"), r.status, Object.prototype.toString.call(r));' + LineEnding +
       '  log(new TextDecoder().decode(new Uint8Array([104, 105])), new URLSearchParams("a=1").get("a"), structuredClone(new File(["ab"], "n")).name);' + LineEnding +
       '  const c = new AbortController(); c.abort(); log(c.signal.reason.name, typeof globalThis.Event, typeof CustomEvent, listing());' + LineEnding +
       '}'; CompatOnly: False),
    (Name: 'web first uses that throw';
     Source: 'const t = (f) => { try { f(); log("no throw"); } catch (e) { log(e.name, e.message); } };' + LineEnding +
       't(() => atob("!")); t(() => btoa("\u0100")); t(() => new DOMException(Symbol()));' + LineEnding +
       't(() => structuredClone(() => 1)); t(() => structuredClone(Symbol()));' + LineEnding +
       'if (typeof URL === "function") {' + LineEnding +
       '  t(() => new URL("not a url")); t(() => new TextDecoder("nope")); t(() => new Event()); t(() => AbortSignal.timeout(-1));' + LineEnding +
       '  t(() => new Blob(1)); t(() => new Headers([["bad name", "x"]])); t(() => new File([])); t(() => Response.json(1n));' + LineEnding +
       '  t(() => new AbortSignal()); t(() => URLSearchParams.prototype.get.call({}, "a")); t(() => TextEncoder.prototype.encode.call(1));' + LineEnding +
       '  fetch("data:,x", { signal: 1 }).catch((e) => console.log("fetch:", e.name, e.message));' + LineEnding +
       '}'; CompatOnly: False),
    (Name: 'web errors reported first';
     Source: 'if (typeof addEventListener !== "function") log("bare: no events", typeof reportError, typeof queueMicrotask);' + LineEnding +
       'else {' + LineEnding +
       '  globalThis.onerror = (m, s, l, c, e) => { console.log("onerror", m, e && e.message); return true; };' + LineEnding +
       '  reportError(new Error("first"));' + LineEnding +
       '  addEventListener("error", (e) => { console.log("listener", e.constructor.name, e.message, e.isTrusted, e.cancelable); e.preventDefault(); });' + LineEnding +
       '  reportError(new TypeError("second"));' + LineEnding +
       '  queueMicrotask(() => { throw new RangeError("third"); });' + LineEnding +
       '  const c = new AbortController(); addEventListener("x", () => console.log("x ran"), { signal: c.signal }); c.abort();' + LineEnding +
       '  dispatchEvent(new Event("x")); console.log(typeof ErrorEvent, keys(ErrorEvent.prototype), listing());' + LineEnding +
       '}'; CompatOnly: False),
    (Name: 'web globals first used with Object.prototype answering every name their preludes use';
     Source: '#web-names'; CompatOnly: False),
    (Name: 'RegExp''s legacy statics at the start and around first uses';
     Source: 'const statics = () => JSON.stringify([RegExp.input, RegExp.lastMatch, RegExp.lastParen, RegExp.leftContext, RegExp.rightContext, RegExp.$1, RegExp.$2]);' + LineEnding +
       'log("start", statics());' + LineEnding +
       '/a(b)(c)?/.exec("xabz");' + LineEnding +
       'log(typeof Temporal.Now, (1).toLocaleString("en"), typeof URL, typeof TextEncoder, typeof DOMException, typeof Event, typeof Headers);' + LineEnding +
       'log("after the first uses", statics());' + LineEnding +
       'try { atob("!"); } catch (e) { log(e.name); } log("after a build an error made", statics());'; CompatOnly: False),
    (Name: 'first use at the deepest call by frames';
     Source: 'let seen; const s = (n) => { try { s(n + 1); } catch (e) { if (seen === undefined) seen = `${n} ${typeof Temporal} ${typeof Intl} ${typeof (1).toLocaleString}`; } return 0; };' + LineEnding +
       's(0); log(seen, Temporal.PlainDate.from("2020-01-02").day);'; CompatOnly: False),
    (Name: 'first use at the deepest call by registers';
     Source: ''; CompatOnly: False),
    (Name: 'first use from a function hot enough to be compiled';
     Source: 'const f = (i) => i < 40 ? i : `${typeof Temporal} ${Temporal.PlainDate.from("2020-01-02").add({ days: i }).day} ${(1234.5).toLocaleString("en")} ${keys(Intl).length}`;' + LineEnding +
       'let r; for (const i of Array.from({ length: 50 }, (_, k) => k)) r = f(i); log(r);'; CompatOnly: False),
    (Name: 'the whole surface, walked';
     Source: 'const seen = new Set(); const lines = [];' + LineEnding +
       'const walk = (name, o, d) => { if (o === null || (typeof o !== "object" && typeof o !== "function") || seen.has(o) || d > 4) return; seen.add(o);' + LineEnding +
       '  for (const k of Reflect.ownKeys(o)) { const s = show(o, k); lines.push(`${name}.${String(k)} ${s}`); const desc = Object.getOwnPropertyDescriptor(o, k);' + LineEnding +
       '    if (desc !== undefined && "value" in desc) walk(`${name}.${String(k)}`, desc.value, d + 1); } };' + LineEnding +
       'walk("globalThis", globalThis, 0); log(lines.length); log(lines.join("\n"));'; CompatOnly: False)
  );

const
  { run from the repository's root }
  LISTING_FILE = 'scripts/engine/lazy-setup-listing.txt';

var
  Failures: Integer = 0;

constructor TSink.Create;
begin
  inherited Create;
  Lines := TStringList.Create;
end;

destructor TSink.Destroy;
begin
  Lines.Free;
  inherited Destroy;
end;

procedure TSink.Line(const Method, Text: UnicodeString);
begin
  Lines.Add(string(Method + ': ' + Text));
end;

procedure Fail(const AMessage: UnicodeString);
begin
  WriteLn('FAIL: ', AMessage);
  Inc(Failures);
end;

{ the first use from the deepest call a script can make where the register stack fills first: a function of 1,000
  registers calls itself until no further call fits, its deepest catch calls a small function that calls itself until
  no further call fits, and the deepest catch of that makes the first use, with fewer registers left than any build
  takes; the depths it prints show where it ran }
function RegistersProbe: UnicodeString;
var I: Integer; Decl, Sum: UnicodeString;
begin
  Decl := '';
  Sum := '';
  for I := 0 to 999 do
  begin
    Decl := Decl + 'const a' + IntToStr(I) + ' = n + ' + IntToStr(I) + '; ';
    if I > 0 then Sum := Sum + ' + ';
    Sum := Sum + 'a' + IntToStr(I);
  end;
  Result := 'let seen, big = 0;' + LineEnding +
    'const s = (n) => { try { s(n + 1); } catch (e) { if (seen === undefined) seen = `${big} ${n} ${typeof Temporal} ${typeof Intl}`; } return 0; };' +
    LineEnding + 'const r = (n) => { ' + Decl + 'try { r(n + 1); } catch (e) { if (seen === undefined) { big = n; s(0); } } return ' +
    Sum + '; };' + LineEnding + 'r(0); log(seen, Temporal.PlainDate.from("2020-01-02").day);';
end;

{ a lookup a host module's build makes of a name an object lacks reaches Object.prototype, where a script can answer it
  (the tripwire wraps only properties that exist): every name the six host-module preludes and web.js spell (after a
  dot, or as a quoted word) that Object.prototype lacks gets a getter and a setter there that record the access and
  behave as if it were absent, and each module's first import prints what was recorded. A build that reads or writes such a
  name records it with deferred set-up only (eagerly it ran before the script) }
const
  { web.js too: jsonl's build constructs its TextDecoder }
  HOST_PRELUDES: array[0..6] of string = ('json5.js', 'jsonl.js', 'delimited.js', 'datatree.js', 'semver.js',
    'asynchooks.js', 'web.js');

function JsStringLiteral(const S: UnicodeString): UnicodeString;
var I: Integer; C: WideChar;
begin
  Result := '"';
  for I := 1 to Length(S) do
  begin
    C := S[I];
    case C of
      '"': Result := Result + '\"';
      '\': Result := Result + '\\';
      #10: Result := Result + '\n';
      #13: Result := Result + '\r';
    else
      if Ord(C) < 32 then Result := Result + '\u' + UnicodeString(IntToHex(Ord(C), 4))
      else Result := Result + C;
    end;
  end;
  Result := Result + '"';
end;

function HostNamesProbe: UnicodeString;
var I: Integer; L: TStringList; Text: UnicodeString;
begin
  Text := '';
  L := TStringList.Create;
  try
    for I := Low(HOST_PRELUDES) to High(HOST_PRELUDES) do
    begin
      L.LoadFromFile('source/engine/prelude/' + HOST_PRELUDES[I]);
      Text := Text + UTF8Decode(L.Text);
    end;
  finally
    L.Free;
  end;
  Result := 'if (typeof console === "undefined") log("bare: no host modules");' + LineEnding +
    'else {' + LineEnding +
    '  const SOURCE = ' + JsStringLiteral(Text) + ';' + LineEnding +
    '  const names = new Set();' + LineEnding +
    '  for (const m of SOURCE.matchAll(/\.([A-Za-z_$][\w$]*)|[''"]([A-Za-z_$][\w$]*)[''"]/g)) names.add(m[1] ?? m[2]);' +
    LineEnding +
    '  const hits = [], print = console.log, has = Object.hasOwn, define = Reflect.defineProperty, OP = Object.prototype;' +
    LineEnding +
    '  let answered = 0;' + LineEnding +
    '  for (const k of names) if (k !== "then" && !has(OP, k)) { answered++; define(OP, k, { __proto__: null, get() { hits.push(`get ${k}`); ' +
    'return undefined; }, set(v) { hits.push(`set ${k}`); define(this, k, { __proto__: null, value: v, writable: true, enumerable: true, ' +
    'configurable: true }); }, configurable: true }); }' + LineEnding +
    '  const SPECS = ["goccia:json5", "goccia:jsonl", "goccia:csv", "goccia:tsv", "goccia:yaml", "goccia:toml", ' +
    '"goccia:semver", "node:async_hooks"];' + LineEnding +
    '  (async () => {' + LineEnding +
    '    print("names answered:", answered > 100);' + LineEnding +
    '    for (const s of SPECS) { hits.length = 0; const m = await import(s); const fns = Reflect.ownKeys(m).filter((k) => ' +
    'typeof m[k] === "function").map((k) => `${String(k)}/${m[k].length}`); print(s, keys(m), fns.join(), "|", hits.join()); }' +
    LineEnding +
    '  })().catch((e) => print("failed:", e.name, e.message));' + LineEnding +
    '}';
end;

{ the same for the web platform (ADR 0269): every name url.js, web.js, events.js and fetch.js spell that Object.prototype
  lacks answers there, and each first use prints what was recorded. A build that reads or writes such a name records it
  with deferred set-up only }
const
  WEB_PRELUDES: array[0..3] of string = ('url.js', 'web.js', 'events.js', 'fetch.js');

function WebNamesProbe: UnicodeString;
var I: Integer; L: TStringList; Text: UnicodeString;
begin
  Text := '';
  L := TStringList.Create;
  try
    for I := Low(WEB_PRELUDES) to High(WEB_PRELUDES) do
    begin
      L.LoadFromFile('source/engine/prelude/' + WEB_PRELUDES[I]);
      Text := Text + UTF8Decode(L.Text);
    end;
  finally
    L.Free;
  end;
  Result := 'if (typeof fetch === "undefined") log("bare: no fetch", typeof DOMException);' + LineEnding +
    'else {' + LineEnding +
    '  const SOURCE = ' + JsStringLiteral(Text) + ';' + LineEnding +
    '  const names = new Set();' + LineEnding +
    '  for (const m of SOURCE.matchAll(/\.([A-Za-z_$][\w$]*)|[''"]([A-Za-z_$][\w$]*)[''"]/g)) names.add(m[1] ?? m[2]);' +
    LineEnding +
    '  const hits = [], print = console.log, has = Object.hasOwn, define = Reflect.defineProperty, OP = Object.prototype;' +
    LineEnding +
    '  let answered = 0;' + LineEnding +
    '  for (const k of names) if (k !== "then" && !has(OP, k)) { answered++; define(OP, k, { __proto__: null, get() { hits.push(`get ${k}`); ' +
    'return undefined; }, set(v) { hits.push(`set ${k}`); define(this, k, { __proto__: null, value: v, writable: true, enumerable: true, ' +
    'configurable: true }); }, configurable: true }); }' + LineEnding +
    '  print("names answered:", answered > 100);' + LineEnding +
    '  const USES = [["DOMException", () => new DOMException("m", "AbortError").code], ["TextEncoder", () => new TextEncoder().encode("ab").length], ' +
    '["URL", () => new URL("https://a.test/?x=1").search], ["Event", () => typeof Event], ["AbortSignal", () => AbortSignal.abort().aborted], ' +
    '["Blob", () => typeof Blob], ["fetch", () => typeof fetch], ["Response", () => new Response("x").status], ' +
    '["structuredClone", () => structuredClone(new Blob(["ab"])).size]];' + LineEnding +
    '  for (const [k, f] of USES) { hits.length = 0; let r; try { r = f(); } catch (e) { r = `${e.name}: ${e.message}`; } print(k, r, "|", hits.join()); }' +
    LineEnding + '}';
end;

function CompatProfile: TLangProfile;
begin
  Result := RecommendedProfile;
  Result.Asi := True; Result.VarDecl := True; Result.FuncDecl := True; Result.ForLoop := True;
  Result.WhileLoop := True; Result.LooseEq := True; Result.NonStrict := True; Result.ArgumentsObject := True;
  Result.Labels := True; Result.ForIn := True; Result.AnnexB := True; Result.ShadowRealm := True;
  Result.FunctionCtor := True;
end;

function RunProbe(Lazy: Boolean; Mode: TMode; const Source: UnicodeString; MaxInstructions: Int64): TOutcome;
var
  E: TGocciaEngine;
  Sink: TSink;
  R: TGocciaRunResult;
  Err: UnicodeString;
begin
  SetLazySetup(Lazy);
  Sink := TSink.Create;
  E := TGocciaEngine.Create;
  try
    if Mode = mUnrestricted then E.Profile := Default(TLangProfile);
    if Mode = mCompat then E.Profile := CompatProfile;
    E.Bare := Mode = mBare;
    E.SourceKind := gskScript;
    E.ExposeTimers := False;
    E.OnConsole := Sink.Line;
    E.ResultForm := grfString;
    { MaxInstructions < 0: no deadline and nothing counted, so that compiled code may run }
    if MaxInstructions >= 0 then E.TimeoutMs := 60000;
    if MaxInstructions > 0 then E.MaxInstructions := MaxInstructions
    else if MaxInstructions = 0 then E.MeasureInstructions := True;
    if not E.PrepareHost(Err) then raise Exception.Create('prepare: ' + string(Err));
    R := E.Run('/probe.js', HELPERS + Source + LineEnding + 'out.join("\n");');
    Result.Output := R.ResultText + UnicodeString(Sink.Lines.Text);
    Result.Ok := R.Ok;
    Result.Aborted := R.Aborted;
    Result.Error := R.ErrorMessage;
    Result.Instructions := R.InstructionCount;
  finally
    E.Free;
    Sink.Free;
    SetLazySetup(True);
  end;
end;

const
  MODE_NAMES: array[TMode] of UnicodeString = ('recommended', 'compat-all', 'unrestricted', 'bare');

procedure CheckProbe(const P: TProbe; Mode: TMode);
var
  Src, What: UnicodeString;
  L, Eg, Capped, PlainL, PlainE: TOutcome;
begin
  if P.Source = '' then Src := RegistersProbe
  else if P.Source = '#host-names' then Src := HostNamesProbe
  else if P.Source = '#web-names' then Src := WebNamesProbe
  else Src := P.Source;
  What := P.Name + ' (' + MODE_NAMES[Mode] + ')';
  Eg := RunProbe(False, Mode, Src, 0);
  L := RunProbe(True, Mode, Src, 0);
  if not Eg.Ok then
    Fail(What + ': the probe failed without deferred set-up: ' + Eg.Error);
  if Eg.Ok and (Eg.Output = '') then Fail(What + ': the probe printed nothing');
  if L.Output <> Eg.Output then
    Fail(What + ': the output differs.' + LineEnding + '--- deferred' + LineEnding + L.Output + '--- eager' + LineEnding +
      Eg.Output)
  else if (L.Ok <> Eg.Ok) or (L.Aborted <> Eg.Aborted) or (L.Error <> Eg.Error) then
    Fail(What + ': the outcome differs: deferred "' + L.Error + '", eager "' + Eg.Error + '"')
  else if L.Instructions <> Eg.Instructions then
    Fail(What + ': deferred set-up counted ' + IntToStr(L.Instructions) + ' instructions, eager ' +
      IntToStr(Eg.Instructions))
  else if Eg.Ok then
  begin
    { exactly the instructions the run takes without deferred set-up: its first use is charged nothing more }
    Capped := RunProbe(True, Mode, Src, Int64(Eg.Instructions));
    if not Capped.Ok or (Capped.Output <> Eg.Output) then
      Fail(What + ': under a limit of the ' + IntToStr(Eg.Instructions) + ' instructions it takes, deferred set-up ' +
        'ended with "' + Capped.Error + '"');
  end;
  { with no limit, where compiled code may run }
  PlainE := RunProbe(False, Mode, Src, -1);
  PlainL := RunProbe(True, Mode, Src, -1);
  if (PlainL.Output <> PlainE.Output) or (PlainL.Ok <> PlainE.Ok) or (PlainL.Error <> PlainE.Error) then
    Fail(What + ': with no limit, the output or outcome differs.' + LineEnding + '--- deferred' + LineEnding +
      PlainL.Output + PlainL.Error + LineEnding + '--- eager' + LineEnding + PlainE.Output + PlainE.Error)
  else if PlainE.Output <> Eg.Output then
    Fail(What + ': with no limit, the output differs from the limited run''s');
end;

{ ---- the limits around a build ---- }

var
  { while Armed, the prototype-change hook (which a build calls as it defines accessors on its prototypes) sleeps
    SleepMs and, at its call number AbortCall, requests AbortAt's abort }
  Armed: Boolean;
  HookCalls: Integer;
  SleepMs, AbortCall: Integer;
  AbortAt: IGocciaAbortHandle;
  RunAbort: IGocciaAbortHandle;
  SavedProtoHook: procedure;

procedure InBuild;
begin
  { a build runs: the frame bound is RunSetup's }
  if Armed and (FrameLimitBase > FRAME_MAX) then
  begin
    Inc(HookCalls);
    if SleepMs > 0 then Sleep(SleepMs);
    if (AbortAt <> nil) and (HookCalls = AbortCall) then
    begin
      AbortAt.Request;
      AbortAt := nil;
    end;
  end;
end;

procedure ProtoHook;
begin
  InBuild;
  if Assigned(SavedProtoHook) then SavedProtoHook;
end;

var SavedLazyCompile: function(T: PFuncTemplate): Boolean;

function LazyCompileWatch(T: PFuncTemplate): Boolean;
begin
  InBuild;
  Result := SavedLazyCompile(T);
end;

function RequestAbortNative(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  if RunAbort <> nil then RunAbort.Request;
  Res := VUndefined;
  Result := True;
end;

{ arm(): the hook waits for this call in a source that has it (RunLimited) }
function ArmNative(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Armed := True;
  Res := VUndefined;
  Result := True;
end;

type
  TLimitOutcome = record
    Output, Error, After: UnicodeString;
    Ok: Boolean;
    Aborted: TGocciaAbort;
    Calls: Integer;
  end;

{ Source run with deferred set-up or without, under TimeoutMs (0: none), the hook armed from the start, or from Source's
  arm() when it has one: sleeping SleepPer ms a call,
  and requesting the run's abort at its call number AbortInBuild (0: never). After: what a second run in the same engine
  prints, Temporal and Intl used (the builds finished) }
function RunLimited(Lazy: Boolean; const Source: UnicodeString; TimeoutMs, SleepPer,
  AbortInBuild: Integer): TLimitOutcome;
var E: TGocciaEngine; Sink: TSink; R: TGocciaRunResult; Err: UnicodeString;
begin
  SetLazySetup(Lazy);
  Sink := TSink.Create;
  E := TGocciaEngine.Create;
  try
    E.SourceKind := gskScript;
    E.ExposeTimers := False;
    E.OnConsole := Sink.Line;
    E.TimeoutMs := TimeoutMs;
    if not E.PrepareHost(Err) then raise Exception.Create('prepare: ' + string(Err));
    if not InjectGlobalBinding('requestAbort', NewNativeFunction(@RequestAbortNative, 'requestAbort', 0)) then
      raise Exception.Create('could not install requestAbort');
    if not InjectGlobalBinding('arm', NewNativeFunction(@ArmNative, 'arm', 0)) then
      raise Exception.Create('could not install arm');
    RunAbort := E.CaptureAbortHandle;
    AbortCall := AbortInBuild;
    if AbortInBuild > 0 then AbortAt := E.CaptureAbortHandle else AbortAt := nil;
    HookCalls := 0;
    SleepMs := SleepPer;
    SavedLazyCompile := LazyCompileHook;
    LazyCompileHook := @LazyCompileWatch;
    Armed := Pos(UnicodeString('arm()'), Source) = 0;
    try
      R := E.Run('/limits.js', Source);
    finally
      Armed := False;
      LazyCompileHook := SavedLazyCompile;
      AbortAt := nil;
      RunAbort := nil;
    end;
    Result.Output := UnicodeString(Sink.Lines.Text);
    Result.Ok := R.Ok;
    Result.Aborted := R.Aborted;
    Result.Error := R.ErrorMessage;
    Result.Calls := HookCalls;
    Sink.Lines.Clear;
    E.TimeoutMs := 0;
    R := E.Run('/after.js', 'console.log(typeof Intl.NumberFormat, new Intl.NumberFormat("en").format(1234.5), ' +
      'Temporal.PlainDate.from("2020-01-02").day);');
    Result.After := UnicodeString(Sink.Lines.Text) + R.ErrorMessage;
  finally
    E.Free;
    Sink.Free;
    SetLazySetup(True);
  end;
end;

const
  { the keys of the global object and of the prototypes deferred properties live on, those properties' attributes,
    Temporal's prototypes and both namespaces, before and after the first use: scripts/engine/lazy-setup-listing.txt
    holds what the engine printed before deferred set-up existed }
  LISTING =
    'const keys = (o) => Reflect.ownKeys(o).map(String).join(",");' + LineEnding +
    'const attrs = (o, k) => { const d = Reflect.getOwnPropertyDescriptor(o, k); return d === undefined ? "absent" : `${"value" in d ? typeof d.value : "accessor"} ${d.writable} ${d.enumerable} ${d.configurable}`; };' + LineEnding +
    'const objs = [["globalThis", globalThis], ["Number.prototype", Number.prototype], ["BigInt.prototype", BigInt.prototype], ["Date.prototype", Date.prototype], ["String.prototype", String.prototype]];' + LineEnding +
    'const lines = [];' + LineEnding +
    'for (const [n, o] of objs) lines.push(`${n}: ${keys(o)}`);' + LineEnding +
    'const DEFERRED = ["Temporal", "Intl", "toLocaleString", "toLocaleDateString", "toLocaleTimeString", "localeCompare", "toLocaleLowerCase", "toLocaleUpperCase"];' + LineEnding +
    'for (const [n, o] of objs) for (const k of DEFERRED) if (Reflect.ownKeys(o).includes(k)) lines.push(`${n}.${k} ${attrs(o, k)}`);' + LineEnding +
    'for (const c of Reflect.ownKeys(Temporal)) { const v = Temporal[c]; if (typeof v === "function" && typeof v.prototype === "object") lines.push(`Temporal.${String(c)}.prototype: ${keys(v.prototype)} | toLocaleString ${attrs(v.prototype, "toLocaleString")}`); }' + LineEnding +
    'lines.push(`Temporal: ${keys(Temporal)}`, `Intl: ${keys(Intl)}`);' + LineEnding +
    'for (const [n, o] of objs) lines.push(`${n}: ${keys(o)}`);' + LineEnding +
    'lines.join("\n");';
  AFTER_LINE = 'log: function 1,234.5 2' + LineEnding;
  FIRST_USE = 'console.log("before"); const f = new Intl.NumberFormat("en"); ' +
    'console.log(f.format(1234.5), Temporal.PlainDate.from("2020-01-02").day);';

  INTL_BUILT = 'typeof Intl.NumberFormat; ';
  NESTED_USE = 'console.log("before"); const P = Temporal.PlainDate.prototype; arm(); const f = P.toLocaleString; ' +
    'console.log(typeof f);';

{ the listing as the engine printed it before deferred set-up existed, with deferred set-up and without }
procedure CheckListing;
var Expected: TStringList; Lazy: Boolean; Sink: TSink; E: TGocciaEngine; R: TGocciaRunResult; Err, Want: UnicodeString;
begin
  Expected := TStringList.Create;
  try
    Expected.LoadFromFile(LISTING_FILE);
    { the run joins its lines with LF on every platform }
    Want := StringReplace(UnicodeString(Expected.Text), LineEnding, #10, [rfReplaceAll]);
  finally
    Expected.Free;
  end;
  for Lazy := False to True do
  begin
    SetLazySetup(Lazy);
    Sink := TSink.Create;
    E := TGocciaEngine.Create;
    try
      E.SourceKind := gskScript;
      E.ExposeTimers := False;
      E.OnConsole := Sink.Line;
      E.ResultForm := grfString;
      if not E.PrepareHost(Err) then raise Exception.Create('prepare: ' + string(Err));
      R := E.Run('/listing.js', LISTING);
      if not R.Ok then Fail('listing: ' + R.ErrorMessage)
      else if R.ResultText + #10 <> Want then
        Fail('listing (deferred set-up ' + BoolToStr(Lazy, 'on', 'off') + '): differs from ' + LISTING_FILE + ':' +
          LineEnding + R.ResultText);
    finally
      E.Free;
      Sink.Free;
      SetLazySetup(True);
    end;
  end;
end;

procedure CheckLimits;
var L, Eg: TLimitOutcome; Whole, Outer, AbortIn: Integer;
begin
  SavedProtoHook := ProtoChangeHook;
  ProtoChangeHook := @ProtoHook;
  try
    { the deadline waits while a build runs: 200 ms, and builds slowed well past it }
    Eg := RunLimited(False, FIRST_USE, 200, 25, 0);
    L := RunLimited(True, FIRST_USE, 200, 25, 0);
    if L.Calls * 25 <= 400 then
      Fail('deadline: the builds called the prototype-change hook ' + IntToStr(L.Calls) + ' times, too few to pass ' +
        'the deadline')
    else if not L.Ok or (L.Output <> Eg.Output) or not Eg.Ok then
      Fail('deadline: a build slowed past the deadline ended the run: deferred "' + L.Error + '" ' + L.Output +
        ', eager "' + Eg.Error + '"');
    if L.After <> AFTER_LINE then Fail('deadline: the engine after the run printed ' + L.After);
    { a host's abort inside a build: held until the build ends, then the run ends as the host asked, the build whole }
    L := RunLimited(True, FIRST_USE, 0, 0, 1);
    if L.Calls = 0 then Fail('abort in a build: the builds never called the prototype-change hook')
    else if (L.Aborted <> gaHostAbort) or (L.Output <> 'log: before' + LineEnding) then
      Fail('abort in a build: the run ended with "' + L.Error + '" after printing ' + L.Output);
    if L.After <> AFTER_LINE then Fail('abort in a build: the engine after the run printed ' + L.After);
    { the same inside a build that another build runs: held until the outer one ends }
    Whole := RunLimited(True, NESTED_USE, 0, 0, 0).Calls;
    { the outer build's own calls, Intl's build done before it: fewer than half of all, so that the middle call, with
      as many before it as after, is in Intl's }
    Outer := RunLimited(True, INTL_BUILT + NESTED_USE, 0, 0, 0).Calls;
    if (Outer < 1) or (Outer >= Whole div 2) then
      Fail('abort in a nested build: the outer build makes ' + IntToStr(Outer) + ' of the ' + IntToStr(Whole) +
        ' hook calls, so the middle one may not be in the build it runs');
    for AbortIn in TArray<Integer>.Create(1, Whole div 2) do
    begin
      L := RunLimited(True, NESTED_USE, 0, 0, AbortIn);
      if L.Calls <> Whole then
        Fail('abort in a nested build, at hook call ' + IntToStr(AbortIn) + ': the builds made ' + IntToStr(L.Calls) +
          ' calls, ' + IntToStr(Whole) + ' without an abort')
      else if (L.Aborted <> gaHostAbort) or (L.Output <> 'log: before' + LineEnding) then
        Fail('abort in a nested build, at hook call ' + IntToStr(AbortIn) + ': the run ended with "' + L.Error +
          '" after printing ' + L.Output);
      if L.After <> AFTER_LINE then Fail('abort in a nested build: the engine after the run printed ' + L.After);
    end;
    { a run the host ended before its first use ends there, as the engine without deferred set-up ends it at its next
      call; the build has not run }
    Eg := RunLimited(False, 'console.log("a"); requestAbort(); const t = typeof Temporal; console.log(t);', 0, 0, 0);
    L := RunLimited(True, 'console.log("a"); requestAbort(); const t = typeof Temporal; console.log(t);', 0, 0, 0);
    if (L.Aborted <> gaHostAbort) or (Eg.Aborted <> gaHostAbort) or (L.Output <> Eg.Output) then
      Fail('abort before the first use: deferred ' + L.Output + L.Error + ', eager ' + Eg.Output + Eg.Error);
    if L.Calls <> 0 then Fail('abort before the first use: a build ran');
    if L.After <> AFTER_LINE then Fail('abort before the first use: the engine after the run printed ' + L.After);
  finally
    ProtoChangeHook := SavedProtoHook;
  end;
end;

{ a memory refusal waiting for the next back edge or call when the first use comes: the build runs and the refusal is
  thrown at that call, as without deferred set-up (reading a property never throws it). The script keeps about 4.5 MB,
  then makes an array literal with no back edge or call in it, reads Temporal and calls g; limits in 32 KiB steps put
  the refusal at each point of it, between the literal and the call among them. Prints s=1 when the read threw, s=2
  when the call did }
function MemorySource: UnicodeString;
var I: Integer;
begin
  Result := 'const keep = [];' + LineEnding +
    'for (const i of Array.from({ length: 280 }, (_, k) => k)) keep.push(new Array(2000));' + LineEnding +
    'let s = 0, err = "none";' + LineEnding + 'const g = () => 0;' + LineEnding + 'try { const a = [';
  for I := 0 to 7999 do
  begin
    if I > 0 then Result := Result + ',';
    Result := Result + '[' + UnicodeString(IntToStr(I)) + ']';
  end;
  Result := Result + ']; s = 1; const t = Temporal; s = 2; g(); s = 3; keep.push(a, t); } catch (e) { err = e.name; }' +
    LineEnding + 'console.log(`s=${s} ${err}`);';
end;

procedure CheckMemory;
var
  Lazy: Boolean; Limit: Int64; Src, Text: UnicodeString; Sink: TSink; E: TGocciaEngine; Err: UnicodeString;
  AtRead, AtCall: array[Boolean] of Integer;
begin
  Src := MemorySource;
  for Lazy := False to True do
  begin
    AtRead[Lazy] := 0;
    AtCall[Lazy] := 0;
    Limit := 4 * 1024 * 1024;
    while Limit <= 10 * 1024 * 1024 do
    begin
      SetLazySetup(Lazy);
      Sink := TSink.Create;
      E := TGocciaEngine.Create;
      try
        E.SourceKind := gskScript;
        E.ExposeTimers := False;
        E.OnConsole := Sink.Line;
        E.MaxMemory := Limit;
        if not E.PrepareHost(Err) then raise Exception.Create('prepare: ' + string(Err));
        E.Run('/memory.js', Src);
        Text := UnicodeString(Sink.Lines.Text);
        if Pos('s=1 RangeError', Text) > 0 then Inc(AtRead[Lazy]);
        if Pos('s=2 RangeError', Text) > 0 then Inc(AtCall[Lazy]);
      finally
        E.Free;
        Sink.Free;
        SetLazySetup(True);
      end;
      Inc(Limit, 32 * 1024);
    end;
  end;
  if AtRead[True] > 0 then
    Fail('memory: under ' + IntToStr(AtRead[True]) + ' limits a refusal waiting for the next call was thrown at the ' +
      'first use of Temporal');
  if AtRead[False] > 0 then Fail('memory: the eager engine threw a refusal at a read of Temporal');
  if (AtCall[True] = 0) or (AtCall[False] = 0) then
    Fail('memory: no limit left a refusal waiting at the first use (deferred ' + IntToStr(AtCall[True]) + ', eager ' +
      IntToStr(AtCall[False]) + ')');
end;

{ a first use where the native stack is nearly spent: an array nested N deep is joined, and the innermost element's
  toString is a bound built-in that makes the first use, so the build starts just above the native stack guard (no
  interpreter re-entry between). Up to some depth the join ends with a TypeError (the first use's result is not a
  primitive) and past it with a RangeError; the depths around where the eager engine changes from one to the other
  must end the same way with deferred set-up: no engine fault from a build refused part-way, and no RangeError from
  the placeholder's own accessor where the eager engine read a plain property. Where the guard falls inside a depth's
  frames depends on how much stack the run started with, so each depth runs from STACK_SHIFTS starting points
  STACK_SHIFT_STEP bytes apart, which together span more than one depth's frames }
function StackSource(const First: UnicodeString; Depth: Integer): UnicodeString;
begin
  Result := 'const g = ' + First + ';' + LineEnding + 'let a = [{ toString: g }];' + LineEnding +
    'for (const i of Array(' + UnicodeString(IntToStr(Depth)) + ').keys()) a = [a];' + LineEnding +
    'try { a.join(); console.log("ok"); } catch (e) { console.log(String(e)); }';
end;

function StackRun(Lazy: Boolean; const Src: UnicodeString): UnicodeString;
var Sink: TSink; E: TGocciaEngine; Err: UnicodeString; R: TGocciaRunResult;
begin
  SetLazySetup(Lazy);
  Sink := TSink.Create;
  E := TGocciaEngine.Create;
  try
    try
      E.SourceKind := gskScript;
      E.ExposeTimers := False;
      E.OnConsole := Sink.Line;
      if not E.PrepareHost(Err) then raise Exception.Create('prepare: ' + string(Err));
      R := E.Run('/stack.js', Src);
      Result := UnicodeString(Sink.Lines.Text);
      if not R.Ok then Result := Result + 'error: ' + R.ErrorMessage;
    except
      on X: Exception do Result := UnicodeString(Sink.Lines.Text) + 'raised ' + UnicodeString(X.ClassName) + ': ' +
        UnicodeString(X.Message);
    end;
  finally
    E.Free;
    Sink.Free;
    SetLazySetup(True);
  end;
end;

const
  STACK_SHIFTS = 24;
  STACK_SHIFT_STEP = 64;

var
  StackPadSink: Byte;

{ StackRun with Steps frames of at least STACK_SHIFT_STEP bytes below the caller's (Pad is read after the call, so
  the frame stays) }
function StackRunShifted(Steps: Integer; Lazy: Boolean; const Src: UnicodeString): UnicodeString;
var Pad: array[0..STACK_SHIFT_STEP - 1] of Byte;
begin
  FillChar(Pad, SizeOf(Pad), Steps);
  if Steps > 0 then Result := StackRunShifted(Steps - 1, Lazy, Src)
  else Result := StackRun(Lazy, Src);
  StackPadSink := StackPadSink xor Pad[Steps mod STACK_SHIFT_STEP];
end;

procedure CheckStack;
const
  FIRSTS: array[0..2] of UnicodeString = ('Reflect.get.bind(null, globalThis, "Temporal")',
    'Reflect.get.bind(null, globalThis, "Intl")', 'Number.prototype.toLocaleString.bind(1234.5, "en")');
var
  F, Lo, Hi, Mid, D, Shift: Integer; Src, Eg, L: UnicodeString; Differs: Boolean;
begin
  for F := Low(FIRSTS) to High(FIRSTS) do
  begin
    { the eager engine's deepest depth that ends without a RangeError, unshifted }
    Lo := 1000;
    Hi := 1000000;
    if Pos('RangeError', StackRun(False, StackSource(FIRSTS[F], Lo))) > 0 then
    begin
      Fail('stack: ' + FIRSTS[F] + ' threw a RangeError at depth ' + IntToStr(Lo));
      Continue;
    end;
    if Pos('RangeError', StackRun(False, StackSource(FIRSTS[F], Hi))) = 0 then
    begin
      Fail('stack: ' + FIRSTS[F] + ' threw no RangeError at depth ' + IntToStr(Hi));
      Continue;
    end;
    while Hi - Lo > 1 do
    begin
      Mid := (Lo + Hi) div 2;
      if Pos('RangeError', StackRun(False, StackSource(FIRSTS[F], Mid))) > 0 then Hi := Mid else Lo := Mid;
    end;
    for D := Lo - 2 to Lo + 2 do
    begin
      Src := StackSource(FIRSTS[F], D);
      Differs := False;
      Shift := 0;
      while (Shift < STACK_SHIFTS) and not Differs do
      begin
        Eg := StackRunShifted(Shift, False, Src);
        L := StackRunShifted(Shift, True, Src);
        Differs := L <> Eg;
        if Differs then
          Fail('stack: ' + FIRSTS[F] + ' at depth ' + IntToStr(D) + ', ' + IntToStr(Shift) + ' frames down (the ' +
            'eager engine''s RangeError starts at ' + IntToStr(Hi) + ' unshifted)' + LineEnding + '--- deferred' +
            LineEnding + L + LineEnding + '--- eager' + LineEnding + Eg);
        Inc(Shift);
      end;
    end;
  end;
end;

var
  I: Integer;
  Mode: TMode;
begin
  for I := Low(PROBES) to High(PROBES) do
    for Mode := Low(TMode) to High(TMode) do
      if not PROBES[I].CompatOnly or (Mode = mCompat) then CheckProbe(PROBES[I], Mode);
  CheckListing;
  if ParamStr(1) <> '--first-uses' then
  begin
    CheckLimits;
    CheckMemory;
    CheckStack;
  end;
  if Failures > 0 then
  begin
    WriteLn(Failures, ' lazy set-up checks failed');
    Halt(1);
  end;
  WriteLn('Lazy set-up: passed');
end.
