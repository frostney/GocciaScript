program LazySetupTest;

{ Deferred set-up (Goccia.LazySetup, ADR 0266) is not observable. Each probe makes its first use of the built-ins that
  are set up on first use (Temporal, Intl and the locale methods Intl defines on Number, BigInt, Date and String) in a
  different way: listing keys, testing attributes, reading a descriptor, deleting, defining, assigning, freezing,
  declaring a global over one, a first use that throws, at a script's deepest call by frames and by registers. Each
  runs in a fresh engine with deferred set-up and in one without it (SetLazySetup(False): each build at the end of its
  install, as the engine set them up before), in the recommended profile, the whole language and bare mode, under a
  deadline and with its instructions counted: what it prints, the outcome and the instruction count must be the
  same. A second pass gives each probe exactly the instructions the engine without deferred set-up counted: a first
  use charged for its set-up would run out. Prints "Lazy set-up: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.LazySetup;

type
  TProbe = record
    Name: UnicodeString;
    Source: UnicodeString;
    { needs every compatibility flag (function and var declarations, Annex B) }
    Unrestricted: Boolean;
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

  PROBES: array[0..37] of TProbe = (
    (Name: 'keys and attribute tests, then the first use';
     Source: 'const before = listing(), testsBefore = tests();' + LineEnding +
       'log(before); log(testsBefore);' + LineEnding +
       'log(typeof Temporal, typeof Intl, (1).toLocaleString("en"));' + LineEnding +
       'log(listing() === before, tests() === testsBefore);'; Unrestricted: False),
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
       'if (got !== expect) throw new Error(`declared attributes: ${got}`);'; Unrestricted: False),
    (Name: 'all descriptors of the global object and the prototypes first';
     Source: 'for (const o of [globalThis, Number.prototype, BigInt.prototype, Date.prototype, String.prototype]) {' + LineEnding +
       '  const ds = Object.getOwnPropertyDescriptors(o);' + LineEnding +
       '  log(Reflect.ownKeys(ds).map((k) => show(o, k)).join("; "));' + LineEnding +
       '}'; Unrestricted: False),
    (Name: 'typeof first';
     Source: 'log(typeof Temporal, typeof Intl, typeof Temporal.Now, Temporal[Symbol.toStringTag], Intl[Symbol.toStringTag]);' + LineEnding +
       'log(keys(Temporal)); log(keys(Intl)); log(keys(Temporal.PlainDate.prototype));'; Unrestricted: False),
    (Name: 'delete Temporal first';
     Source: 'log(delete globalThis.Temporal, typeof globalThis.Temporal, "Temporal" in globalThis, keys(globalThis).includes("Temporal"));' + LineEnding +
       'log(typeof Intl, new Intl.DateTimeFormat("en", { timeZone: "UTC" }).format(0), listing());'; Unrestricted: False),
    (Name: 'delete Intl first, then the locale methods';
     Source: 'log(delete globalThis.Intl, (1234.5).toLocaleString("de"), new Date(0).toLocaleDateString("en", { timeZone: "UTC" }));' + LineEnding +
       'log("a".localeCompare("b"), "I".toLocaleLowerCase("tr"), typeof Intl, typeof Temporal, listing());'; Unrestricted: False),
    (Name: 'delete a locale method first';
     Source: 'log(delete Number.prototype.toLocaleString, (1).toLocaleString === Object.prototype.toLocaleString);' + LineEnding +
       'log(typeof Intl, keys(Number.prototype), (1).toLocaleString());' + LineEnding +
       'log(delete Date.prototype.toLocaleString, keys(Date.prototype), new Date(0).toLocaleTimeString("en", { timeZone: "UTC" }));'; Unrestricted: False),
    (Name: 'defineProperty first';
     Source: 'Object.defineProperty(globalThis, "Temporal", { value: 1 });' + LineEnding +
       'log(show(globalThis, "Temporal"), typeof Intl, typeof Intl.DateTimeFormat.prototype.formatRange, listing());' + LineEnding +
       'Object.defineProperty(String.prototype, "localeCompare", { enumerable: true });' + LineEnding +
       'log(show(String.prototype, "localeCompare"), "a".localeCompare("b"));'; Unrestricted: False),
    (Name: 'assignment first';
     Source: 'globalThis.Temporal = 5; Intl = 6;' + LineEnding +
       'log(Temporal, Intl, show(globalThis, "Temporal"), show(globalThis, "Intl"), (1).toLocaleString("en"));' + LineEnding +
       'Number.prototype.toLocaleString = 7; log(show(Number.prototype, "toLocaleString"), listing());'; Unrestricted: False),
    (Name: 'Reflect.set and Reflect.defineProperty first';
     Source: 'const r = {}; log(Reflect.set(globalThis, "Temporal", 1, r), show(r, "Temporal"), show(globalThis, "Temporal"));' + LineEnding +
       'log(Reflect.defineProperty(globalThis, "Intl", { get() { return 2; } }), show(globalThis, "Intl"), Intl, listing());'; Unrestricted: False),
    (Name: 'a refused set through an inheriting receiver first';
     Source: 'const g = Object.preventExtensions(Object.create(globalThis));' + LineEnding +
       'try { g.Temporal = 1; log("set"); } catch (e) { log(e.name, e.message); }' + LineEnding +
       'try { (1).toLocaleString = 2; log("set"); } catch (e) { log(e.name, e.message); }' + LineEnding +
       'log(show(globalThis, "Temporal"), show(Number.prototype, "toLocaleString"), Object.hasOwn(g, "Temporal"));'; Unrestricted: False),
    (Name: 'a refused set on a primitive and a frozen receiver first';
     Source: 'try { "a".localeCompare = 1; log("set"); } catch (e) { log(e.name, e.message); }' + LineEnding +
       'const f = Object.freeze(Object.create(globalThis));' + LineEnding +
       'try { f.Temporal = 2; log("set"); } catch (e) { log(e.name, e.message); }' + LineEnding +
       'log(show(String.prototype, "localeCompare"), Object.hasOwn(f, "Temporal"));'; Unrestricted: False),
    (Name: 'Reflect.set refused first';
     Source: 'log(Reflect.set(globalThis, "Temporal", 1, Object.freeze({})), Reflect.set(Date.prototype, "toLocaleString", 2, 3));' + LineEnding +
       'log(show(globalThis, "Temporal"), show(Date.prototype, "toLocaleString"));'; Unrestricted: False),
    (Name: 'a refused set in sloppy code first';
     Source: '(1).toLocaleString = 2;' + LineEnding +
       'Object.preventExtensions(Object.create(globalThis)).Intl = 3;' + LineEnding +
       'var g = Object.freeze(Object.create(globalThis)); g.Temporal = 4;' + LineEnding +
       'log(typeof (1).toLocaleString, Object.hasOwn(g, "Temporal"), show(globalThis, "Temporal"));'; Unrestricted: True),
    (Name: 'freeze and seal first';
     Source: 'Object.freeze(Number.prototype);' + LineEnding +
       'log(Object.isFrozen(Number.prototype), show(Number.prototype, "toLocaleString"), (1).toLocaleString("en"));' + LineEnding +
       'Object.seal(globalThis); log(Object.isSealed(globalThis), show(globalThis, "Temporal"), show(globalThis, "Intl"), tests());'; Unrestricted: False),
    (Name: 'preventExtensions first';
     Source: 'Object.preventExtensions(globalThis); Object.preventExtensions(Date.prototype);' + LineEnding +
       'log(tests(), Object.isFrozen(Date.prototype), typeof Temporal, typeof Date.prototype.toTemporalInstant, listing());'; Unrestricted: False),
    (Name: 'a lexical global over one first';
     Source: 'let Temporal = 1; const Intl = 2;' + LineEnding +
       'log(Temporal, Intl, typeof globalThis.Temporal, typeof globalThis.Intl, show(globalThis, "Temporal"));'; Unrestricted: False),
    (Name: 'global function and var declarations over one first';
     Source: 'function Temporal() { return 1; }' + LineEnding +
       'var Intl;' + LineEnding +
       'log(typeof Temporal, typeof Intl, show(globalThis, "Temporal"), show(globalThis, "Intl"), listing());'; Unrestricted: True),
    (Name: 'Annex B accessor lookups first';
     Source: 'log(typeof globalThis.__lookupGetter__("Temporal"), typeof globalThis.__lookupSetter__("Intl"),' + LineEnding +
       '  typeof Number.prototype.__lookupGetter__("toLocaleString"), typeof Date.prototype.__lookupSetter__("toLocaleString"));' + LineEnding +
       'globalThis.__defineGetter__("Temporal", () => 3); log(Temporal, show(globalThis, "Temporal"));'; Unrestricted: True),
    (Name: 'a first use that throws';
     Source: 'try { Temporal.PlainDate.from("bad"); } catch (e) { log(e.name, e.message); }' + LineEnding +
       'try { new Intl.Locale(""); } catch (e) { log(e.name, e.message); }' + LineEnding +
       'try { (1).toLocaleString("x-!!"); } catch (e) { log(e.name, e.message); }' + LineEnding +
       'log(Temporal.PlainDate.from("2020-01-02").day, new Intl.Locale("de").language);'; Unrestricted: False),
    (Name: 'a locale method that throws first';
     Source: 'try { "a".localeCompare("b", "x-!!"); } catch (e) { log(e.name, e.message); }' + LineEnding +
       'try { new Date(NaN).toLocaleDateString("en", { timeZone: "Nowhere/Nothing" }); } catch (e) { log(e.name, e.message); }' + LineEnding +
       'log(typeof Intl, keys(Intl));'; Unrestricted: False),
    (Name: 'structuredClone first';
     Source: 'if (typeof structuredClone !== "function") log("no structuredClone"); else {' + LineEnding +
       'try { structuredClone(Temporal.Now.instant()); } catch (e) { log(e.name, e.message); }' + LineEnding +
       'try { structuredClone(new Intl.Collator("en")); } catch (e) { log(e.name, e.message); }' + LineEnding +
       'try { structuredClone(Temporal.PlainDate.prototype); } catch (e) { log(e.name, e.message); }' + LineEnding +
       'log(structuredClone(new Date(0)).getTime()); }' + LineEnding + 'log(typeof Temporal, typeof Intl);'; Unrestricted: False),
    (Name: 'a proxy over the global object first';
     Source: 'const p = new Proxy(globalThis, {});' + LineEnding +
       'log(typeof p.Temporal, Reflect.getOwnPropertyDescriptor(p, "Intl").writable, Object.keys(p).length, Reflect.ownKeys(p).length);'; Unrestricted: False),
    (Name: 'object spread, assign and entries first';
     Source: 'log(Object.keys({ ...globalThis }).join(), Object.entries(globalThis).length, Object.keys(Object.assign({}, Number.prototype)).length);' + LineEnding +
       'log(JSON.stringify(Object.entries(Object.getOwnPropertyDescriptors(Number.prototype)).map(([k, d]) => [k, typeof d.value, d.enumerable])));'; Unrestricted: False),
    (Name: 'Temporal first, then Intl through it';
     Source: 'const d = Temporal.PlainDate.from("2020-01-02");' + LineEnding +
       'log(keys(Temporal.PlainDate.prototype)); log(keys(Temporal.Duration.prototype));' + LineEnding +
       'log(d.toLocaleString("en"), Temporal.Duration.from("PT1H").toLocaleString("en"), new Intl.DateTimeFormat("en").format(d));'; Unrestricted: False),
    (Name: 'Intl first, then Temporal';
     Source: 'log(new Intl.DateTimeFormat("en", { timeZone: "UTC" }).format(new Date(0)), keys(Intl));' + LineEnding +
       'log(Temporal.PlainDate.from("2020-01-02").toLocaleString("en"), keys(Temporal.PlainDate.prototype));' + LineEnding +
       'log(new Intl.DurationFormat("en").format(Temporal.Duration.from("PT1H")));'; Unrestricted: False),
    (Name: 'a locale method first';
     Source: 'log((12345.678).toLocaleString("de-DE"), (10n ** 20n).toLocaleString("en"));' + LineEnding +
       'log(new Date(0).toLocaleString("en", { timeZone: "UTC" }), "Straße".toLocaleUpperCase("de"));' + LineEnding +
       'log(typeof Intl, typeof Temporal, show(globalThis, "Intl"));'; Unrestricted: False),
    (Name: 'Temporal from Date first';
     Source: 'const i = new Date(0).toTemporalInstant();' + LineEnding +
       'log(i.toString(), Object.getPrototypeOf(i) === Temporal.Instant.prototype, typeof Temporal.PlainMonthDay.compare, keys(Temporal.PlainMonthDay));'; Unrestricted: False),
    (Name: 'Temporal deleted before Intl, then the PlainMonthDay hook';
     Source: 'const T = Temporal; delete globalThis.Temporal; log(typeof Intl, typeof T.PlainMonthDay.compare, keys(T.PlainMonthDay));'; Unrestricted: False),
    (Name: 'constructors, names and lengths';
     Source: 'for (const ns of [Temporal, Intl]) for (const k of Reflect.ownKeys(ns)) {' + LineEnding +
       '  const v = ns[k]; if (typeof v === "function") log(String(k), v.name, v.length, keys(v), v.prototype === undefined ? "no prototype" : keys(v.prototype));' + LineEnding +
       '}'; Unrestricted: False),
    (Name: 'a getter of Temporal first';
     Source: 'const g = Object.getOwnPropertyDescriptor(Temporal.PlainDate.prototype, "year").get;' + LineEnding +
       'log(g.name, g.length, g.call(Temporal.PlainDate.from("2020-01-02")));'; Unrestricted: False),
    (Name: 'a ShadowRealm first';
     Source: 'if (typeof ShadowRealm === "function") {' + LineEnding +
       '  const r = new ShadowRealm();' + LineEnding +
       '  log(r.evaluate("typeof Temporal + typeof Intl + Reflect.ownKeys(globalThis).length + (1).toLocaleString(\"en\")"));' + LineEnding +
       '} else log("no ShadowRealm");' + LineEnding +
       'log(typeof Temporal, listing());'; Unrestricted: False),
    (Name: 'the host modules, first imported';
     Source: 'const SPECS = ["goccia:json5", "goccia:jsonl", "goccia:csv", "goccia:tsv", "goccia:yaml", "goccia:toml", "goccia:semver", "node:async_hooks"];' + LineEnding +
       'if (typeof console === "undefined") log("bare: no host modules");' + LineEnding +
       'else for (const s of SPECS) import(s).then((m) => console.log(s, Reflect.ownKeys(m).map(String).join(), typeof m.parse === "function" ? m.parse.name + m.parse.length : ""));'; Unrestricted: False),
    (Name: 'a host module whose first use throws';
     Source: 'if (typeof console === "undefined") log("bare: no host modules");' + LineEnding +
       'else {' + LineEnding +
       '  import("goccia:json5").then((m) => m.parse("{a:")).catch((e) => console.log(e.name, e.message, e.lineNumber, e.columnNumber));' + LineEnding +
       '  import("goccia:semver").then((m) => new m.SemVer("not a version")).catch((e) => console.log(e.name, e.message));' + LineEnding +
       '  import("goccia:csv").then((m) => m.parse(1, 2, 3)).catch((e) => console.log(e.name, e.message));' + LineEnding +
       '}'; Unrestricted: False),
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
       '}'; Unrestricted: False),
    (Name: 'first use at the deepest call by frames';
     Source: 'let seen; const s = (n) => { try { s(n + 1); } catch (e) { if (seen === undefined) seen = `${n} ${typeof Temporal} ${typeof Intl} ${typeof (1).toLocaleString}`; } return 0; };' + LineEnding +
       's(0); log(seen, Temporal.PlainDate.from("2020-01-02").day);'; Unrestricted: False),
    (Name: 'first use at the deepest call by registers';
     Source: ''; Unrestricted: False),
    (Name: 'the whole surface, walked';
     Source: 'const seen = new Set(); const lines = [];' + LineEnding +
       'const walk = (name, o, d) => { if (o === null || (typeof o !== "object" && typeof o !== "function") || seen.has(o) || d > 4) return; seen.add(o);' + LineEnding +
       '  for (const k of Reflect.ownKeys(o)) { const s = show(o, k); lines.push(`${name}.${String(k)} ${s}`); const desc = Object.getOwnPropertyDescriptor(o, k);' + LineEnding +
       '    if (desc !== undefined && "value" in desc) walk(`${name}.${String(k)}`, desc.value, d + 1); } };' + LineEnding +
       'walk("globalThis", globalThis, 0); log(lines.length); log(lines.join("\n"));'; Unrestricted: False)
  );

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
    E.TimeoutMs := 60000;
    if MaxInstructions > 0 then E.MaxInstructions := MaxInstructions else E.MeasureInstructions := True;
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
  L, Eg, Capped: TOutcome;
begin
  if P.Source = '' then Src := RegistersProbe else Src := P.Source;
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
end;

var
  I: Integer;
  Mode: TMode;
begin
  for I := Low(PROBES) to High(PROBES) do
    for Mode := Low(TMode) to High(TMode) do
      if not PROBES[I].Unrestricted or (Mode = mCompat) then CheckProbe(PROBES[I], Mode);
  if Failures > 0 then
  begin
    WriteLn(Failures, ' lazy set-up checks failed');
    Halt(1);
  end;
  WriteLn('Lazy set-up: passed');
end.
