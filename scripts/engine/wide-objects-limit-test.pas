program WideObjectsLimitTest;

{ An object with many properties stays within the memory limit as it grows (#3748).

  Its overflow slots and its shape's names, flags and hash double, and nothing looked at the limit before they did: one
  object with many names took the heap and the charged bytes up to 14 % past it. What a property makes grow is reserved
  first now, in whichever way the property is added, so the script gets a RangeError, and the object is as it was. What
  only changes an object's shape, such as another prototype, makes no second copy of its names. What many small objects
  make grow, the transitions of the shape they start with, grows only while it fits (#4161).

  Each program adds properties until the limit refuses one, or makes an object at once from something as wide. look(),
  a function of the host's, notes after each property how far the heap and the charged bytes are past the limit, and
  GCLimitHook notes what a collection left past it. Both may be what the nursery's floor lets through
  (promoted-cells-limit-test.pas), and no more. Which of an object's parts doubles last before the limit depends on the
  limit, so each runs under many.

  Once it has let go of what it made, the program makes an array of a quarter of the limit: what an object that was
  refused leaves behind, the names of its properties above all, must leave room for the script to go on. }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Math,
  SysUtils,
  Goccia.Capabilities,
  Goccia.Core,
  Goccia.Embed;

type
  TProgram = record
    Name, Setup, Step: UnicodeString;
    { the script lets go of this, and has the quarter of the limit then. Names stay for as long as the engine does, so
      a program that makes most of its heap of them does not ask }
    Drop: UnicodeString;
    { limits a third as far apart, and three times as many }
    Finer: Boolean;
  end;

const
  FIRST_LIMIT = 12 * 1024 * 1024;
  { no multiple of a page or of the nursery }
  LIMIT_STEP = 1933 * 1024;
  LEAST_LIMITS = 10;
  { a cell takes less than twice its size in old space }
  MOST_PAST = 2 * NURSERY_MIN_ROOM;
  { an object with 64 properties and more, read once: what is made from it is as wide }
  WIDE = 'let wide = {}; for (let i = 0; i < 40000; i++) wide["w" + i] = i; ';
  PROGRAMS: array[0..26] of TProgram = (
    (Name: 'names added by assignment'; Setup: 'let o = {};'; Step: 'o["k" + n] = n;'; Drop: ''),
    (Name: 'the same few names on object after object'; Setup: WIDE + 'const names = Object.keys(wide); let all = [], o;';
     Step: 'if (n % 40000 === 0) all.push(o = {}); o[names[n % 40000]] = n;'; Drop: 'all = o = wide = null;'),
    (Name: 'names added by Object.defineProperty'; Setup: 'let o = {};';
     Step: 'Object.defineProperty(o, "k" + n, { value: n, enumerable: true });'; Drop: ''),
    (Name: 'an accessor at each index of an array'; Setup: 'let o = []; const get = () => 1;';
     Step: 'Object.defineProperty(o, n, { get, configurable: true });'; Drop: ''),
    (Name: 'an index far from the last, each time'; Setup: 'let o = [1];'; Step: 'o[100000 + n * 5000] = n;'; Drop: ''),
    (Name: 'a field of class after class on one object';
     Setup: 'let o = {}; class Same { constructor() { return o; } }';
     Step: 'const k = "k" + n; new (class extends Same { [k] = n; })();'; Drop: ''),
    (Name: 'the private fields of class after class on one object';
     Setup: 'let o = {}; class Same { constructor() { return o; } }';
     Step: 'new (class extends Same { %fields })();'; Drop: ''),
    (Name: 'a symbol after symbol'; Setup: 'let all = [];'; Step: 'all.push(Symbol("s" + n));'; Drop: ''),
    (Name: 'object after object with one name of its own'; Setup: 'let all = [];'; Step: 'all.push({ ["k" + n]: n });'; Drop: '';
     { the list of transitions and their hash grow one after the other, and each growth went too far past the limit in a
       range of its own: 650 KB and 780 KB wide, with a gap between them. Where the ranges are depends on what the
       engine's own set-up charges, so the limits are less than the wider one apart }
     Finer: True),
    (Name: 'spread into object after object'; Setup: WIDE + 'let all = [];'; Step: 'all.push({ ...wide, n });';
     Drop: 'all = wide = null;'),
    (Name: 'the rest of a pattern'; Setup: WIDE + 'let all = [];'; Step: 'const { w1, ...rest } = wide; all.push(rest);';
     Drop: 'all = wide = null;'),
    (Name: 'Object.assign'; Setup: WIDE + 'let all = [];'; Step: 'all.push(Object.assign({}, wide));';
     Drop: 'all = wide = null;'),
    (Name: 'Object.fromEntries'; Setup: WIDE + 'const pairs = Object.entries(wide); let all = [];';
     Step: 'all.push(Object.fromEntries(pairs));'; Drop: 'all = wide = null; pairs.length = 0;'),
    (Name: 'JSON.parse'; Setup: WIDE + 'const text = JSON.stringify(wide); let all = [];'; Step: 'all.push(JSON.parse(text));';
     Drop: 'all = wide = null;'),
    (Name: 'Object.groupBy'; Setup: WIDE + 'const names = Object.keys(wide); let all = [];';
     Step: 'all.push(Object.groupBy(names, (k) => k));'; Drop: 'all = wide = null; names.length = 0;'),
    (Name: 'Object.getOwnPropertyDescriptors'; Setup: WIDE + 'let all = [];';
     Step: 'all.push(Object.getOwnPropertyDescriptors(wide));'; Drop: 'all = wide = null;'),
    { refused before its names are made, which would stay }
    (Name: 'an arguments object with an accessor';
     Setup: 'let values = new Array(Math.floor(limit / 60)).fill(0), all = []; ' +
       'function made() { return Object.defineProperty(arguments, 0, { get() { return 1; } }); }';
     Step: 'all.push(made(...values));'; Drop: 'all = values = null;'),
    (Name: 'an arguments object whose length is deleted';
     Setup: 'let values = new Array(Math.floor(limit / 300)).fill(0), all = []; ' +
       'function made() { delete arguments.length; return arguments; }';
     Step: 'all.push(made(...values));'; Drop: 'all = values = null;'),
    (Name: 'an arguments object with many names, its length deleted'; Setup: WIDE + 'let all = []; ' +
       'function made() { Object.assign(arguments, wide); delete arguments.length; return arguments; }';
     Step: 'all.push(made());'; Drop: 'all = wide = null;'),
    (Name: 'Symbol.for'; Setup: ''; Step: 'Symbol.for("s" + n);'; Drop: ''),
    (Name: 'another prototype, again and again'; Setup: 'let o = {}; const a = {}, b = {};';
     Step: 'o["k" + n] = n; if (n % 5000 === 0) Object.setPrototypeOf(o, n % 10000 === 0 ? a : b);'; Drop: ''),
    (Name: 'another prototype, in a literal'; Setup: WIDE + 'let all = []; const a = {};';
     Step: 'all.push({ ...wide, __proto__: a });'; Drop: 'all = wide = null;'),
    (Name: 'another attribute, again and again'; Setup: 'let o = {};';
     Step: 'o["k" + n] = n; if (n % 5000 === 0) Object.defineProperty(o, "k" + n, { enumerable: false });'; Drop: ''),
    (Name: 'object after object not extensible'; Setup: WIDE + 'let all = [];';
     Step: 'all.push(Object.preventExtensions({ ...wide }));'; Drop: 'all = wide = null;'),
    (Name: 'a function''s prototype, read after many names'; Setup: WIDE + 'let all = [];';
     Step: 'const f = Object.assign(function () {}, wide); f.prototype.x = 1; all.push(f);'; Drop: 'all = wide = null;'),
    (Name: 'a value of an FFI array type'; Setup: 'const type = FFI.array("u8", 8000); let all = [];';
     Step: 'all.push(type.create());'; Drop: 'all = null;'),
    (Name: 'FFI array type after type'; Setup: 'let all = [];'; Step: 'all.push(FFI.array("u8", 20000));'; Drop: '')
  );

var
  VMLimitHook: procedure = nil;
  { the most bytes over the limit in this run }
  Past: Int64;

procedure Look;
begin
  Past := Max(Past, HeapUsedBytes + HeapChargedExternalBytes - HeapCeiling);
end;

procedure NoteLimit;
begin
  Look;
  VMLimitHook;
end;

procedure LookFromScript(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var AResult: TGocciaHandle);
begin
  Look;
end;

{ a class body of many private fields: names of one text, each a key of its own, share a hash and are searched in turn }
function PrivateFields: UnicodeString;
var I: Integer;
begin
  Result := '';
  for I := 0 to 499 do Result := Result + '#k' + IntToStr(I) + ' = n; ';
end;

function RunUnder(const P: TProgram; Limit: Int64): UnicodeString;
var Engine: TGocciaEngine; R: TGocciaRunResult; F: TGocciaHandle; Goes, ErrorText: UnicodeString;
begin
  Past := Low(Int64);
  Goes := '';
  if P.Drop <> '' then
    Goes := ' const kept = n; ' + P.Drop + ' try { new ArrayBuffer(limit / 4); } catch (e) { ended = "no room after " + kept; }';
  Engine := TGocciaEngine.Create;
  try
    { (not restricted: for, function and arguments) }
    Engine.Profile := Default(TLangProfile);
    Engine.SourceKind := gskScript;
    Engine.ResultForm := grfString;
    Engine.MaxMemory := Limit;
    Engine.Capabilities := TGocciaCapabilities.None.Allow(gcFFI);
    if not Engine.PrepareHost(ErrorText) then Exit('no host: ' + ErrorText);
    F := Engine.Values.NewFunction('look', 0, LookFromScript, nil);
    Engine.Values.DefineGlobal('look', F);
    Engine.Values.Release(F);
    VMLimitHook := GCLimitHook;
    GCLimitHook := NoteLimit;
    try
      R := Engine.Run('/wide-objects.js', 'const limit = ' + IntToStr(Limit) + '; let n = 0, ended = ""; ' + P.Setup +
        ' try { for (;;) { ' + StringReplace(P.Step, '%fields', PrivateFields, []) + ' look(); n++; } } catch (e) { const told = { refusedWith: e.name }; ' +
        'ended = told.refusedWith; }' + Goes + ' ended;');
    finally
      GCLimitHook := VMLimitHook;
    end;
    Result := '';
    if not R.Ok or (R.ResultText <> 'RangeError') then Result := 'ended with ' + R.ResultText + R.ErrorMessage
    else if Past > MOST_PAST then Result := IntToStr(Past) + ' bytes past the limit';
  finally
    Engine.Free;
  end;
end;

var
  I, J, Failed, Here, Limits: Integer;
  Most, Limit, LimitStep: Int64;
  Failure, First: UnicodeString;
begin
  Failed := 0;
  for I := 0 to High(PROGRAMS) do
  begin
    Most := Low(Int64);
    First := '';
    Here := 0;
    Limits := LEAST_LIMITS;
    LimitStep := LIMIT_STEP;
    if PROGRAMS[I].Finer then
    begin
      Limits := Limits * 3;
      LimitStep := LimitStep div 3;
    end;
    for J := 0 to Limits - 1 do
    begin
      Limit := FIRST_LIMIT + Int64(J) * LimitStep;
      Failure := RunUnder(PROGRAMS[I], Limit);
      Most := Max(Most, Past);
      if Failure = '' then Continue;
      Inc(Here);
      if First = '' then First := ', the first at ' + IntToStr(Limit) + ': ' + Failure;
    end;
    Inc(Failed, Here);
    if Here > 0 then WriteLn(ErrOutput, 'FAIL ', PROGRAMS[I].Name, ' at ', Here, ' of ', LIMITS, ' limits', First);
    if Most = Low(Int64) then WriteLn('     ', PROGRAMS[I].Name, ': refused before anything was made')
    else WriteLn('     ', PROGRAMS[I].Name, ': at most ', Most, ' bytes past the limit');
    Flush(Output);
  end;
  if Failed > 0 then
  begin
    WriteLn(ErrOutput, Failed, ' runs failed');
    Halt(1);
  end;
  WriteLn('ok   ', Length(PROGRAMS), ' programs under ', LEAST_LIMITS, ' memory limits or more, none past one by more than ',
    MOST_PAST, ' bytes');
end.
