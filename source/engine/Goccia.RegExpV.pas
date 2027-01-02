unit Goccia.RegExpV;
{ RegExp objects: patterns compile with Goccia's RegExp compiler (Goccia.RegExp.Compiler) and run on the engine's matcher
  (Goccia.Regex), which reads the engine's strings in place. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}
{$Q-}{$R-}

interface

uses
  SysUtils, Math, Generics.Collections, Goccia.Core, Goccia.VM;

procedure InitRegExp;
{ the spec layer in prelude/regexp.js: after every other built-in }
procedure InitRegExpPrelude;
function CreateRegExp(Pattern: PStr; FlagsMask: Integer; var Res: TValue): Boolean;
{ the thread's compiled patterns and legacy match state, freed when its engine ends (EngineDone): a host that runs
  each file on a thread of its own would otherwise leave them behind with every thread }
procedure RegExpDone;

{ RegExp.$1-$9, input, lastMatch and the others of every realm left as they are while work the engine does inside a
  run, which a script must not see, makes matches of its own: a deferred build (Goccia.LazySetup). Each mute is undone
  by one unmute, in the same frame; nested pairs count }
procedure RegExpLegacyMute;
procedure RegExpLegacyUnmute;
{ the running realm's legacy state as before any match: a host's install leaves none of its own behind }
procedure RegExpLegacyReset;
{ internalExec(re, s): RegExpBuiltinExec, as RegExp.prototype.exec runs it, with no change to RegExp.$1, input,
  lastMatch or the others. The preludes' own matches (Headers' validation, atob, the JSON5 and JSONL parsers, Intl's
  number strings) run on it: a built-in's call leaves the script's last match as the script left it (#2649) }
function RegExpInternalExec(Args: PValue; Argc: Integer; var Res: TValue): Boolean;

implementation

uses
  Goccia.NativeArguments, Goccia.RegExp.&Program, Goccia.RegExp.Compiler, Goccia.RegExp.Engine, Goccia.Regex, Goccia.Instructions,
  Goccia.Snapshot, Goccia.ThreadCleanupRegistry, Goccia.Error.Messages, Goccia.EngineFault, Goccia.NativeLimits,
  Goccia.ThreadState, Goccia.StringHash;

{$I Goccia.RegExpPrelude.inc}

type
  PExceptClass = ^ExceptClass;
  PCompiled = ^TCompiled;
  TCompiled = record
    { first: the last major collection that found a RegExp using it (Goccia.Core's ScanCell sets it, okRegExp) }
    LiveMajor: Integer;
    { native code using it with no RegExp to keep it (a string pattern's search, a RegExp being made) }
    Pins: Integer;
    Charge: THeapExternalCharge;
    Key, Pattern, Flags: UnicodeString;
    Global, Sticky, IgnoreCase, Multiline, Unicode, DotAll, HasIndices: Boolean;
    M: TRegexMatcher;   { one per compiled pattern: a match leaves its captures here until the next one }
  end;

threadvar
  Compiled: TDictionary<UnicodeString, PCompiled>;
  RegExpProto, StrReplaceOrig, StrSplitOrig, StrReplaceAllOrig, Scratch: TValue;
  AtomLastIndex, AtomIndex, AtomInput, AtomGroups: PStr;
  RegExpShape: PShape;    { a RegExp object's shape while lastIndex is its only own property: it is slot 0 }
  MatchShape: PShape;     { an exec() result's shape with index, input and groups, once one has been built }

procedure FreeCompiled(C: PCompiled);
begin
  C^.M.Free;
  C^.Charge.Clear;
  Dispose(C);
end;

{ after a major collection, which set LiveMajor in the pattern of every RegExp it found alive: frees the patterns no
  RegExp uses, with their charges, unless native code is using one (Pins). A refusal runs a major collection before it
  gives up, so a pattern nothing uses does not hold the memory limit (it allocates nothing on the heap) }
procedure RegExpFinalizeHook;
var Unused: array of PCompiled; C: PCompiled; N, I, Major: Integer;
begin
  if GCInMinor or (Compiled = nil) then Exit;
  Major := GCMajorCount;
  N := 0;
  try
    SetLength(Unused, Compiled.Count);
    for C in Compiled.Values do
      if (C^.LiveMajor <> Major) and (C^.Pins = 0) then
      begin
        Unused[N] := C;
        Inc(N);
      end;
  except
    { without memory for the list, or to walk the patterns, they stay until a later collection }
    on EOutOfMemory do Exit;
  end;
  for I := 0 to N - 1 do
  begin
    Compiled.Remove(Unused[I]^.Key);
    FreeCompiled(Unused[I]);
  end;
end;

{ the compiled pattern (cached), or False with the SyntaxError's message in Msg and the exception's class in Refusal^ }
function TryCompile(const Pattern, Flags: UnicodeString; var C: PCompiled; var Msg: UnicodeString;
  Step: TRegExpCompileStep = nil; Refusal: PExceptClass = nil): Boolean;
var Key: UnicodeString; Entry: PCompiled; Prog: TRegExpProgram; TextBytes: Int64;
begin
  TextBytes := (Int64(Length(Flags)) + Length(Pattern)) * SizeOf(WideChar);
  CheckRegExpWorkspace(TextBytes + SizeOf(WideChar));
  Key := Flags + '/' + Pattern;
  if Compiled.TryGetValue(Key, C) then Exit(True);
  New(Entry);
  Entry^.M := nil;
  Entry^.Charge := Default(THeapExternalCharge);
  Entry^.LiveMajor := 0;
  Entry^.Pins := 0;
  try
    { The cache owns both the lookup key and the separately stored pattern and flags. }
    if not Entry^.Charge.TryGrow(SizeOf(TCompiled) + TextBytes * 2 + SizeOf(WideChar)) then
      raise EHeapExternalMemoryLimit.Create(SErrorMemoryLimitExceeded);
    try
      ValidateRegExpFlags(Flags);
      Prog := CompileRegExp(Pattern, Flags, @CheckRegExpWorkspace, Step);
    except
      on E: EHeapExternalMemoryLimit do raise;
      { the step's stop is not the pattern's error }
      on E: ECompileStopped do raise;
      on E: ENativeWorkStopped do raise;
      on E: Exception do
      begin
        if IsEngineFault(E) then raise;
        { nor is a lack of memory: the pattern compiles once there is some }
        if E is EOutOfMemory then raise;
        { a limit is told apart by its kind (Goccia.RegExp.Compiler), not its message }
        if Refusal <> nil then Refusal^ := ExceptClass(E.ClassType);
        Msg := 'Invalid regular expression: /' + Pattern + '/' + Flags + ': ' + UnicodeString(E.Message);
        Exit(False);
      end;
    end;
    if not Entry^.Charge.TryGrow(RegExpProgramBytes(Prog)) then
      raise EHeapExternalMemoryLimit.Create(SErrorMemoryLimitExceeded);
    Entry^.Key := Key;
    Entry^.Pattern := Pattern;
    Entry^.Flags := Flags;
    Entry^.Global := Pos('g', Flags) > 0;
    Entry^.Sticky := Pos('y', Flags) > 0;
    Entry^.IgnoreCase := Pos('i', Flags) > 0;
    Entry^.Multiline := Pos('m', Flags) > 0;
    Entry^.Unicode := (Pos('u', Flags) > 0) or (Pos('v', Flags) > 0);
    Entry^.DotAll := Pos('s', Flags) > 0;
    Entry^.HasIndices := Pos('d', Flags) > 0;
    Entry^.M := TRegexMatcher.Create(Prog, Pattern);
    { The matcher owns its code and outer class table. Only their nested data are still shared. }
    Entry^.Charge.Release(Int64(Length(Prog.Code)) * SizeOf(UInt32) +
      Int64(Length(Prog.CharClasses)) * SizeOf(TRegExpCharClass));
    { until a RegExp uses it, a major collection may free it once the caller is done with it }
    Compiled.Add(Key, Entry);
    C := Entry;
    Entry := nil;
    Result := True;
  finally
    if Entry <> nil then FreeCompiled(Entry);
  end;
end;

{ a pattern compiled while a script runs: the run's limits looked at as it goes, charging no instruction units, as for
  any built-in that reads a whole string }
function GetCompiled(const Pattern, Flags: UnicodeString; var C: PCompiled): Boolean;
var Msg: UnicodeString;
begin
  try
    Result := TryCompile(Pattern, Flags, C, Msg, @CheckNativeLimits);
  except
    on EHeapExternalMemoryLimit do Exit(ThrowMemoryLimit);
    on ENativeWorkStopped do Exit(False);
  end;
  if not Result then ThrowError('SyntaxError', Msg);
end;

{ RegExpAlloc: an object with the RegExp slots (Native nil until RegExpInitialize) and its lastIndex }
const
  ofLegacyOff = 32;   { a RegExp made with a new.target other than %RegExp%: no legacy static properties }

function AllocRegExp(Proto: TValue; Legacy: Boolean = True): TValue;
var O: PObj;
begin
  O := NewObject(RootShapeFor(Proto), 2, okRegExp);
  O^.Native := nil;
  O^.Pad := CurRealm;   { [[Realm]] (the legacy RegExp features: compile is per realm) }
  if not Legacy then O^.OFlags := O^.OFlags or ofLegacyOff;
  AddProperty(O, AtomLastIndex, VUndefined, pfWritable);
  if Proto = RegExpProto then RegExpShape := O^.Shape;
  Result := MkPtr(O);
end;

{ 13.2.7.2 a literal's early errors: the pattern compiled now (and cached), or the error message. LimitIsError and
  Transient: see Goccia.VM's RegExpValidateHook }
function ValidateLiteral(const Pattern, Flags: UnicodeString; LimitIsError: Boolean;
  out Transient: Boolean): UnicodeString;
var C: PCompiled; Canon, Shown: UnicodeString; Refusal: ExceptClass;
begin
  Result := '';
  Transient := False;
  Refusal := nil;
  { the literal is created with its flags in the order dgimsuvy (opRegExp keeps them as a bitmask), so it is compiled
    and cached under that string; flags that are not each one of dgimsuvy once keep their own order, for the error }
  Canon := DecodeRegExpFlags(EncodeRegExpFlags(Flags));
  if Length(Canon) <> Length(Flags) then Canon := Flags;
  { a literal is compiled as its script is: the run's limits looked at as it goes (Goccia.NativeLimits) }
  try
    if TryCompile(Pattern, Canon, C, Result, @CheckCompileLimitsNow, @Refusal) then Exit('');
  except
    on EHeapExternalMemoryLimit do
    begin
      if LimitIsError then raise;
      Exit('');
    end;
  end;
  Transient := Refusal.InheritsFrom(ERegExpStackLimit);
  { the message names the flags as the source wrote them (an error deferred to evaluation, below, names them in
    the order dgimsuvy: opRegExp keeps only which flags are set) }
  Shown := 'Invalid regular expression: /' + Pattern + '/';
  if (Canon <> Flags) and (Copy(Result, 1, Length(Shown) + Length(Canon)) = Shown + Canon) then
    Result := Shown + Flags + Copy(Result, Length(Shown) + Length(Canon) + 1, MaxInt);
  { a repetition count Goccia's RegExp compiler cannot copy is not a syntax error of the literal: it throws when the
    literal is evaluated }
  if Refusal.InheritsFrom(ERegExpQuantifierLimit) or
     (not LimitIsError and Refusal.InheritsFrom(ERegExpLimit)) then Result := '';
end;

{ a RegExp object with C: C is pinned while the object is made, as no RegExp uses it until then }
function NewRegExpObject(C: PCompiled; var Res: TValue): Boolean;
begin
  Inc(C^.Pins);
  Res := AllocRegExp(RegExpProto);
  Dec(C^.Pins);
  ObjOf(Res)^.Native := C;
  ObjOf(Res)^.Slots[0] := MkInt(0);
  Result := True;
end;

function CreateRegExp(Pattern: PStr; FlagsMask: Integer; var Res: TValue): Boolean;
var C: PCompiled;
begin
  if not GetCompiled(StrToUnicode(Pattern), DecodeRegExpFlags(FlagsMask), C) then Exit(False);
  Result := NewRegExpObject(C, Res);
end;

{ an initialized RegExp: [[RegExpMatcher]] set }
function IsRegExpV(V: TValue): Boolean; inline;
begin
  Result := IsObject(V) and (ObjOf(V)^.OKind = okRegExp) and (ObjOf(V)^.Native <> nil);
end;

function CompiledOf(V: TValue): PCompiled; inline;
begin
  Result := PCompiled(ObjOf(V)^.Native);
end;

{ ---- the legacy static properties (RegExp.$1-$9, input, lastMatch, lastParen, leftContext, rightContext) ---- }

type
  { on the heap, behind one threadvar pointer (FPC 3.3.1 native TLS: no constant offsets into a threadvar) }
  PLegacy = ^TLegacy;
  TLegacy = record
    MatchStr: TValue;   { the subject of the last match; undefined before any }
    InputStr: TValue;   { [[RegExpInput]]: the subject, or what was assigned to RegExp.input }
    Pos: array[0..21] of Integer;   { the match, $1-$9 and the last group as start/end pairs (-1: none) }
    State: Integer;     { 0 nothing matched yet, 1 valid, 2 invalidated by a RegExp without legacy features }
    N: Integer;         { the capture count: Pos holds groups 0..min(N, 9), and the last one at 20 when N > 9 }
    Mute: Integer;      { above 0 while RegExpLegacyMute holds: a match records nothing }
  end;

threadvar
  RegExpCtorV: TValue;
  Legacy: PLegacy;
  { every realm's Legacy record (a realm's own is in its saved pointers while another runs): freed together when
    the engine ends }
  LegacyAll: array of PLegacy;

procedure FreeAllLegacy;
var I: Integer;
begin
  for I := 0 to High(LegacyAll) do Dispose(LegacyAll[I]);
  LegacyAll := nil;
  Legacy := nil;
end;

{ every realm made so far: a build runs no script code, so no realm is made between a mute and its unmute }
procedure RegExpLegacyMute;
var I: Integer;
begin
  for I := 0 to High(LegacyAll) do Inc(LegacyAll[I]^.Mute);
end;

procedure RegExpLegacyUnmute;
var I: Integer;
begin
  for I := 0 to High(LegacyAll) do Dec(LegacyAll[I]^.Mute);
end;

procedure RegExpLegacyReset;
begin
  if Legacy = nil then Exit;
  Legacy^.State := 0;
  Legacy^.N := 0;
  Legacy^.MatchStr := VUndefined;
  Legacy^.InputStr := VUndefined;
end;

{ a match that failed: the run's abort when a spent deadline interrupted it, else the matcher's limit as an
  Error (ADR 0128: the step and backtrack limits are the engine's, not the pattern's) }
function MatchFailed(Sc: TRegexMatcher): Boolean;
begin
  if Sc.Interrupted then Exit(AbortInterrupted);
  { out of native stack: the RangeError a too-deep recursion is }
  if Sc.StackExhausted then Exit(ThrowError('RangeError', 'Maximum call stack size exceeded'));
  if Sc.MemoryExhausted then Exit(ThrowMemoryLimit);
  Result := ThrowError('Error', Sc.ErrorMessage);
end;

{ ExecMatch's retries: the match stopped because its storage could not grow without a collection. This collects for
  what it asked, with Re and S rooted and read back (a collection moves what was in the nursery) and C pinned, and
  matches again. Each retry gets further than the last; a refusal the collection made no room for leaves the matcher
  Failed with MemoryExhausted, for MatchFailed }
function ExecMatchAfterCollecting(C: PCompiled; var Re: TValue; var S: PStr; Start: Integer;
  RequireStart, BeforeEnd: Boolean): Boolean;
var Sc: TRegexMatcher; Wanted: Int64; Room: Boolean;
begin
  Sc := C^.M;
  Result := False;
  Wanted := 0;
  while Sc.GrowthRefused and (Sc.GrowthWanted > Wanted) do
  begin
    Wanted := Sc.GrowthWanted;
    Inc(C^.Pins);
    PushRoot(Re);
    PushRoot(MkPtr(S));
    Room := HeapReserve(Wanted);
    S := StrOf(RootAt(TempTop - 1));
    Re := RootAt(TempTop - 2);
    PopRoots(2);
    Dec(C^.Pins);
    if not Room then Exit(False);
    Result := Sc.Exec(StrChars(S), S^.Len, Start, RequireStart, BeforeEnd);
  end;
end;

{ C's matcher on S from Start. A match reads S in place, so it cannot collect: when its storage cannot grow without a
  collection (GrowthRefused), ExecMatchAfterCollecting collects and matches again }
function ExecMatch(C: PCompiled; var Re: TValue; var S: PStr; Start: Integer; RequireStart: Boolean;
  BeforeEnd: Boolean = False): Boolean; inline;
begin
  Result := C^.M.Exec(StrChars(S), S^.Len, Start, RequireStart, BeforeEnd);
  if C^.M.GrowthRefused then Result := ExecMatchAfterCollecting(C, Re, S, Start, RequireStart, BeforeEnd);
end;

{ UpdateLegacyRegExpStaticProperties / InvalidateLegacyRegExpStaticProperties after a successful match }
procedure RecordLegacy(Re: TValue; Sc: TRegexMatcher; S: PStr);
var I, St, En, N, M: Integer; L: PLegacy;
begin
  L := Legacy;
  if L^.Mute > 0 then Exit;
  if (ObjOf(Re)^.OFlags and ofLegacyOff) <> 0 then
  begin
    L^.State := 2;
    L^.MatchStr := VUndefined;
    L^.InputStr := VUndefined;
    Exit;
  end;
  L^.State := 1;
  L^.MatchStr := MkPtr(S);
  L^.InputStr := MkPtr(S);
  N := Sc.CaptureCount;
  L^.N := N;
  if N > 9 then M := 9 else M := N;
  for I := 0 to M do
  begin
    if not Sc.TryGetGroup(I, St, En) then begin St := -1; En := -1; end;
    L^.Pos[I * 2] := St;
    L^.Pos[I * 2 + 1] := En;
  end;
  if N > 9 then
  begin
    if not Sc.TryGetGroup(N, St, En) then begin St := -1; En := -1; end;
    L^.Pos[20] := St;
    L^.Pos[21] := En;
  end;
end;

{ the getters, by NativeData: 0 input, 1 lastMatch, 2 lastParen, 3 leftContext, 4 rightContext, 5-13 $1-$9 }
function Legacy_Get(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var K, St, En: Integer; S: PStr;
begin
  if Args[0] <> RegExpCtorV then Exit(ThrowTypeError('RegExp legacy static property read through a receiver other than RegExp'));
  if Legacy^.State = 2 then Exit(ThrowTypeError('RegExp legacy static properties are not available after a subclass match'));
  K := NativeData;
  if K = 0 then
  begin
    if IsString(Legacy^.InputStr) then Res := Legacy^.InputStr else Res := MkPtr(AtomOf(''));
    Exit(True);
  end;
  if Legacy^.State = 0 then begin Res := MkPtr(AtomOf('')); Exit(True); end;
  S := StrOf(Legacy^.MatchStr);
  case K of
    1: begin St := Legacy^.Pos[0]; En := Legacy^.Pos[1]; end;
    2:
      if Legacy^.N = 0 then begin St := 0; En := 0; end
      else if Legacy^.N > 9 then begin St := Legacy^.Pos[20]; En := Legacy^.Pos[21]; end
      else begin St := Legacy^.Pos[Legacy^.N * 2]; En := Legacy^.Pos[Legacy^.N * 2 + 1]; end;
    3: begin St := 0; En := Legacy^.Pos[0]; end;
    4: begin St := Legacy^.Pos[1]; En := S^.Len; end;
  else
    if K - 4 > Legacy^.N then St := -1
    else begin St := Legacy^.Pos[(K - 4) * 2]; En := Legacy^.Pos[(K - 4) * 2 + 1]; end;
  end;
  if St < 0 then begin Res := MkPtr(AtomOf('')); Exit(True); end;
  Result := SubStringValue(S, St, En - St, Res);
end;

{ set RegExp.input / RegExp.$_ }
function Legacy_SetInput(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var V: TValue;
begin
  if Args[0] <> RegExpCtorV then Exit(ThrowTypeError('RegExp.input set through a receiver other than RegExp'));
  if not ToStringV(Arg(Args, Argc, 1), V) then Exit(False);
  Legacy^.InputStr := V;
  Res := VUndefined;
  Result := True;
end;

{ ---- the unmodified-RegExp check of the native fast paths ---- }

const
  IntactCount = 16;

threadvar
  IntactKeys: array of PStr;
  IntactSlots: array of Integer;
  IntactShape: PShape;
  IntactVersion: Cardinal;
  IntactOrig: TValue;   { array: the original value of each key's slot on RegExp.prototype }
  SpeciesOrig: TValue;  { the RegExp constructor's original @@species accessor }
  JSFns: TValue;   { the prelude's functions, by JSF_* index }

const
  JSF_Construct = 0; JSF_Test = 1; JSF_Match = 2; JSF_MatchAll = 3; JSF_Replace = 4; JSF_ReplaceAll = 5;
  JSF_Search = 6; JSF_Split = 7; JSF_Exec = 8;
  JSFCount = 9;

{ RegExp.prototype still holds the original value of every slot in Mask (bit I: IntactKeys[I]) }
function ProtoIntact(Mask: Cardinal): Boolean;
var P: PObj; I: Integer; E: PValueArray;
begin
  if not IsObject(IntactOrig) then Exit(False);
  P := ObjOf(RegExpProto);
  if (P^.Shape <> IntactShape) or (P^.Shape^.Version <> IntactVersion) then
  begin
    IntactShape := P^.Shape;
    IntactVersion := P^.Shape^.Version;
    for I := 0 to IntactCount - 1 do IntactSlots[I] := ShapeLookup(P^.Shape, IntactKeys[I]);
  end;
  E := ObjOf(IntactOrig)^.Elements;
  I := 0;
  while Mask <> 0 do
  begin
    if (Mask and 1) <> 0 then
      if (IntactSlots[I] < 0) or (GetSlot(P, IntactSlots[I]) <> E^.Data[I]) then Exit(False);
    Mask := Mask shr 1;
    Inc(I);
  end;
  Result := True;
end;

const
  { the slots each operation's spec steps read: exec, the flags getter and the flag getters it reads, the
    Symbol method that String.prototype dispatches to, constructor (SpeciesConstructor) }
  MK_Exec = 1; MK_Flags = $3FE; MK_Match = 1 shl 10; MK_Replace = 1 shl 12; MK_Search = 1 shl 13;
  MK_MatchAll = 1 shl 11; MK_Split = 1 shl 14; MK_Ctor = 1 shl 15;
  MaskExec = MK_Exec;
  MaskTest = MK_Exec;
  MaskMatch = MK_Exec or MK_Flags or MK_Match;
  MaskSearch = MK_Exec or MK_Search;
  MaskReplace = MK_Exec or MK_Flags or MK_Replace;
  MaskReplaceAll = MK_Exec or MK_Flags or MK_Match or MK_Replace;
  { the splitter's constructor asks IsRegExp, which reads @@match }
  MaskSplit = MK_Exec or MK_Flags or MK_Match or MK_Split or MK_Ctor;
  { String.prototype.matchAll and RegExp.prototype[@@matchAll] up to the iterator: IsRegExp (@@match), the flags,
    GetMethod(@@matchAll), SpeciesConstructor (constructor) and the RegExp constructor's IsRegExp; the iterator's
    next reads exec, and checks it on every step }
  MaskMatchAll = MK_Flags or MK_Match or MK_MatchAll or MK_Ctor;

{ R is an unmodified RegExp: its own lastIndex an integer, its prototype RegExp.prototype as built }
function FastRe(R: TValue; Mask: Cardinal): Boolean; inline;
begin
  Result := IsRegExpV(R) and (ObjOf(R)^.Shape = RegExpShape) and IsInt(ObjOf(R)^.Slots[0]) and ProtoIntact(Mask);
end;

function SpeciesIntact: Boolean;
var S: Integer;
begin
  S := ShapeLookup(ObjOf(RegExpCtorV)^.Shape, SymKey(SymSpecies));
  Result := (S >= 0) and (GetSlot(ObjOf(RegExpCtorV), S) = SpeciesOrig);
end;

function CallJS(Idx: Integer; This: TValue; Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Result := CallValue(ObjOf(JSFns)^.Elements^.Data[Idx], This, Args, Argc, Res);
end;

{ ---- RegExpBuiltinExec ---- }

{ ToLength(Get(R, "lastIndex")) }
function GetLastIndex(Re: TValue; var Idx: Int64): Boolean;
var V: TValue; D: Double;
begin
  if (ObjOf(Re)^.Shape = RegExpShape) and IsInt(ObjOf(Re)^.Slots[0]) then
  begin
    Idx := IntOf(ObjOf(Re)^.Slots[0]);
    if Idx < 0 then Idx := 0;
    Exit(True);
  end;
  if not GetV(Re, AtomLastIndex, V) then Exit(False);
  if not ToNumberV(V, D) then Exit(False);
  if IsNaN(D) or (D <= 0) then Idx := 0 else if D > 9007199254740991.0 then Idx := 9007199254740991 else Idx := Trunc(D);
  Result := True;
end;

{ Set(R, "lastIndex", I, true): R is a RegExp, whose lastIndex is a non-configurable own data property }
function SetLastIndex(Re: TValue; I: Int64): Boolean; inline;
begin
  if ObjOf(Re)^.Shape = RegExpShape then
  begin
    ObjOf(Re)^.Slots[0] := MkNumber(I);
    Exit(True);
  end;
  Result := SetVT(Re, AtomLastIndex, MkNumber(I));
end;

{ the [start, end] pair array of capture I, or undefined }
function IndexPair(Sc: TRegexMatcher; I: Integer): TValue;
var A: PObj; St, En: Integer;
begin
  if not Sc.TryGetGroup(I, St, En) then Exit(VUndefined);
  A := NewArray(2, 2);
  A^.Elements^.Data[0] := MkInt(St);
  A^.Elements^.Data[1] := MkInt(En);
  Result := MkPtr(A);
end;

{ the named groups in capture order (a name listed once per group that has it) }
procedure GroupsInOrder(Sc: TRegexMatcher; var NG: TGocciaRegExpNamedGroups);
var I, J: Integer; T: TGocciaRegExpNamedGroup;
begin
  NG := Copy(Sc.NamedGroups);
  for I := 1 to High(NG) do
  begin
    T := NG[I];
    J := I - 1;
    while (J >= 0) and (NG[J].Index > T.Index) do begin NG[J + 1] := NG[J]; Dec(J); end;
    NG[J + 1] := T;
  end;
end;

{ capture I of the scanner's current match, a substring of S (undefined when it did not participate). False with
  the memory limit's RangeError when its copy does not fit }
function CaptureValue(Sc: TRegexMatcher; I: Integer; S: PStr; out V: TValue): Boolean;
var St, En: Integer;
begin
  V := VUndefined;
  if not Sc.TryGetGroup(I, St, En) then Exit(True);
  Result := SubStringValue(S, St, En - St, V);
end;

{ the groups object of the current match (22.2.7.2 steps 33-34): a name shared by several groups gets the
  value of the one that participated. False with the memory limit's RangeError when a group's copy, or its property,
  does not fit }
function GroupsObject(Sc: TRegexMatcher; S: PStr; Indices: TValue; out Res: TValue): Boolean;
var G: PObj; NG: TGocciaRegExpNamedGroups; I, K: Integer; V: TValue; Seen: array of PStr; Key: PStr;
  Dup: Boolean;
begin
  GroupsInOrder(Sc, NG);
  PushRoot(MkPtr(S)); PushRoot(Indices);
  G := NewPlainObject(VNull, 4);
  PushRoot(MkPtr(G));
  SetLength(Seen, 0);
  for I := 0 to High(NG) do
  begin
    Key := AtomOf(UnicodeString(NG[I].Name));
    Dup := False;
    for K := 0 to High(Seen) do if Seen[K] = Key then Dup := True;
    if Dup then Continue;
    if IsObject(RootAt(TempTop - 2)) then
      V := ObjOf(RootAt(TempTop - 2))^.Elements^.Data[NG[I].Index]
    else if not CaptureValue(Sc, NG[I].Index, StrOf(RootAt(TempTop - 3)), V) then
    begin
      PopRoots(3);
      Res := VUndefined;
      Exit(False);
    end;
    if not DefineOwnChecked(RootAt(TempTop - 1), Key, V, pfDefault) then
    begin
      PopRoots(3);
      Res := VUndefined;
      Exit(False);
    end;
    if V <> VUndefined then
    begin
      SetLength(Seen, Length(Seen) + 1);
      Seen[High(Seen)] := Key;
    end;
  end;
  Res := RootAt(TempTop - 1);
  PopRoots(3);
  Result := True;
end;

{ the exec() result array of the scanner's current match. False with the memory limit's RangeError when a capture's
  copy does not fit }
function MatchArray(Sc: TRegexMatcher; C: PCompiled; S: PStr; out Res: TValue): Boolean;
var A: PObj; I: Integer; V: TValue; N: Integer; VA: PValueArray;
begin
  N := Sc.CaptureCount;
  PushRoot(MkPtr(S));
  if (MatchShape <> nil) and not Sc.HasNamedGroups and not C^.HasIndices then
  begin
    { the shape every exec() result without named groups has, with index, input and groups inline }
    VA := NewValueArray(N + 1);
    VA^.Len := N + 1;
    for I := 0 to N do VA^.Data[I] := VHole;
    PushRoot(MkPtr(VA));
    A := NewObject(MatchShape, 3, okArray);
    VA := PValueArray(PtrOf(RootAt(TempTop - 1)));
    PopRoots(1);
    A^.Elements := VA;
    WriteBarrier(@A^.Hdr, MkPtr(VA));
    A^.Slots[0] := MkInt(Sc.MatchIndex);
    A^.Slots[1] := RootAt(TempTop - 1);
    A^.Slots[2] := VUndefined;
    PushRoot(MkPtr(A));
    for I := 0 to N do
    begin
      if not CaptureValue(Sc, I, StrOf(RootAt(TempTop - 2)), V) then
      begin
        PopRoots(2);
        Res := VUndefined;
        Exit(False);
      end;
      ValueArrayStore(ObjOf(RootAt(TempTop - 1))^.Elements, I, V);
    end;
    Res := RootAt(TempTop - 1);
    PopRoots(2);
    Exit(True);
  end;
  A := NewArray(N + 1, N + 1);
  PushRoot(MkPtr(A));
  for I := 0 to N do
  begin
    if not CaptureValue(Sc, I, StrOf(RootAt(TempTop - 2)), V) then
    begin
      PopRoots(2);
      Res := VUndefined;
      Exit(False);
    end;
    ValueArrayStore(ObjOf(RootAt(TempTop - 1))^.Elements, I, V);
  end;
  AddProperty(ObjOf(RootAt(TempTop - 1)), AtomIndex, MkInt(Sc.MatchIndex), pfDefault);
  AddProperty(ObjOf(RootAt(TempTop - 1)), AtomInput, RootAt(TempTop - 2), pfDefault);
  if Sc.HasNamedGroups then
  begin
    if not GroupsObject(Sc, StrOf(RootAt(TempTop - 2)), VUndefined, V) then
    begin
      PopRoots(2);
      Res := VUndefined;
      Exit(False);
    end;
    AddProperty(ObjOf(RootAt(TempTop - 1)), AtomGroups, V, pfDefault);
  end
  else
  begin
    AddProperty(ObjOf(RootAt(TempTop - 1)), AtomGroups, VUndefined, pfDefault);
    A := ObjOf(RootAt(TempTop - 1));
    if (MatchShape = nil) and (A^.InlineCap = 0) and (A^.Overflow <> nil) and (A^.Overflow^.Cap >= 3) then
      MatchShape := A^.Shape;
  end;
  if C^.HasIndices then
  begin
    { 22.2.7.8 MakeMatchIndicesIndexPairArray }
    A := NewArray(N + 1, N + 1);
    PushRoot(MkPtr(A));
    for I := 0 to N do
    begin
      V := IndexPair(Sc, I);
      ValueArrayStore(ObjOf(RootAt(TempTop - 1))^.Elements, I, V);
    end;
    { given the indices array, GroupsObject reads its pairs and copies no substring, so nothing refuses it today:
      the exit keeps the roots balanced should that change }
    if not Sc.HasNamedGroups then V := VUndefined
    else if not GroupsObject(Sc, StrOf(RootAt(TempTop - 3)), RootAt(TempTop - 1), V) then
    begin
      PopRoots(3);
      Res := VUndefined;
      Exit(False);
    end;
    AddProperty(ObjOf(RootAt(TempTop - 1)), AtomGroups, V, pfDefault);
    AddProperty(ObjOf(RootAt(TempTop - 2)), AtomOf('indices'), RootAt(TempTop - 1), pfDefault);
    PopRoots(1);
  end;
  Res := RootAt(TempTop - 1);
  PopRoots(2);
  Result := True;
end;

{ 22.2.7.2 RegExpBuiltinExec: Res the match array (WantArray) or null; Matched whether it matched }
function BuiltinExec(Re: TValue; S: PStr; WantArray: Boolean; var Res: TValue; var Matched: Boolean): Boolean;
var C: PCompiled; LI: Int64; Sc: TRegexMatcher; GS: Boolean;
begin
  Matched := False;
  Res := VNull;
  C := CompiledOf(Re);
  if (ObjOf(Re)^.Shape = RegExpShape) and IsInt(ObjOf(Re)^.Slots[0]) then
  begin
    { an integer own lastIndex: read and written in place, and no code runs; ExecMatch roots Re and S across the
      collection a match's growth may need and reads them back }
    GS := C^.Global or C^.Sticky;
    if GS then
    begin
      LI := IntOf(ObjOf(Re)^.Slots[0]);
      if LI < 0 then LI := 0;
      if LI > S^.Len then begin ObjOf(Re)^.Slots[0] := MkInt(0); Exit(True); end;
    end
    else LI := 0;
    Sc := C^.M;
    Matched := ExecMatch(C, Re, S, LI, C^.Sticky);
    if Sc.Failed then Exit(MatchFailed(Sc));
    if not Matched then
    begin
      if GS then ObjOf(Re)^.Slots[0] := MkInt(0);
      Exit(True);
    end;
    { the match is recorded, here and in lastIndex, before its result is built (the spec's exec sets lastIndex
      first too): a result the memory limit refuses (MatchArray) leaves both describing the match found }
    RecordLegacy(Re, Sc, S);
    if GS then ObjOf(Re)^.Slots[0] := MkInt(Sc.MatchEnd);
    if WantArray then
    begin
      { the array reads the captures from C's matcher while it allocates, and nothing here roots Re (a caller may hold
        a RegExp nothing else does): C stays while it does }
      Inc(C^.Pins);
      Result := MatchArray(Sc, C, S, Res);
      Dec(C^.Pins);
      Exit;
    end;
    Exit(True);
  end;
  PushRoot(Re); PushRoot(MkPtr(S));
  if not GetLastIndex(Re, LI) then begin PopRoots(2); Exit(False); end;
  Re := RootAt(TempTop - 2); S := StrOf(RootAt(TempTop - 1));
  C := CompiledOf(Re);
  GS := C^.Global or C^.Sticky;
  if not GS then LI := 0;
  if LI > S^.Len then
  begin
    PopRoots(2);
    if GS then Exit(SetLastIndex(Re, 0));
    Exit(True);
  end;
  Sc := C^.M;
  Matched := ExecMatch(C, Re, S, LI, C^.Sticky);
  if Sc.Failed then begin PopRoots(2); Exit(MatchFailed(Sc)); end;
  if not Matched then
  begin
    PopRoots(2);
    if GS then Exit(SetLastIndex(Re, 0));
    Exit(True);
  end;
  { (recorded before the result is built, as above) }
  RecordLegacy(RootAt(TempTop - 2), Sc, StrOf(RootAt(TempTop - 1)));
  if GS and not SetLastIndex(Re, Sc.MatchEnd) then begin PopRoots(2); Exit(False); end;
  Result := True;
  if WantArray then Result := MatchArray(Sc, C, StrOf(RootAt(TempTop - 1)), Res);
  PopRoots(2);
end;

{ AdvanceStringIndex: past an empty match by one code point (a surrogate pair is one under the u flag) }
function NextIndex(S: PStr; I: Integer; Uni: Boolean): Integer;
var P: PWideChar;
begin
  Result := I + 1;
  if not Uni or (I + 1 >= S^.Len) then Exit;
  P := StrChars(S);
  if (Ord(P[I]) >= $D800) and (Ord(P[I]) <= $DBFF) and (Ord(P[I + 1]) >= $DC00) and (Ord(P[I + 1]) <= $DFFF) then
    Result := I + 2;
end;

{ 22.2.6.2 RegExp.prototype.exec ( string ) }
function Re_Exec(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var S: PStr; M: Boolean;
begin
  if not IsRegExpV(Args[0]) then Exit(ThrowTypeError('RegExp.prototype.exec called on an incompatible receiver'));
  if not StrArg(Args, Argc, 1, S) then Exit(False);
  Result := BuiltinExec(Args[0], S, True, Res, M);
end;

{ the receiver is not read: the preludes call it as a plain function. A muted match records nothing (RecordLegacy) }
function RegExpInternalExec(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var S: PStr; M: Boolean; L: PLegacy;
begin
  if not IsRegExpV(Arg(Args, Argc, 1)) then Exit(ThrowTypeError('regexpExec called without a RegExp'));
  if not StrArg(Args, Argc, 2, S) then Exit(False);
  L := Legacy;
  Inc(L^.Mute);
  try
    Result := BuiltinExec(Args[1], S, True, Res, M);
  finally
    Dec(L^.Mute);
  end;
end;

{ 22.2.6.16 RegExp.prototype.test ( S ): the builtin exec for an unmodified RegExp, else the prelude's }
function Re_Test(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var S: PStr; M: Boolean; V: TValue;
begin
  if not IsObject(Args[0]) then Exit(ThrowTypeError('RegExp.prototype.test called on a non-object'));
  if not StrArg(Args, Argc, 1, S) then Exit(False);
  if FastRe(Args[0], MaskTest) then
  begin
    if not BuiltinExec(Args[0], S, False, V, M) then Exit(False);
    Res := MkBool(M);
    Exit(True);
  end;
  V := MkPtr(S);
  Result := CallJS(JSF_Test, Args[0], @V, 1, Res);
end;

{ 22.2.6.13.1 EscapeRegExpPattern }
function EscapePattern(const P: UnicodeString): UnicodeString;
var I: Integer; InClass: Boolean; C: WideChar;
begin
  if P = '' then Exit('(?:)');
  Result := '';
  InClass := False;
  I := 1;
  while I <= Length(P) do
  begin
    C := P[I];
    if (C = '\') and (I < Length(P)) then
    begin
      Result := Result + C;
      Inc(I);
      C := P[I];
      case Ord(C) of
        10: Result := Result + 'n';
        13: Result := Result + 'r';
        $2028: Result := Result + 'u2028';
        $2029: Result := Result + 'u2029';
      else Result := Result + C;
      end;
      Inc(I);
      Continue;
    end;
    case Ord(C) of
      10: Result := Result + '\n';
      13: Result := Result + '\r';
      $2028: Result := Result + '\u2028';
      $2029: Result := Result + '\u2029';
    else
      begin
        if C = '[' then InClass := True
        else if C = ']' then InClass := False;
        if (C = '/') and not InClass then Result := Result + '\/' else Result := Result + C;
      end;
    end;
    Inc(I);
  end;
end;

{ 22.2.6.13 get RegExp.prototype.source }
function Re_Source(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  if not IsObject(Args[0]) then Exit(ThrowTypeError('RegExp.prototype.source getter called on a non-object'));
  if not IsRegExpV(Args[0]) then
  begin
    if Args[0] = RegExpProto then begin Res := StrFromUnicode('(?:)'); Exit(True); end;
    Exit(ThrowTypeError('RegExp.prototype.source getter called on an incompatible receiver'));
  end;
  Result := StrFromUnicodeChecked(EscapePattern(CompiledOf(Args[0])^.Pattern), Res);
end;

{ 22.2.6.4.1 RegExpHasFlag }
function FlagGetter(Args: PValue; var Res: TValue; F: Char): Boolean;
begin
  if not IsObject(Args[0]) then Exit(ThrowTypeError('RegExp flag getter called on a non-object'));
  if not IsRegExpV(Args[0]) then
  begin
    if Args[0] = RegExpProto then begin Res := VUndefined; Exit(True); end;
    Exit(ThrowTypeError('RegExp flag getter called on an incompatible receiver'));
  end;
  Res := MkBool(Pos(F, CompiledOf(Args[0])^.Flags) > 0);
  Result := True;
end;
function Re_Global(Args: PValue; Argc: Integer; var Res: TValue): Boolean; begin Result := FlagGetter(Args, Res, 'g'); end;
function Re_IgnoreCase(Args: PValue; Argc: Integer; var Res: TValue): Boolean; begin Result := FlagGetter(Args, Res, 'i'); end;
function Re_Multiline(Args: PValue; Argc: Integer; var Res: TValue): Boolean; begin Result := FlagGetter(Args, Res, 'm'); end;
function Re_Sticky(Args: PValue; Argc: Integer; var Res: TValue): Boolean; begin Result := FlagGetter(Args, Res, 'y'); end;
function Re_Unicode(Args: PValue; Argc: Integer; var Res: TValue): Boolean; begin Result := FlagGetter(Args, Res, 'u'); end;
function Re_UnicodeSets(Args: PValue; Argc: Integer; var Res: TValue): Boolean; begin Result := FlagGetter(Args, Res, 'v'); end;
function Re_DotAll(Args: PValue; Argc: Integer; var Res: TValue): Boolean; begin Result := FlagGetter(Args, Res, 's'); end;
function Re_HasIndices(Args: PValue; Argc: Integer; var Res: TValue): Boolean; begin Result := FlagGetter(Args, Res, 'd'); end;

{ 22.2.4.1 RegExp ( pattern, flags ): string arguments under RegExp itself build directly; the rest goes
  through the prelude's steps }
function Re_Ctor(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var P, F, NT: TValue; PS, FS: UnicodeString; C: PCompiled; CA: array[0..2] of TValue;
begin
  P := Arg(Args, Argc, 1);
  F := Arg(Args, Argc, 2);
  if ((P = VUndefined) or IsString(P)) and ((F = VUndefined) or IsString(F)) and
     ((CurNewTarget = VUndefined) or (CurNewTarget = RegExpCtorV)) then
  begin
    if P = VUndefined then PS := '' else PS := StrToUnicode(StrOf(P));
    if F = VUndefined then FS := '' else FS := StrToUnicode(StrOf(F));
    if not GetCompiled(PS, FS, C) then Exit(False);
    Exit(NewRegExpObject(C, Res));
  end;
  NT := CurNewTarget;
  CA[0] := P; CA[1] := F; CA[2] := NT;
  Result := CallJS(JSF_Construct, VUndefined, @CA[0], 3, Res);
  { constructed: the prelude took new.target's prototype at RegExpAlloc's step (GetPrototypeFromConstructor reads it
    once), after the pattern's own reads. A plain call leaves the flag alone: it belongs to whatever native construct
    is running around it }
  if NT <> VUndefined then ConstructProtoTaken := True;
end;

{ ---- 22.2.9 RegExp String Iterator objects ---- }

const
  { this unit's object kind: Aux1 [[IteratingRegExp]], Aux2 [[IteratedString]], and in Pad [[Global]], [[Unicode]]
    and [[Done]] (OFlags holds the flags every object has, such as not extensible) }
  okRegExpStrIter = 29;
  rsiGlobal = 1; rsiUnicode = 2; rsiDone = 4;

threadvar
  RSIterProto: TValue;   { %RegExpStringIteratorPrototype% }

{ 22.2.9.1 CreateRegExpStringIterator }
function NewRegExpStrIter(R, S: TValue; Global, Unicode: Boolean): TValue;
var O: PObj;
begin
  PushRoot(R); PushRoot(S);
  O := NewObject(RootShapeFor(RSIterProto), 0, okRegExpStrIter);
  O^.Aux1 := RootAt(TempTop - 2);
  WriteBarrier(@O^.Hdr, O^.Aux1);
  O^.Aux2 := RootAt(TempTop - 1);
  WriteBarrier(@O^.Hdr, O^.Aux2);
  PopRoots(2);
  O^.Pad := 0;
  if Global then O^.Pad := rsiGlobal;
  if Unicode then O^.Pad := O^.Pad or rsiUnicode;
  Result := MkPtr(O);
end;

{ 7.4.14 CreateIteratorResultObject }
function IterResult(V: TValue; Done: Boolean; var Res: TValue): Boolean;
var O: PObj;
begin
  PushRoot(V);
  O := NewPlainObject(ObjectProto, 2);
  V := RootAt(TempTop - 1);
  PopRoots(1);
  AddProperty(O, AtomValue, V, pfDefault);
  AddProperty(O, AtomDone, MkBool(Done), pfDefault);
  Res := MkPtr(O);
  Result := True;
end;

{ 22.2.9.2.1 %RegExpStringIteratorPrototype%.next ( ): RegExpExec is RegExpBuiltinExec for an unmodified RegExp
  (its exec the intrinsic), else the prelude's. Args[0], the iterator, keeps R and S; read them from it again after
  anything that can run code or collect }
function RSI_Next(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var R, M, V: TValue; Matched: Boolean; CA: array[0..1] of TValue; LI, NI: Int64; S: PStr;
begin
  if not IsObject(Args[0]) or (ObjOf(Args[0])^.OKind <> okRegExpStrIter) then
    Exit(ThrowTypeError('%RegExpStringIteratorPrototype%.next called on an incompatible receiver'));
  if (ObjOf(Args[0])^.Pad and rsiDone) <> 0 then Exit(IterResult(VUndefined, True, Res));
  R := ObjOf(Args[0])^.Aux1;
  if FastRe(R, MaskExec) then
  begin
    if not BuiltinExec(R, StrOf(ObjOf(Args[0])^.Aux2), True, M, Matched) then Exit(False);
  end
  else
  begin
    CA[0] := R;
    CA[1] := ObjOf(Args[0])^.Aux2;
    if not CallJS(JSF_Exec, VUndefined, @CA[0], 2, M) then Exit(False);
  end;
  if M = VNull then
  begin
    ObjOf(Args[0])^.Pad := ObjOf(Args[0])^.Pad or rsiDone;
    Exit(IterResult(VUndefined, True, Res));
  end;
  if (ObjOf(Args[0])^.Pad and rsiGlobal) = 0 then
  begin
    ObjOf(Args[0])^.Pad := ObjOf(Args[0])^.Pad or rsiDone;
    Exit(IterResult(M, False, Res));
  end;
  { ToString(Get(match, "0")): RegExpBuiltinExec's own array holds the matched string at index 0 }
  PushRoot(M);
  if not GetElemV(M, MkInt(0), V) then begin PopRoots(1); Exit(False); end;
  if not ToStringV(V, V) then begin PopRoots(1); Exit(False); end;
  if StrOf(V)^.Len = 0 then
  begin
    R := ObjOf(Args[0])^.Aux1;
    if not GetLastIndex(R, LI) then begin PopRoots(1); Exit(False); end;
    { AdvanceStringIndex }
    S := StrOf(ObjOf(Args[0])^.Aux2);
    if ((ObjOf(Args[0])^.Pad and rsiUnicode) = 0) or (LI + 1 >= S^.Len) then NI := LI + 1
    else NI := NextIndex(S, Integer(LI), True);
    if not SetLastIndex(ObjOf(Args[0])^.Aux1, NI) then begin PopRoots(1); Exit(False); end;
  end;
  M := RootAt(TempTop - 1);
  PopRoots(1);
  Result := IterResult(M, False, Res);
end;

{ ---- the prelude's natives ---- }

{ iter(R, S, global, fullUnicode): 22.2.9.1 CreateRegExpStringIterator }
function N_Iter(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := NewRegExpStrIter(Arg(Args, Argc, 1), Arg(Args, Argc, 2), ToBool(Arg(Args, Argc, 3)), ToBool(Arg(Args, Argc, 4)));
  Result := True;
end;

function N_Exec(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var M: Boolean;
begin
  if not IsRegExpV(Arg(Args, Argc, 1)) then Exit(ThrowTypeError('RegExp exec called on an incompatible receiver'));
  Result := BuiltinExec(Args[1], StrOf(Args[2]), True, Res, M);
end;

function N_IsRE(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkBool(IsRegExpV(Arg(Args, Argc, 1)));
  Result := True;
end;

{ protoFrom(newTarget, default): 10.1.14 GetPrototypeFromConstructor, with new.target's realm's default and a revoked
  proxy's TypeError }
function N_ProtoFrom(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Result := GetPrototypeFromConstructor(Arg(Args, Argc, 1), Arg(Args, Argc, 2), Res);
end;

function N_Alloc(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := AllocRegExp(Args[1], ToBool(Arg(Args, Argc, 2)));
  Result := True;
end;

{ [[LegacyFeaturesEnabled]], and the RegExp's [[Realm]] the running one (B.2.4.1 RegExp.prototype.compile: thisRealm
  and the RegExp's realm must be the same) }
function N_Legacy(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkBool(((ObjOf(Args[1])^.OFlags and ofLegacyOff) = 0) and (Integer(ObjOf(Args[1])^.Pad) = CurRealm));
  Result := True;
end;

{ RegExpInitialize's parse: N.init(O, P, F) with P and F strings }
function N_Init(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var C: PCompiled;
begin
  if not GetCompiled(StrToUnicode(StrOf(Args[2])), StrToUnicode(StrOf(Args[3])), C) then Exit(False);
  ObjOf(Args[1])^.Native := C;
  Res := VUndefined;
  Result := True;
end;

function N_Source(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Result := StrFromUnicodeChecked(CompiledOf(Args[1])^.Pattern, Res);
end;

function N_Flags(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := StrFromUnicode(CompiledOf(Args[1])^.Flags);
  Result := True;
end;

{ ---- String methods with a RegExp argument ---- }

{ this a String value and the argument an unmodified RegExp: the native path stands in for the spec's }
function FastStrRe(Args: PValue; Argc: Integer; Mask: Cardinal): Boolean; inline;
begin
  Result := IsString(Args[0]) and (Argc >= 1) and FastRe(Args[1], Mask);
end;

{ a primitive pattern and an unmodified RegExp.prototype: RegExpCreate(pattern) is unobservable }
function FastStrPattern(Args: PValue; Argc: Integer; Mask: Cardinal): Boolean; inline;
begin
  Result := IsString(Args[0]) and not IsObject(Arg(Args, Argc, 1)) and ProtoIntact(Mask);
end;

function CallJSMethod(Idx: Integer; Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Result := CallJS(Idx, Args[0], @Args[1], Argc, Res);
end;

function MatchGlobal(Args: PValue; C: PCompiled; var Res: TValue): Boolean;
var A: PObj; S: PStr; Sc: TRegexMatcher; Ok: Boolean; St, En, PollLeft, Owed: Integer; M: TValue;
begin
  if not SetLastIndex(Args[1], 0) then Exit(False);
  A := NewArray(0, 4);
  PushRoot(MkPtr(A));
  S := StrOf(Args[0]);
  St := 0;
  PollLeft := MATCH_LOOP_POLL_STEPS;
  Owed := 0;
  while St <= S^.Len do
  begin
    { a look at the run's limits every MATCH_LOOP_POLL_STEPS matches, each match one instruction unit }
    Dec(PollLeft);
    if (PollLeft <= 0) and not PollMatchLoop(PollLeft, Owed) then begin PopRoots(1); Exit(False); end;
    Sc := C^.M;
    Ok := ExecMatch(C, Args[1], S, St, C^.Sticky);
    if Sc.Failed then
    begin
      PopRoots(1);
      { the spec's loop has set lastIndex to where this attempt starts (the last match's end, advanced past an
        empty match); the attempt that throws leaves it there }
      if not SetLastIndex(Args[1], St) then Exit(False);
      Exit(MatchFailed(Sc));
    end;
    if not Ok then Break;
    RecordLegacy(Args[1], Sc, StrOf(Args[0]));
    Sc.TryGetGroup(0, St, En);
    if not SubString(StrOf(Args[0]), St, En - St, M) then
    begin
      PopRoots(1);
      { this match's copy is refused: lastIndex is the match's end, where the spec's exec sets it before it builds
        its result (the state a refused exec leaves), then the limit's RangeError as SubStringValue throws it }
      if not SetLastIndex(Args[1], En) then Exit(False);
      Exit(ThrowMemoryLimit);
    end;
    if not ArrayPushReserved(ObjOf(RootAt(TempTop - 1)), M) then
    begin
      PopRoots(1);
      { as for a match's copy refused }
      if not SetLastIndex(Args[1], En) then Exit(False);
      Exit(ThrowMemoryLimit);
    end;
    Inc(Owed);
    if En = St then St := NextIndex(StrOf(Args[0]), En, C^.Unicode) else St := En;
    S := StrOf(Args[0]);
  end;
  if (Owed > 0) and not PollMatchLoop(PollLeft, Owed) then begin PopRoots(1); Exit(False); end;
  if ArrayLen(ObjOf(RootAt(TempTop - 1))) = 0 then Res := VNull else Res := RootAt(TempTop - 1);
  PopRoots(1);
  Result := True;
end;

{ 22.1.3.13 String.prototype.match }
function Str_Match(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var C: PCompiled; M: Boolean; PS: UnicodeString; V: TValue;
begin
  if FastStrPattern(Args, Argc, MaskMatch) then
  begin
    { RegExpCreate(pattern, undefined), then its Symbol.match }
    if Arg(Args, Argc, 1) = VUndefined then PS := ''
    else begin if not ToStringV(Args[1], V) then Exit(False); PS := StrToUnicode(StrOf(V)); end;
    if not GetCompiled(PS, '', C) then Exit(False);
    if not NewRegExpObject(C, V) then Exit(False);
    if Argc < 1 then Exit(BuiltinExec(V, StrOf(Args[0]), True, Res, M));
    Args[1] := V;   { a stack slot: it keeps the new RegExp rooted }
  end
  else if not FastStrRe(Args, Argc, MaskMatch) then Exit(CallJSMethod(JSF_Match, Args, Argc, Res));
  C := CompiledOf(Args[1]);
  if not C^.Global then Exit(BuiltinExec(Args[1], StrOf(Args[0]), True, Res, M));
  Result := MatchGlobal(Args, C, Res);
end;

{ 22.1.3.14 String.prototype.matchAll. With an unmodified global RegExp, or a primitive pattern (RegExpCreate(pattern,
  "g")), and RegExp.prototype and RegExp[@@species] as built, RegExp.prototype[@@matchAll]'s matcher is a new RegExp
  with the same pattern and flags: it shares the compiled pattern, and takes the RegExp's lastIndex }
{ RegExpCreate(pattern, "g")'s compiled pattern for a primitive pattern: apart, as its strings would give
  Str_MatchAll an exception frame on every call }
function CompileGlobalPattern(Args: PValue; Argc: Integer; var C: PCompiled): Boolean; noinline;
var PS: UnicodeString; V: TValue;
begin
  if Arg(Args, Argc, 1) = VUndefined then PS := ''
  else begin if not ToStringV(Args[1], V) then Exit(False); PS := StrToUnicode(StrOf(V)); end;
  Result := GetCompiled(PS, 'g', C);
end;

function Str_MatchAll(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var C: PCompiled; V: TValue; LI: Int64;
begin
  if FastStrPattern(Args, Argc, MaskMatchAll) and SpeciesIntact then
  begin
    if not CompileGlobalPattern(Args, Argc, C) then Exit(False);
    LI := 0;
  end
  else if FastStrRe(Args, Argc, MaskMatchAll) and CompiledOf(Args[1])^.Global and SpeciesIntact then
  begin
    C := CompiledOf(Args[1]);
    LI := IntOf(ObjOf(Args[1])^.Slots[0]);
    if LI < 0 then LI := 0;
  end
  else Exit(CallJSMethod(JSF_MatchAll, Args, Argc, Res));
  if not NewRegExpObject(C, V) then Exit(False);
  ObjOf(V)^.Slots[0] := MkInt(LI);
  Res := NewRegExpStrIter(V, Args[0], True, C^.Unicode);
  Result := True;
end;

{ 22.1.3.22 String.prototype.search }
function Str_Search(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var S: PStr; Sc: TRegexMatcher; Ok: Boolean; C: PCompiled; PS: UnicodeString; V: TValue;
begin
  if FastStrPattern(Args, Argc, MaskSearch) then
  begin
    if Arg(Args, Argc, 1) = VUndefined then PS := ''
    else begin if not ToStringV(Args[1], V) then Exit(False); PS := StrToUnicode(StrOf(V)); end;
    if not GetCompiled(PS, '', C) then Exit(False);
  end
  else if FastStrRe(Args, Argc, MaskSearch) then C := CompiledOf(Args[1])
  else Exit(CallJSMethod(JSF_Search, Args, Argc, Res));
  { lastIndex is set to 0 for the search and back afterwards: unchanged }
  S := StrOf(Args[0]);
  Sc := C^.M;
  V := VUndefined;
  Ok := ExecMatch(C, V, S, 0, C^.Sticky);
  if Sc.Failed then Exit(MatchFailed(Sc));
  if Ok then
  begin
    if IsObject(Arg(Args, Argc, 1)) then RecordLegacy(Args[1], Sc, StrOf(Args[0]))
    else RecordLegacy(RegExpProto, Sc, StrOf(Args[0]));
    Res := MkInt(Sc.MatchIndex);
  end
  else Res := MkInt(-1);
  Result := True;
end;

{ $-substitutions of a replacement string (22.1.3.19.1 GetSubstitution) from a recorded match: Caps holds
  start/end pairs (-1 when a group did not participate) }
const
  { the longest string replace builds (as String.prototype.repeat): past it a RangeError, not the host's
    out-of-memory abort }
  ReplaceMaxLen = 536870888;

{ walks the replacement template: with Dest nil it only counts the result's length (Len), else it writes the
  result there (Len characters, the count a first walk gave) }
procedure SubstituteWalk(const Rep: UnicodeString; Subject: PStr; Caps: PInteger; Base, N: Integer;
  const NG: TGocciaRegExpNamedGroups; Dest: PWideChar; out Len: Int64);
var I, G, K, J, MS, ME: Integer; C: WideChar; Name: UnicodeString; Found: Boolean;

  { Count characters of the subject from its index From }
  procedure Put(From, Count: Integer);
  begin
    if Count <= 0 then Exit;
    if Dest <> nil then Move(StrChars(Subject)[From], Dest[Len], Count * SizeOf(WideChar));
    Inc(Len, Count);
  end;

  procedure PutChar(Ch: WideChar);
  begin
    if Dest <> nil then Dest[Len] := Ch;
    Inc(Len);
  end;

begin
  Len := 0;
  MS := Caps[Base]; ME := Caps[Base + 1];
  I := 1;
  while I <= Length(Rep) do
  begin
    C := Rep[I];
    if (C = '$') and (I < Length(Rep)) then
    begin
      case Rep[I + 1] of
        '$': begin PutChar('$'); Inc(I, 2); Continue; end;
        '&': begin Put(MS, ME - MS); Inc(I, 2); Continue; end;
        '`': begin Put(0, MS); Inc(I, 2); Continue; end;
        '''': begin Put(ME, Subject^.Len - ME); Inc(I, 2); Continue; end;
        '0'..'9':
          begin
            G := Ord(Rep[I + 1]) - 48;
            K := 2;
            if (I + 2 <= Length(Rep)) and CharInSet(Rep[I + 2], ['0'..'9']) and (G * 10 + Ord(Rep[I + 2]) - 48 <= N) then
            begin
              G := G * 10 + Ord(Rep[I + 2]) - 48;
              K := 3;
            end;
            if (G >= 1) and (G <= N) then
            begin
              if Caps[Base + G * 2] >= 0 then
                Put(Caps[Base + G * 2], Caps[Base + G * 2 + 1] - Caps[Base + G * 2]);
              Inc(I, K);
              Continue;
            end;
          end;
        '<':
          if Length(NG) > 0 then
          begin
            K := Pos('>', Copy(Rep, I + 2, MaxInt));
            if K > 0 then
            begin
              Name := Copy(Rep, I + 2, K - 1);
              Found := False;
              for J := 0 to High(NG) do
                if not Found and (UnicodeString(NG[J].Name) = Name) and (Caps[Base + NG[J].Index * 2] >= 0) then
                begin
                  G := NG[J].Index;
                  Put(Caps[Base + G * 2], Caps[Base + G * 2 + 1] - Caps[Base + G * 2]);
                  Found := True;
                end;
              Inc(I, K + 2);
              Continue;
            end;
          end;
      end;
    end;
    PutChar(C);
    Inc(I);
  end;
end;

{ the replacements of a replace, one after the other }
type
  TReplacements = record
    Text: UnicodeString;     { its first Len code units }
    Len: Integer;
    { room for Count more code units: where they go }
    function Extend(Count: Integer): PWideChar;
  end;

function TReplacements.Extend(Count: Integer): PWideChar;
begin
  { half as much again: a text grown to each new length would be copied once per match }
  if Count > Length(Text) - Len then SetLength(Text, Int64(Len) + Count + Len shr 1);
  Result := PWideChar(Text) + Len;
  Inc(Len, Count);
end;

{ the substitution, appended to Made; False when the result, which has Before code units outside Made so far, would
  pass ReplaceMaxLen (nothing appended): the length is counted first, so an expansion past the limit allocates
  nothing }
function AppendSubstitution(var Made: TReplacements; Before: Integer; const Rep: UnicodeString; Subject: PStr;
  Caps: PInteger; Base, N: Integer; const NG: TGocciaRegExpNamedGroups): Boolean;
var Len, Written: Int64;
begin
  SubstituteWalk(Rep, Subject, Caps, Base, N, NG, nil, Len);
  if Int64(Before) + Made.Len + Len > ReplaceMaxLen then Exit(False);
  if Len > 0 then SubstituteWalk(Rep, Subject, Caps, Base, N, NG, Made.Extend(Len), Written);
  Result := True;
end;

const
  { the code units of a replace's result copied between two looks at the limits }
  RESULT_COPY_UNITS = 65536;

{ copies Count code units to Dest and moves it past them, with a look at the run's limits when UntilLook of them are
  done. A look runs no collection, so the strings stay where they are }
function CopyUnits(From: PWideChar; var Dest: PWideChar; Count: Integer; var UntilLook: Integer): Boolean; inline;
begin
  while Count > UntilLook do
  begin
    Move(From^, Dest^, UntilLook * SizeOf(WideChar));
    Inc(From, UntilLook);
    Inc(Dest, UntilLook);
    Dec(Count, UntilLook);
    UntilLook := RESULT_COPY_UNITS;
    if not PollDeadlineLimits then Exit(False);
  end;
  Move(From^, Dest^, Count * SizeOf(WideChar));
  Inc(Dest, Count);
  Dec(UntilLook, Count);
  Result := True;
end;

{ 22.2.6.11 for an unmodified RegExp: every match is recorded first, then the replacements are made (a
  replacer function runs after the matching, as in the spec). The subject is read in place, and may move when a
  collection runs: the replacements are collected first, and then the result is made once, at its length }
function ReplaceWithRegExp(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var S, R: PStr; C: PCompiled; Rep: UnicodeString; Made: TReplacements; MadeEnd: array of Integer;
  From, Dest, Piece: PWideChar; Kept, SLen, UntilLook: Integer; Sc: TRegexMatcher; Ok, Global, IsFn: Boolean;
  St, En, G, K, N, NM, Pos_, I: Integer; RV, SV, GV: TValue; CallArgs: array of TValue; Start: Int64;
  CapsDyn: array of Integer; CapsBuf: array[0..63] of Integer; Caps: PInteger; CapsLen: Integer;
  NG: TGocciaRegExpNamedGroups; Rooted: Integer; GObj: PObj; Key: PStr; PollLeft, Owed: Integer;
begin
  C := CompiledOf(Args[1]);
  Global := C^.Global;
  IsFn := IsCallable(Arg(Args, Argc, 2));
  if not IsFn then Rep := StrToUnicode(StrOf(Args[2]));
  SLen := StrOf(Args[0])^.Len;
  Start := 0;
  if Global then
  begin
    if not SetLastIndex(Args[1], 0) then Exit(False);
  end
  else if not GetLastIndex(Args[1], Start) then Exit(False)
  else if not C^.Sticky then Start := 0;
  { the matches }
  Sc := C^.M;
  N := Sc.CaptureCount;
  NG := Sc.NamedGroups;
  NM := 0;
  Caps := @CapsBuf[0];
  CapsLen := Length(CapsBuf);
  St := Start;
  PollLeft := MATCH_LOOP_POLL_STEPS;
  Owed := 0;
  while St <= SLen do
  begin
    { a look at the run's limits every MATCH_LOOP_POLL_STEPS matches, each match one instruction unit }
    Dec(PollLeft);
    if (PollLeft <= 0) and not PollMatchLoop(PollLeft, Owed) then Exit(False);
    S := StrOf(Args[0]);
    Sc := C^.M;
    Ok := ExecMatch(C, Args[1], S, St, C^.Sticky);
    if Sc.Failed then
    begin
      { a global search: the spec's loop has set lastIndex to where this attempt starts, and the attempt that
        throws leaves it there }
      if Global and not SetLastIndex(Args[1], St) then Exit(False);
      Exit(MatchFailed(Sc));
    end;
    if not Ok then Break;
    RecordLegacy(Args[1], Sc, StrOf(Args[0]));
    if CapsLen < (NM + 1) * (N + 1) * 2 then
    begin
      { the matches outgrow the stack buffer: on to the heap }
      SetLength(CapsDyn, (NM + 1) * (N + 1) * 4 + 16);
      if Caps = @CapsBuf[0] then Move(CapsBuf[0], CapsDyn[0], SizeOf(CapsBuf));
      Caps := @CapsDyn[0];
      CapsLen := Length(CapsDyn);
    end;
    for G := 0 to N do
      if Sc.TryGetGroup(G, K, Pos_) then
      begin
        Caps[NM * (N + 1) * 2 + G * 2] := K;
        Caps[NM * (N + 1) * 2 + G * 2 + 1] := Pos_;
      end
      else
      begin
        Caps[NM * (N + 1) * 2 + G * 2] := -1;
        Caps[NM * (N + 1) * 2 + G * 2 + 1] := -1;
      end;
    Inc(NM);
    Inc(Owed);
    Sc.TryGetGroup(0, St, En);
    if not Global then Break;
    if En = St then St := NextIndex(StrOf(Args[0]), En, C^.Unicode) else St := En;
  end;
  { lastIndex as the spec's last RegExpBuiltinExec leaves it }
  if Global then
  begin
    if not SetLastIndex(Args[1], 0) then Exit(False);
  end
  else if C^.Sticky then
  begin
    if NM = 0 then Ok := SetLastIndex(Args[1], 0) else Ok := SetLastIndex(Args[1], Caps[1]);
    if not Ok then Exit(False);
  end;
  if NM = 0 then begin Res := Args[0]; Exit(True); end;
  if not PollMatchLoop(PollLeft, Owed) then Exit(False);
  { the replacements, with a look at the run's limits every MATCH_LOOP_POLL_STEPS of them, or sooner by the length of
    the template each one walks (the matches are charged) }
  Made := Default(TReplacements);
  SetLength(MadeEnd, NM);
  Kept := 0;   { the code units of the subject up to the last match that stay }
  Pos_ := 0;
  for I := 0 to NM - 1 do
  begin
    Dec(PollLeft, 1 + Length(Rep) shr 6);
    if (PollLeft <= 0) and not PollMatchLoop(PollLeft, Owed) then Exit(False);
    St := Caps[I * (N + 1) * 2]; En := Caps[I * (N + 1) * 2 + 1];
    Inc(Kept, St - Pos_);
    if IsFn then
    begin
      if Length(NG) > 0 then SetLength(CallArgs, N + 4) else SetLength(CallArgs, N + 3);
      Rooted := 0;
      for G := 0 to N do
      begin
        K := Caps[I * (N + 1) * 2 + G * 2];
        { a capture, as long as the subject: reserved (the captures before it are rooted) }
        if K >= 0 then
        begin
          if not SubStringValue(StrOf(Args[0]), K, Caps[I * (N + 1) * 2 + G * 2 + 1] - K, SV) then
          begin
            PopRoots(Rooted);
            Exit(False);
          end;
        end
        else SV := VUndefined;
        PushRoot(SV);
        Inc(Rooted);
      end;
      if Length(NG) > 0 then
      begin
        { the groups object: a name's value from the group of that name that participated }
        GObj := NewPlainObject(VNull, 4);
        PushRoot(MkPtr(GObj));
        Inc(Rooted);
        for G := 0 to High(NG) do
        begin
          Key := AtomOf(UnicodeString(NG[G].Name));
          if ShapeLookup(ObjOf(RootAt(TempTop - 1))^.Shape, Key) >= 0 then
          begin
            if Caps[I * (N + 1) * 2 + NG[G].Index * 2] < 0 then Continue;
          end;
          GV := RootAt(TempTop - 1 - (N + 1) + NG[G].Index);
          if not DefineOwnChecked(RootAt(TempTop - 1), Key, GV, pfDefault) then
          begin
            PopRoots(Rooted);
            Exit(False);
          end;
        end;
      end;
      for G := 0 to N do CallArgs[G] := RootAt(TempTop - Rooted + G);
      CallArgs[N + 1] := MkInt(St);
      CallArgs[N + 2] := Args[0];
      if Length(NG) > 0 then CallArgs[N + 3] := RootAt(TempTop - 1);
      if not CallValue(Args[2], VUndefined, @CallArgs[0], Length(CallArgs), RV) then begin PopRoots(Rooted); Exit(False); end;
      PopRoots(Rooted);
      if not ToStringV(RV, SV) then Exit(False);
      S := StrOf(SV);
      if Int64(Kept) + Made.Len + S^.Len > ReplaceMaxLen then
        Exit(ThrowError('RangeError', 'Invalid string length'));
      if S^.Len > 0 then
      begin
        Dest := Made.Extend(S^.Len);
        Move(StrChars(S)^, Dest^, S^.Len * SizeOf(WideChar));
      end;
    end
    else
      if not AppendSubstitution(Made, Kept, Rep, StrOf(Args[0]), Caps, I * (N + 1) * 2, N, NG) then
        Exit(ThrowError('RangeError', 'Invalid string length'));
    MadeEnd[I] := Made.Len;
    Pos_ := En;
  end;
  Inc(Kept, SLen - Pos_);
  if Int64(Kept) + Made.Len > ReplaceMaxLen then Exit(ThrowError('RangeError', 'Invalid string length'));
  if Kept + Made.Len = 0 then begin Res := MkPtr(AtomOf('')); Exit(True); end;
  if not NewStringChecked(Kept + Made.Len, R) then Exit(False);
  From := StrChars(StrOf(Args[0]));
  Dest := StrChars(R);
  Piece := PWideChar(Made.Text);
  UntilLook := RESULT_COPY_UNITS;
  Pos_ := 0;
  K := 0;
  for I := 0 to NM - 1 do
  begin
    Dec(PollLeft);
    if (PollLeft <= 0) and not PollMatchLoop(PollLeft, Owed) then Exit(False);
    St := Caps[I * (N + 1) * 2];
    if not CopyUnits(From + Pos_, Dest, St - Pos_, UntilLook) then Exit(False);
    if not CopyUnits(Piece + K, Dest, MadeEnd[I] - K, UntilLook) then Exit(False);
    K := MadeEnd[I];
    Pos_ := Caps[I * (N + 1) * 2 + 1];
  end;
  if not CopyUnits(From + Pos_, Dest, SLen - Pos_, UntilLook) then Exit(False);
  Res := MkPtr(R);
  Result := True;
end;

{ the replace value is a string or a function: converting it runs no code }
function FastReplaceValue(Args: PValue; Argc: Integer): Boolean; inline;
begin
  Result := (Argc >= 2) and (IsString(Args[2]) or IsCallable(Args[2]));
end;

{ 22.1.3.19 String.prototype.replace }
function Str_Replace(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  if not IsObject(Arg(Args, Argc, 1)) then Exit(TNativeFn(ObjOf(StrReplaceOrig)^.Native)(Args, Argc, Res));
  if FastStrRe(Args, Argc, MaskReplace) and FastReplaceValue(Args, Argc) then Exit(ReplaceWithRegExp(Args, Argc, Res));
  Result := CallJSMethod(JSF_Replace, Args, Argc, Res);
end;

{ 22.1.3.20 String.prototype.replaceAll }
function Str_ReplaceAll(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  if not IsObject(Arg(Args, Argc, 1)) then Exit(TNativeFn(ObjOf(StrReplaceAllOrig)^.Native)(Args, Argc, Res));
  if FastStrRe(Args, Argc, MaskReplaceAll) and FastReplaceValue(Args, Argc) then
  begin
    if not CompiledOf(Args[1])^.Global then Exit(ThrowTypeError('String.prototype.replaceAll called with a non-global RegExp'));
    Exit(ReplaceWithRegExp(Args, Argc, Res));
  end;
  Result := CallJSMethod(JSF_ReplaceAll, Args, Argc, Res);
end;

{ ToUint32 }
function ToUint32Of(D: Double): Int64;
begin
  Result := DoubleToUint32Mod(D);
end;

{ 22.1.3.23 String.prototype.split. A string split by a RegExp as it was made (FastRe: no property of its own beside
  lastIndex, the prototype RegExp.prototype), while RegExp.prototype has its original exec, flags, flag getters,
  constructor, @@match and @@split, RegExp its original @@species, and the limit is undefined or a number: no script
  code can see the splitter that 22.2.6.14 makes, nor its tries. That one tries the pattern at each position of the
  text, but not at its end. The first at which it matches is what a search from there finds, so this searches.
  Everything else runs the steps as written, in the prelude }
function Str_Split(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var S: PStr; C: PCompiled; A: PObj; Sc: TRegexMatcher; Ok: Boolean; P, Q, En, G, SLen: Integer;
  PollLeft, Owed, Weight: Integer;
  Lim, Parts: Int64; V: TValue;
begin
  if not IsObject(Arg(Args, Argc, 1)) then Exit(TNativeFn(ObjOf(StrSplitOrig)^.Native)(Args, Argc, Res));
  if not (FastStrRe(Args, Argc, MaskSplit) and ((Argc < 2) or (Args[2] = VUndefined) or IsNumber(Args[2])) and SpeciesIntact) then
    Exit(CallJSMethod(JSF_Split, Args, Argc, Res));
  Lim := 4294967295;
  if (Argc >= 2) and (Args[2] <> VUndefined) then Lim := ToUint32Of(NumOf(Args[2]));
  C := CompiledOf(Args[1]);
  A := NewArray(0, 8);
  PushRoot(MkPtr(A));
  S := StrOf(Args[0]);
  { S can move when a collection runs, and a string's length never changes }
  SLen := S^.Len;
  if Lim = 0 then begin Res := RootAt(TempTop - 1); PopRoots(1); Exit(True); end;
  if SLen = 0 then
  begin
    Sc := C^.M;
    Ok := ExecMatch(C, Args[1], S, 0, True);
    if Sc.Failed then begin PopRoots(1); Exit(MatchFailed(Sc)); end;
    if Ok then RecordLegacy(RegExpProto, Sc, StrOf(Args[0]));
    if not Ok then ArrayPush(ObjOf(RootAt(TempTop - 1)), Args[0]);
    Res := RootAt(TempTop - 1);
    PopRoots(1);
    Exit(True);
  end;
  P := 0; Q := 0;
  Parts := 0;
  PollLeft := MATCH_LOOP_POLL_STEPS;
  Owed := 0;
  { each part pushes all of the pattern's captures: a pattern of many groups looks sooner, by a search per 8
    groups }
  Weight := 1 + C^.M.CaptureCount shr 3;
  while Q < SLen do
  begin
    { a look at the run's limits every MATCH_LOOP_POLL_STEPS searches, each part split off one instruction unit }
    Dec(PollLeft, Weight);
    if (PollLeft <= 0) and not PollMatchLoop(PollLeft, Owed) then begin PopRoots(1); Exit(False); end;
    S := StrOf(Args[0]);
    Sc := C^.M;
    Ok := ExecMatch(C, Args[1], S, Q, False, True);
    if Sc.Failed then begin PopRoots(1); Exit(MatchFailed(Sc)); end;
    if not Ok then Break;
    Sc.TryGetGroup(0, Q, En);
    RecordLegacy(RegExpProto, Sc, StrOf(Args[0]));
    if En = P then begin Q := NextIndex(S, Q, C^.Unicode); Continue; end;
    if not SubStringValue(S, P, Q - P, V) then begin PopRoots(1); Exit(False); end;
    if not ArrayPushChecked(ObjOf(RootAt(TempTop - 1)), V) then begin PopRoots(1); Exit(False); end;
    Inc(Owed);
    Inc(Parts);
    if Parts >= Lim then Break;
    for G := 1 to Sc.CaptureCount do
    begin
      S := StrOf(Args[0]);
      if not CaptureValue(Sc, G, S, V) then begin PopRoots(1); Exit(False); end;
      if not ArrayPushChecked(ObjOf(RootAt(TempTop - 1)), V) then begin PopRoots(1); Exit(False); end;
      Inc(Parts);
      if Parts >= Lim then Break;
    end;
    if Parts >= Lim then Break;
    P := En;
    Q := P;
  end;
  { the parts split off since the last look }
  if (Owed > 0) and not PollMatchLoop(PollLeft, Owed) then begin PopRoots(1); Exit(False); end;
  if Parts >= Lim then begin Res := RootAt(TempTop - 1); PopRoots(1); Exit(True); end;
  S := StrOf(Args[0]);
  if not SubStringValue(S, P, SLen - P, V) then begin PopRoots(1); Exit(False); end;
  if not ArrayPushChecked(ObjOf(RootAt(TempTop - 1)), V) then begin PopRoots(1); Exit(False); end;
  Res := RootAt(TempTop - 1);
  PopRoots(1);
  Result := True;
end;

{ the patterns this thread's engine compiled }
procedure FreeCompiledPatterns;
var Cache: TDictionary<UnicodeString, PCompiled>; C: PCompiled;
begin
  Cache := Compiled;
  if Cache = nil then Exit;
  for C in Cache.Values do FreeCompiled(C);
  Cache.Free;
  Compiled := nil;
end;

procedure RegExpDone;
begin
  FreeCompiledPatterns;
  FreeAllLegacy;
  RegExpShape := nil;
  MatchShape := nil;
  IntactShape := nil;
end;

procedure InitRegExp;
var C, StrProto_, Getr, Setr: TValue; I, K: Integer; LName: UnicodeString;
  procedure Getter(const Name: UnicodeString; Fn: TNativeFn);
  var F: TValue;
  begin
    F := NewNativeFunction(Fn, 'get ' + Name, 0);
    F := MkPtr(NewAccessor(F, VUndefined));
    DefineOwn(RegExpProto, AtomOf(Name), F, pfConfigurable or pfAccessor);
  end;
begin
  RegExpIdentityK := True;   { Annex B.1.2: \k without group names is the letter k }
  if not RealmInit then
  begin
    { the engine's first realm: what the thread's previous engine compiled and cached goes (its shapes and legacy
      state were that engine's) }
    FreeCompiledPatterns;
    { keyed by a program's patterns, so seeded (#3661) }
    Compiled := TDictionary<UnicodeString, PCompiled>.Create(TSeededUnicodeStringComparer.Create);
    AddGCFinalizeHook(@RegExpFinalizeHook);
    RegExpShape := nil;
    MatchShape := nil;
    IntactShape := nil;
    FreeAllLegacy;
  end;
  RealmVals([@RegExpProto, @StrReplaceOrig, @StrSplitOrig, @StrReplaceAllOrig, @IntactOrig, @SpeciesOrig,
    @RegExpCtorV, @JSFns, @RSIterProto, @Scratch]);
  RealmPtrs([@RegExpShape, @MatchShape, @IntactShape, @Legacy]);
  RealmInts([@IntactVersion]);
  AddRoot(@RegExpProto); AddRoot(@StrReplaceOrig); AddRoot(@StrSplitOrig); AddRoot(@StrReplaceAllOrig); AddRoot(@Scratch);
  AddRoot(@IntactOrig); AddRoot(@SpeciesOrig); AddRoot(@RegExpCtorV); AddRoot(@JSFns); AddRoot(@RSIterProto);
  New(Legacy);
  Legacy^.MatchStr := VUndefined;
  Legacy^.InputStr := VUndefined;
  SetLength(LegacyAll, Length(LegacyAll) + 1);
  LegacyAll[High(LegacyAll)] := Legacy;
  AddRoot(@Legacy^.MatchStr); AddRoot(@Legacy^.InputStr);
  Legacy^.State := 0;
  Legacy^.Mute := 0;
  AtomLastIndex := AtomOf('lastIndex');
  AtomIndex := AtomOf('index');
  AtomInput := AtomOf('input');
  AtomGroups := AtomOf('groups');
  RegExpProto := MkPtr(NewPlainObject(ObjectProto, 16));
  C := NewNativeFunction(Re_Ctor, 'RegExp', 2);
  Scratch := C;
  RegExpCtorV := C;
  DefineOwn(Scratch, AtomPrototype, RegExpProto, 0);
  DefineOwn(RegExpProto, AtomConstructor, Scratch, pfHidden);
  DefineOwn(GlobalObj, AtomOf('RegExp'), Scratch, pfHidden);
  for I := 0 to 18 do
  begin
    case I of
      0, 1: begin LName := 'input'; if I = 1 then LName := '$_'; K := 0; end;
      2, 3: begin LName := 'lastMatch'; if I = 3 then LName := '$&'; K := 1; end;
      4, 5: begin LName := 'lastParen'; if I = 5 then LName := '$+'; K := 2; end;
      6, 7: begin LName := 'leftContext'; if I = 7 then LName := '$`'; K := 3; end;
      8, 9: begin LName := 'rightContext'; if I = 9 then LName := '$'''; K := 4; end;
    else begin LName := '$' + IntToStr(I - 9); K := I - 5; end;
    end;
    Getr := NewNativeFunctionData(Legacy_Get, 'get ' + LName, 0, K);
    PushRoot(Getr);
    if K = 0 then Setr := NewNativeFunction(Legacy_SetInput, 'set ' + LName, 1) else Setr := VUndefined;
    Getr := MkPtr(NewAccessor(RootAt(TempTop - 1), Setr));
    PopRoots(1);
    DefineOwn(Scratch, AtomOf(LName), Getr, pfConfigurable or pfAccessor);
  end;
  DefineNative(RegExpProto, 'exec', Re_Exec, 1);
  DefineNative(RegExpProto, 'test', Re_Test, 1);
  Getter('dotAll', Re_DotAll);
  Getter('global', Re_Global);
  Getter('hasIndices', Re_HasIndices);
  Getter('ignoreCase', Re_IgnoreCase);
  Getter('multiline', Re_Multiline);
  Getter('source', Re_Source);
  Getter('sticky', Re_Sticky);
  Getter('unicode', Re_Unicode);
  Getter('unicodeSets', Re_UnicodeSets);
  { String methods learn RegExp arguments; the string versions stay the fallback }
  StrProto_ := StringProto;
  if not GetV(StrProto_, AtomOf('replace'), StrReplaceOrig) then Pending := VUndefined;
  if not GetV(StrProto_, AtomOf('split'), StrSplitOrig) then Pending := VUndefined;
  if not GetV(StrProto_, AtomOf('replaceAll'), StrReplaceAllOrig) then Pending := VUndefined;
  DefineNative(StringProto, 'replace', Str_Replace, 2);
  DefineNative(StringProto, 'replaceAll', Str_ReplaceAll, 2);
  DefineNative(StringProto, 'split', Str_Split, 2);
  DefineNative(StringProto, 'match', Str_Match, 1);
  DefineNative(StringProto, 'matchAll', Str_MatchAll, 1);
  DefineNative(StringProto, 'search', Str_Search, 1);
  { 22.2.9.2 %RegExpStringIteratorPrototype% }
  RSIterProto := MkPtr(NewPlainObject(IteratorProto, 4));
  DefineNative(RSIterProto, 'next', RSI_Next, 0);
  DefineOwn(RSIterProto, SymKey(SymToStringTagW), MkPtr(AtomOf('RegExp String Iterator')), pfConfigurable);
  RegExpCreateHook := CreateRegExp;
  RegExpValidateHook := ValidateLiteral;
end;

{ the prelude (regexp.js): run once every other built-in exists; then the originals the fast paths check }
procedure InitRegExpPrelude;
var T: PFuncTemplate; Err: UnicodeString; Clo, Fn, R, NObj, V: TValue; I, S: Integer; CA: array[0..1] of TValue;
const
  JSNames: array[0..JSFCount - 1] of UnicodeString = ('construct', 'test', 'match', 'matchAll', 'replace',
    'replaceAll', 'search', 'split', 'exec');
  procedure Nat(const Name: UnicodeString; F: TNativeFn; Len: Integer);
  begin
    V := NewNativeFunction(F, Name, Len);
    DefineOwn(RootAt(TempTop - 1), AtomOf(Name), V, pfDefault);
  end;
  procedure Val(const Name: UnicodeString; X: TValue);
  begin
    DefineOwn(RootAt(TempTop - 1), AtomOf(Name), X, pfDefault);
  end;
begin
  if not CompilePrelude('<regexp>', RegExpSrc, pkBuiltins, T, Err) then raise Exception.Create('regexp prelude: ' + string(Err));
  if not MakeScriptClosure(T, Clo) then raise Exception.Create('regexp prelude closure');
  if not CallValue(Clo, VUndefined, nil, 0, Fn) then raise Exception.Create('regexp prelude run');
  PushRoot(Fn);
  NObj := MkPtr(NewPlainObject(ObjectProto, 16));
  PushRoot(NObj);
  Nat('exec', N_Exec, 2);
  Nat('isRE', N_IsRE, 1);
  Nat('alloc', N_Alloc, 1);
  Nat('protoFrom', N_ProtoFrom, 2);
  Nat('init', N_Init, 3);
  Nat('source', N_Source, 1);
  Nat('flags', N_Flags, 1);
  Nat('legacy', N_Legacy, 1);
  Nat('iter', N_Iter, 4);
  Val('proto', RegExpProto);
  Val('ctor', RegExpCtorV);
  Val('strReplace', StrReplaceOrig);
  Val('strReplaceAll', StrReplaceAllOrig);
  Val('strSplit', StrSplitOrig);
  CA[0] := GlobalObj;
  CA[1] := RootAt(TempTop - 1);
  if not CallValue(RootAt(TempTop - 2), VUndefined, @CA[0], 2, R) then
  begin
    PopRoots(2);
    if ToStringV(Pending, R) and IsString(R) then
      raise Exception.Create('regexp prelude call: ' + string(StrToUnicode(StrOf(R))));
    raise Exception.Create('regexp prelude call');
  end;
  PopRoots(2);
  PushRoot(R);
  JSFns := MkPtr(NewArray(JSFCount, JSFCount));
  for I := 0 to JSFCount - 1 do
  begin
    if not GetV(RootAt(TempTop - 1), AtomOf(JSNames[I]), V) then raise Exception.Create('regexp prelude result');
    ValueArrayStore(ObjOf(JSFns)^.Elements, I, V);
  end;
  PopRoots(1);
  { the keys whose slots on RegExp.prototype the fast paths depend on, and their values now }
  SetLength(IntactKeys, IntactCount);
  SetLength(IntactSlots, IntactCount);
  IntactKeys[0] := AtomOf('exec'); IntactKeys[1] := AtomOf('flags'); IntactKeys[2] := AtomOf('global');
  IntactKeys[3] := AtomOf('ignoreCase'); IntactKeys[4] := AtomOf('multiline'); IntactKeys[5] := AtomOf('dotAll');
  IntactKeys[6] := AtomOf('unicode'); IntactKeys[7] := AtomOf('unicodeSets'); IntactKeys[8] := AtomOf('sticky');
  IntactKeys[9] := AtomOf('hasIndices'); IntactKeys[10] := SymKey(SymMatch); IntactKeys[11] := SymKey(SymMatchAll);
  IntactKeys[12] := SymKey(SymReplace); IntactKeys[13] := SymKey(SymSearch); IntactKeys[14] := SymKey(SymSplit);
  IntactKeys[15] := AtomConstructor;
  IntactOrig := MkPtr(NewArray(IntactCount, IntactCount));
  for I := 0 to IntactCount - 1 do
  begin
    S := ShapeLookup(ObjOf(RegExpProto)^.Shape, IntactKeys[I]);
    if S < 0 then raise Exception.Create('regexp prelude: RegExp.prototype lacks ' + string(StrToUnicode(IntactKeys[I])));
    ValueArrayStore(ObjOf(IntactOrig)^.Elements, I, GetSlot(ObjOf(RegExpProto), S));
  end;
  IntactShape := nil;
  S := ShapeLookup(ObjOf(RegExpCtorV)^.Shape, SymKey(SymSpecies));
  if S >= 0 then SpeciesOrig := GetSlot(ObjOf(RegExpCtorV), S) else SpeciesOrig := VUndefined;
end;

{ the managed threadvars of this unit, released when the thread ends (Goccia.ThreadCleanupRegistry): FPC does not
  finalize a threadvar, and every engine thread leaves its strings, arrays and objects behind otherwise }
procedure GocciaRegExpVThreadvarCleanup;
begin
  FreeCompiledPatterns;
  FreeAllLegacy;
  IntactKeys := nil;
  IntactSlots := nil;
end;

initialization
  {$I Goccia.RegExpV.ThreadState.inc}
  RegisterThreadvarCleanup(@GocciaRegExpVThreadvarCleanup);
end.
