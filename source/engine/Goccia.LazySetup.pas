unit Goccia.LazySetup;
{ Deferred set-up (ADR 0266): a prelude's install split in two. The part that captures the intrinsics runs with the
  engine's set-up, as before; the rest, which builds what the prelude defines, is a group's build function that runs
  on the first use of anything it defines.

  Until then each property the build defines on an object that already exists (the global object, a built-in
  prototype) holds a placeholder: an accessor whose getter and setter are one native (LazyAccess) and whose cell is
  marked LAZY_PLACEHOLDER, at the place in the key order the property has, with its enumerable attribute; it is
  configurable, as every deferred property is. No script sees it: a get or a set calls the placeholder's getter or
  setter, which run the build and then get or set the real property (the VM's set restarts at a placeholder instead,
  so a refused set fails as it does on the real property); every path that reads or changes the descriptor runs the
  build first ([[GetOwnProperty]] calls LazyMaterialize); the paths that only list keys or test attributes see the
  attributes the real property has; and a delete or a global function declaration replaces the placeholder as it
  would the property (a var declaration of the name leaves it, as it would leave the property, and one with an
  initializer sets it). The build runs through RunSetup: uncharged, outside the run's limits, as the engine's set-up ran it.

  A build gives each declared property its value with resolve (or resolveAccessor), not a define: the value goes into
  the placeholder's slot once the build has returned, while the slot still holds that placeholder, so a property the
  script deleted or replaced first is not written. A placeholder the build leaves holds the property's
  value from before the declaration again (a built-in the build was to replace); a new property the build never
  defines, or a build that throws or queues a job, is an engine fault.

  A build that the system has no memory for ends the run and leaves nothing behind (ADR 0438): the next use runs it
  from its start. So a build may run more than once. What it changes outside its own functions, other than through
  resolve, whenDefined and property, a second run must simply replace.

  In eager mode (GOCCIA_LAZY_SETUP=0, and a realm CreateRealm makes after the engine's set-up, whose preludes are
  charged as script code) each install's builds run at its end (LazyFinishInstall), inline: what the engine did
  before deferred set-up existed. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$POINTERMATH ON}

interface

uses
  Goccia.Core;

const
  { TCellHeader.Extra of an accessor cell that is a deferred property's placeholder (other accessors have 0) }
  LAZY_PLACEHOLDER = $4C5A;

type
  { An embedder's hold (LazyHold): the engine that gave it, by a number no other engine in the process has, and its
    place in that engine's holds. A hold another engine gave, an earlier one on this thread or one on another thread,
    never reads this engine's values; Default(TLazyHold) is no engine's hold. }
  TLazyHold = record
    Engine: Int64;
    Index: Integer;
  end;

{ whether slot S of P holds a deferred property's placeholder }
function LazySlot(P: PObj; S: Integer): Boolean; inline;
{ runs the build the placeholder in slot S of P waits for: the slot then holds the property. May collect: the caller
  reads P again from a root. False with the exception pending when the build could not start (RunSetup: a run a limit
  or the host has ended) }
function LazyMaterialize(P: PObj; S: Integer): Boolean;
{ whether the native function O is a placeholder's getter and setter (CallValue lets it past the native stack guard) }
function LazyAccessor(O: PObj): Boolean;
{ every build still waiting, run now; False with the exception pending as LazyMaterialize }
function LazyRunAll: Boolean;
{ the natives a prelude declares its deferred part with: group(build), property(group, object, key, attributes),
  resolve(object, key, value), resolveAccessor(object, key, get, set) and force(group) }
function LazyNatives: TValue;
{ the install about to run; LazyFinishInstall(Mark) at its end runs its builds in eager mode (False with the
  exception pending) }
function LazyMark: Integer;
function LazyFinishInstall(AMark: Integer): Boolean;
{ after realms were dropped (Goccia.VM AbandonRealm, or a CreateRealm that failed): what the engine still keeps of
  them, which would keep all of them, goes: the builds declared since AMark, whose placeholders nothing reaches any
  more, and their cleanup functions }
procedure ForgetDroppedRealms(AMark: Integer);
{ Goccia.VM CreateRealm for every caller but the VM: nothing stays of a realm that could not be made }
function CreateRealmOrForget(var R: Integer): Boolean;
{ whether builds run at the end of their install (GOCCIA_LAZY_SETUP=0, SetLazySetup(False), or a realm being made) }
function LazyEager: Boolean;
{ deferred set-up on (the default, unless GOCCIA_LAZY_SETUP=0) or off for the engines made from now on, in every
  thread: off, each install runs its builds at its end, as the engine did before deferred set-up (tests compare the
  two) }
procedure SetLazySetup(ALazy: Boolean);
{ An embedder's hold on a property as the engine's set-up left it (ADR 0273), taken on the engine's thread before
  any script runs, such as a global constructor the embedder builds with. LazyHold reads O's property K now, or, when
  K is O's own deferred property, keeps the placeholder's place without running the build it waits for; LazyHeld
  then gives that value, running the build first when nothing has run it yet, whatever a script has done to the
  property since. A hold on O's own deferred property runs no build; the first use of anything its group defines
  runs it, by a script (Blob's group also for File or Headers, DOMException's also for an atob that throws a
  DOMException) or by the host's LazyHeld, whichever comes first. A hold on any other property reads it, which
  builds an inherited deferred property as a script's read does. Holds belong to the engine that gave them: the
  next engine starts with none. }
{ H: the hold on O's property K (the same hold for a deferred property held twice). Reading a property that is not
  deferred may run a getter: False with its exception pending. EArgumentException when O is not an object, and for
  a deferred accessor property, which has no value to hold }
function LazyHold(O: TValue; K: PStr; var H: TLazyHold): Boolean;
{ the value hold H keeps: the property's value when it was held, or, for a deferred property, the value its build
  defined, or the value the property had before its declaration when the build left it (undefined when it had
  none). Runs the build when it has not run, uncharged as every build: False with the exception pending when it
  could not start (a run a limit or the host has ended), as LazyMaterialize. EArgumentOutOfRangeException for a hold
  this engine did not give }
function LazyHeld(const H: TLazyHold; var V: TValue): Boolean;
{ Goccia.VM's AppendIntrinsic while a build runs: V in that build's own list of the intrinsics it registers (its
  group holds its place in the realm's list, so that the places match across realms whenever each build runs). False
  when no build runs }
function LazyAddIntrinsic(V: TValue): Boolean;
{ Goccia.VM's XPrivateKeyAt while a build runs: the build takes realm ARealm's next private name of the prelude
  instruction AIndex. A build that does not finish gives its names back (PreludePrivGiveBack), so that the one that
  runs in its place takes the same names, which the other realms' classes have. Nothing when no build runs }
procedure LazyNotePrivate(AIndex, ARealm: Integer);
{ Goccia.VM's MapIntrinsic at a place groups GF and GT hold in two realms' lists: R, GT's intrinsic at V's index in
  GF's list (GT built first if it has not run). False when V is not GF's }
function LazyMapIntrinsic(AGF, AGT: Integer; V: TValue; var R: TValue): Boolean;
{ an engine cloned from an image (Goccia.Clone, ADR 0274) gets a number of its own, so a hold of the engine the image
  was taken from, or of another clone, is never one of its own; LazyAttachedVars lists the threadvar it sets, which an
  engine image leaves out }
procedure LazyAttachClone;
function LazyAttachedVars: TArray<Pointer>;

implementation

uses
  SysUtils,

  Goccia.EngineFault,
  Goccia.ObjModel,
  Goccia.Promise,
  Goccia.RegExpV,
  Goccia.ThreadState,
  Goccia.VM,
  Goccia.Weak;

const
  { an entry: the object, its key (an atom), the group, the attributes the property ends with, the slot's value and
    attributes before the declaration (VHole: none), the placeholder's accessor cell, its state, the functions
    whenDefined registered (an array, or undefined), the embedder's hold on it (LazyHold: its index, or undefined),
    the value the build has given it (VHole: none yet), the group whose build declared it (-1: an install) }
  E_HOLDER = 0; E_KEY = 1; E_GROUP = 2; E_FLAGS = 3; E_OLD = 4; E_OLDFLAGS = 5; E_CELL = 6; E_STATE = 7; E_WHEN = 8;
  E_HOLD = 9; E_NEW = 10; E_BY = 11;
  ENT = 12;
  { a hold (LazyHold): the entry it waits for (-1 once it has its value), its value }
  H_ENTRY = 0; H_VALUE = 1;
  HLD = 2;
  { entry states }
  ES_WAITING = 0; ES_DONE = 1;
  { a group: its build, the build's result, its state, whether it builds intrinsics (IntrinsicsInit), the intrinsics
    its build registered (an array, or undefined), the private names its running build has taken (LazyNotePrivate: an
    instruction and a realm each, or undefined) }
  G_BUILD = 0; G_RESULT = 1; G_STATE = 2; G_INTRINSIC = 3; G_INTRINSICS = 4; G_PRIVATES = 5;
  GRP = 6;
  { GS_BUILT: the build has returned, and not all its values are in their properties yet (Commit) }
  GS_WAITING = 0; GS_RUNNING = 1; GS_BUILT = 2; GS_DONE = 3;

threadvar
  LzGen: Integer;
  { this engine's number among the process's engines (Ready), which its holds carry }
  LzSerial: Int64;
  { this engine's entries, groups and holds (arrays, rooted; undefined until the first declaration or hold) }
  LzEnt, LzGrp, LzHeld: TValue;
  { the group whose build runs, plus one (0: none) }
  LzBuilding: Integer;

var
  EagerEnv: Integer = -1;
  { the last engine number given (LzSerial), in every thread: 64 bits, so that it never comes round to 0, the
    number of no engine (Default(TLazyHold)), or to a number given before }
  LzSerials: Int64 = 0;

function Arg(AArgs: PValue; AArgc, I: Integer): TValue; inline;
begin
  if I <= AArgc then Result := AArgs[I] else Result := VUndefined;
end;

procedure Fault(const AMsg: UnicodeString);
begin
  raise EAssertionFailed.Create('deferred set-up: ' + string(AMsg));
end;

function LazySlot(P: PObj; S: Integer): Boolean; inline;
begin
  Result := ((P^.Shape^.PFlags[S] and pfAccessor) <> 0) and
    (PCell(PtrOf(GetSlot(P, S)))^.Extra = LAZY_PLACEHOLDER);
end;

function LazyEager: Boolean;
begin
  if EagerEnv < 0 then
    if GetEnvironmentVariable('GOCCIA_LAZY_SETUP') = '0' then EagerEnv := 1 else EagerEnv := 0;
  Result := (EagerEnv = 1) or RealmInit;
end;

procedure SetLazySetup(ALazy: Boolean);
begin
  if ALazy then EagerEnv := 0 else EagerEnv := 1;
end;

function Ready: Boolean;
begin
  if FirstInEngine(LzGen) then
  begin
    AddRoot(@LzEnt);
    AddRoot(@LzGrp);
    AddRoot(@LzHeld);
    LzSerial := InterLockedExchangeAdd64(LzSerials, 1) + 1;
    LzEnt := VUndefined;
    LzGrp := VUndefined;
    LzHeld := VUndefined;
  end;
  Result := LzEnt <> VUndefined;
end;

procedure LazyAttachClone;
begin
  LzSerial := InterLockedExchangeAdd64(LzSerials, 1) + 1;
end;

function LazyAttachedVars: TArray<Pointer>;
begin
  Result := [@LzSerial];
end;

procedure EnsureTables;
begin
  if Ready then Exit;
  LzEnt := MkPtr(NewArray(0, ENT * 32));
  LzGrp := MkPtr(NewArray(0, GRP * 16));
  LzHeld := MkPtr(NewArray(0, HLD * 4));
end;

function Count(T: TValue; AStride: Integer): Integer; inline;
begin
  Result := Integer(ObjOf(T)^.Elements^.Len) div AStride;
end;

function At(T: TValue; I: Integer): TValue; inline;
begin
  Result := ObjOf(T)^.Elements^.Data[I];
end;

procedure Put(T: TValue; I: Integer; V: TValue);
var E: PValueArray;
begin
  E := ObjOf(T)^.Elements;
  E^.Data[I] := V;
  WriteBarrier(@E^.Hdr, V);
end;

function EntryOfCell(P: PObj; S: Integer): Integer;
var A: PAccessor;
begin
  A := PAccessor(PtrOf(GetSlot(P, S)));
  Result := Integer(ObjOf(A^.Getter)^.Pad and MAX_NATIVE_DATA);
end;

{ the slot of entry E's property while it still holds E's placeholder, else -1 }
function PlaceholderSlot(E: Integer): Integer;
var P: PObj;
begin
  P := ObjOf(At(LzEnt, E * ENT + E_HOLDER));
  Result := ShapeLookup(P^.Shape, PStr(PtrOf(At(LzEnt, E * ENT + E_KEY))));
  if (Result >= 0) and ((GetSlot(P, Result) <> At(LzEnt, E * ENT + E_CELL)) or
     ((P^.Shape^.PFlags[Result] and pfAccessor) = 0)) then Result := -1;
end;

{ entry E's whenDefined functions called with V, the value its build defined. They stay with the entry until the
  build's values are in place: a build that runs again calls them again, with its new value }
procedure Notify(E: Integer; V: TValue);
var I: Integer; Fns, Dummy: TValue; Msg: TValue;
begin
  Fns := At(LzEnt, E * ENT + E_WHEN);
  if not IsObject(Fns) then Exit;
  PushRoot(Fns);
  PushRoot(V);
  for I := 0 to Integer(ObjOf(RootAt(TempTop - 2))^.Elements^.Len) - 1 do
  begin
    V := RootAt(TempTop - 1);
    if not CallValue(ObjOf(RootAt(TempTop - 2))^.Elements^.Data[I], VUndefined, @V, 1, Dummy) then
    begin
      if ToStringV(Pending, Msg) and IsString(Msg) then Fault('a whenDefined function threw ' + StrToUnicode(StrOf(Msg)));
      Fault('a whenDefined function threw');
    end;
  end;
  PopRoots(2);
end;

{ entry E's hold, if an embedder took one, given V: the value the entry's property ends with }
procedure KeepHeld(E: Integer; V: TValue);
var H: TValue;
begin
  H := At(LzEnt, E * ENT + E_HOLD);
  if not IsInt(H) then Exit;
  if V = VHole then V := VUndefined;
  Put(LzHeld, IntOf(H) * HLD + H_VALUE, V);
  Put(LzHeld, IntOf(H) * HLD + H_ENTRY, MkInt(-1));
end;

{ entry E defined: the value it replaced and its placeholder, which nothing reads once it is done, can go }
procedure Done(E: Integer);
begin
  Put(LzEnt, E * ENT + E_STATE, MkInt(ES_DONE));
  Put(LzEnt, E * ENT + E_OLD, VUndefined);
  Put(LzEnt, E * ENT + E_CELL, VUndefined);
  Put(LzEnt, E * ENT + E_NEW, VHole);
  Put(LzEnt, E * ENT + E_WHEN, VUndefined);
end;

{ the values group G's build gave its entries put into their properties, once it has returned; a property it gave
  none holds the value from before the declaration again, or is a fault when it is new. Each entry is done on its own,
  so a call that the system refused memory for goes on where it stopped }
procedure Commit(G: Integer);
var E, From, FlagsFrom: Integer;
begin
  for E := 0 to Count(LzEnt, ENT) - 1 do
  begin
    if (IntOf(At(LzEnt, E * ENT + E_GROUP)) <> G) or (IntOf(At(LzEnt, E * ENT + E_STATE)) <> ES_WAITING) then Continue;
    From := E_NEW;
    FlagsFrom := E_FLAGS;
    if At(LzEnt, E * ENT + E_NEW) = VHole then
    begin
      From := E_OLD;
      FlagsFrom := E_OLDFLAGS;
      if (At(LzEnt, E * ENT + E_OLD) = VHole) and (PlaceholderSlot(E) >= 0) then
        Fault('the build did not define ' + StrToUnicode(PStr(PtrOf(At(LzEnt, E * ENT + E_KEY)))));
      if IsObject(At(LzEnt, E * ENT + E_WHEN)) then
        Fault('a whenDefined function waits for ' + StrToUnicode(PStr(PtrOf(At(LzEnt, E * ENT + E_KEY)))) +
          ', which the build did not define');
    end;
    if PlaceholderSlot(E) >= 0 then
      DefineOwn(At(LzEnt, E * ENT + E_HOLDER), PStr(PtrOf(At(LzEnt, E * ENT + E_KEY))), At(LzEnt, E * ENT + From),
        Byte(IntOf(At(LzEnt, E * ENT + FlagsFrom))));
    { the embedder's hold keeps this value, whatever the script did to the property }
    KeepHeld(E, At(LzEnt, E * ENT + From));
    Done(E);
  end;
end;

{ group G waits for its build as it did before the build started: what an unfinished build left goes }
procedure ForgetBuild(G: Integer);
var E, I: Integer; L: TValue;
begin
  for E := 0 to Count(LzEnt, ENT) - 1 do
  begin
    if IntOf(At(LzEnt, E * ENT + E_GROUP)) = G then Put(LzEnt, E * ENT + E_NEW, VHole);
    { what it declared on objects it made itself, which nothing reaches: the next build declares its own }
    if IntOf(At(LzEnt, E * ENT + E_BY)) = G then
    begin
      Done(E);
      Put(LzEnt, E * ENT + E_HOLDER, VUndefined);
    end;
  end;
  L := At(LzGrp, G * GRP + G_PRIVATES);
  if IsObject(L) then
    for I := 0 to Count(L, 2) - 1 do PreludePrivGiveBack(IntOf(At(L, I * 2)), IntOf(At(L, I * 2 + 1)));
  Put(LzGrp, G * GRP + G_PRIVATES, VUndefined);
  Put(LzGrp, G * GRP + G_INTRINSICS, VUndefined);
  Put(LzGrp, G * GRP + G_STATE, MkInt(GS_WAITING));
end;

{ group G's build run, unless it has returned already, then its values put in place. False with the exception pending
  when the build threw }
function BuildGroup(AData: Pointer; var ARes: TValue): Boolean;
var G, Jobs: Integer;
begin
  G := Integer(PtrInt(AData));
  if IntOf(At(LzGrp, G * GRP + G_STATE)) <> GS_BUILT then
  begin
    Jobs := PendingJobCount;
    Put(LzGrp, G * GRP + G_STATE, MkInt(GS_RUNNING));
    if not CallValue(At(LzGrp, G * GRP + G_BUILD), VUndefined, nil, 0, ARes) then Exit(False);
    if PendingJobCount <> Jobs then Fault('a build queued a job');
    Put(LzGrp, G * GRP + G_RESULT, ARes);
    Put(LzGrp, G * GRP + G_STATE, MkInt(GS_BUILT));
    { the build is not called again: what it holds can go }
    Put(LzGrp, G * GRP + G_BUILD, VUndefined);
    Put(LzGrp, G * GRP + G_PRIVATES, VUndefined);
  end;
  Commit(G);
  Put(LzGrp, G * GRP + G_STATE, MkInt(GS_DONE));
  ARes := At(LzGrp, G * GRP + G_RESULT);
  Result := True;
end;

{ runs group G's build (once): through RunSetupWork, or Inline as script code (eager mode). Res its result. False
  with the exception pending when it could not start, or (Inline) threw }
function Force(G: Integer; AInline: Boolean; var ARes: TValue): Boolean;
var State, SavedBuilding: Integer; SavedIntrinsics, Ran: Boolean; Msg: TValue;
begin
  State := IntOf(At(LzGrp, G * GRP + G_STATE));
  if State = GS_DONE then
  begin
    ARes := At(LzGrp, G * GRP + G_RESULT);
    Exit(True);
  end;
  if State = GS_RUNNING then Fault('a build needs itself');
  SavedIntrinsics := IntrinsicsInit;
  IntrinsicsInit := At(LzGrp, G * GRP + G_INTRINSIC) = VTrue;
  SavedBuilding := LzBuilding;
  LzBuilding := G + 1;
  { a match the build makes (a prelude's RegExp, a whenDefined function's) records nothing in RegExp.$1 and the
    others, in any realm (a build of another realm's group runs in that realm): in the middle of a run the script would
    see it, and at an install it would differ from what a deferred build leaves }
  RegExpLegacyMute;
  try
    try
      if AInline then
      begin
        Ran := True;
        Result := BuildGroup(Pointer(PtrInt(G)), ARes);
      end
      else Result := RunSetupWork(BuildGroup, Pointer(PtrInt(G)), ARes, Ran);
    except
      on E: Exception do
      begin
        { the system had no memory for it: the run ends here, and the next use builds from the start, or goes on with
          the values when the build had returned }
        if not IsEngineFault(E) and (IntOf(At(LzGrp, G * GRP + G_STATE)) = GS_RUNNING) then ForgetBuild(G);
        raise;
      end;
    end;
  finally
    IntrinsicsInit := SavedIntrinsics;
    LzBuilding := SavedBuilding;
    RegExpLegacyUnmute;
  end;
  if Result then Exit;
  { not started, or (Inline) thrown: the install or the use that wanted it fails, and it waits for the next }
  if not Ran then Exit;
  if AInline then
  begin
    ForgetBuild(G);
    Exit;
  end;
  if ToStringV(Pending, Msg) and IsString(Msg) then Fault('a build threw ' + StrToUnicode(StrOf(Msg)));
  Fault('a build threw');
end;

{ the build entry E waits for, run (once): by a read of its placeholder or by the embedder's hold on it }
function ForceEntry(E: Integer): Boolean;
var G: Integer; R: TValue;
begin
  G := IntOf(At(LzEnt, E * ENT + E_GROUP));
  if IntOf(At(LzGrp, G * GRP + G_STATE)) = GS_RUNNING then
    Fault('a build used ' + StrToUnicode(PStr(PtrOf(At(LzEnt, E * ENT + E_KEY)))) + ' before defining it');
  Result := Force(G, False, R);
end;

function LazyMaterialize(P: PObj; S: Integer): Boolean;
begin
  Result := ForceEntry(EntryOfCell(P, S));
end;

function LazyRunAll: Boolean;
var G, State: Integer; R: TValue;
begin
  Result := True;
  if not Ready then Exit;
  G := 0;
  while G < Count(LzGrp, GRP) do
  begin
    State := IntOf(At(LzGrp, G * GRP + G_STATE));
    if (State = GS_WAITING) or (State = GS_BUILT) then
      if not Force(G, False, R) then Exit(False);
    Inc(G);
  end;
end;

function LazyMark: Integer;
begin
  if Ready then Result := Count(LzGrp, GRP) else Result := 0;
end;

function CreateRealmOrForget(var R: Integer): Boolean;
var Mark: Integer;
begin
  Mark := LazyMark;
  Result := False;
  try
    Result := CreateRealm(R);
  finally
    if not Result then ForgetDroppedRealms(Mark);
  end;
end;

procedure ForgetDroppedRealms(AMark: Integer);
var E: Integer;
begin
  WeakForgetRealms(RealmCount);
  if not Ready then Exit;
  { the entries of the groups since AMark come after those of the groups before it }
  E := Count(LzEnt, ENT);
  while (E > 0) and (IntOf(At(LzEnt, (E - 1) * ENT + E_GROUP)) >= AMark) do Dec(E);
  ArraySetLength(ObjOf(LzEnt), E * ENT);
  ArraySetLength(ObjOf(LzGrp), AMark * GRP);
end;

function LazyFinishInstall(AMark: Integer): Boolean;
var G: Integer; R: TValue;
begin
  Result := True;
  if not LazyEager or not Ready then Exit;
  G := AMark;
  while G < Count(LzGrp, GRP) do
  begin
    if IntOf(At(LzGrp, G * GRP + G_STATE)) = GS_WAITING then
      if not Force(G, True, R) then Exit(False);
    Inc(G);
  end;
end;

{ ---- the natives ---- }

function GroupArg(AArgs: PValue; AArgc, I: Integer; var G: Integer): Boolean;
var V: TValue;
begin
  V := Arg(AArgs, AArgc, I);
  if not IsInt(V) or not Ready or (IntOf(V) < 0) or (IntOf(V) >= Count(LzGrp, GRP)) then
    Fault('not a group');
  G := IntOf(V);
  Result := True;
end;

{ group(build): a new group, its build waiting }
function Lazy_Group(AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean;
var G: Integer;
begin
  if not IsCallable(Arg(AArgs, AArgc, 1)) then Fault('a group needs a build function');
  PushRoot(AArgs[1]);
  EnsureTables;
  G := Count(LzGrp, GRP);
  EnsureElementsCap(ObjOf(LzGrp), (G + 1) * GRP);
  ArrayPush(ObjOf(LzGrp), RootAt(TempTop - 1));
  ArrayPush(ObjOf(LzGrp), VUndefined);
  ArrayPush(ObjOf(LzGrp), MkInt(GS_WAITING));
  ArrayPush(ObjOf(LzGrp), MkBool(IntrinsicsInit));
  ArrayPush(ObjOf(LzGrp), VUndefined);
  ArrayPush(ObjOf(LzGrp), VUndefined);
  PopRoots(1);
  { its place among the realm's registered intrinsics, which those its build registers take }
  AppendIntrinsicRaw(MkInt(G));
  ARes := MkInt(G);
  Result := True;
end;

function LazyAccess(AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean; forward;

{ property(group, object, key, attributes): the property group's build defines on object, a placeholder until then.
  attributes: the property's own (pfWritable 1, pfEnumerable 2, pfConfigurable 4, pfAccessor 8 for one the build
  defines with resolveAccessor) }
function Lazy_Property(AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean;
var G, E, S, Flags: Integer; K: PStr; P: PObj; OldV, F: TValue; OldF: Byte; A: PAccessor;
begin
  GroupArg(AArgs, AArgc, 1, G);
  if not IsObject(Arg(AArgs, AArgc, 2)) or not IsInt(Arg(AArgs, AArgc, 4)) then Fault('property(group, object, key, attributes)');
  { a placeholder of a group that has built would run nothing: its build is done }
  if IntOf(At(LzGrp, G * GRP + G_STATE)) in [GS_BUILT, GS_DONE] then Fault('a property declared for a group that has built');
  if not ToPropKey(Arg(AArgs, AArgc, 3), K) then Exit(False);
  Flags := IntOf(AArgs[4]);
  { configurable, as every property a script can replace: a check that tests attributes without the build (a frozen
    object's, a global declaration's) then answers for the property as it is }
  if (Flags and pfConfigurable) = 0 then Fault('a deferred property must be configurable');
  P := ObjOf(AArgs[2]);
  S := ShapeLookup(P^.Shape, K);
  OldV := VHole;
  OldF := 0;
  if S >= 0 then
  begin
    if LazySlot(P, S) then Fault(StrToUnicode(K) + ' declared twice');
    OldV := GetSlot(P, S);
    OldF := P^.Shape^.PFlags[S];
  end;
  E := Count(LzEnt, ENT);
  PushRoot(AArgs[2]);
  PushRoot(MkPtr(K));
  PushRoot(OldV);
  F := NewNativeFunctionData(LazyAccess, '', 0, UInt32(E));
  PushRoot(F);
  A := NewAccessor(F, F);
  A^.Hdr.Extra := LAZY_PLACEHOLDER;
  PushRoot(MkPtr(A));
  { room for the whole entry first: part of one would put every later entry in the wrong place }
  EnsureElementsCap(ObjOf(LzEnt), (E + 1) * ENT);
  DefineOwn(RootAt(TempTop - 5), PStr(PtrOf(RootAt(TempTop - 4))), RootAt(TempTop - 1),
    pfAccessor or (Flags and (pfEnumerable or pfConfigurable)));
  ArrayPush(ObjOf(LzEnt), RootAt(TempTop - 5));
  ArrayPush(ObjOf(LzEnt), RootAt(TempTop - 4));
  ArrayPush(ObjOf(LzEnt), MkInt(G));
  ArrayPush(ObjOf(LzEnt), MkInt(Flags));
  ArrayPush(ObjOf(LzEnt), RootAt(TempTop - 3));
  ArrayPush(ObjOf(LzEnt), MkInt(OldF));
  ArrayPush(ObjOf(LzEnt), RootAt(TempTop - 1));
  ArrayPush(ObjOf(LzEnt), MkInt(ES_WAITING));
  ArrayPush(ObjOf(LzEnt), VUndefined);
  ArrayPush(ObjOf(LzEnt), VUndefined);
  ArrayPush(ObjOf(LzEnt), VHole);
  ArrayPush(ObjOf(LzEnt), MkInt(LzBuilding - 1));
  PopRoots(5);
  ARes := VUndefined;
  Result := True;
end;

{ the entry of a running build for object O's key K; faults when there is none }
function RunningEntry(O: TValue; K: PStr): Integer;
var E: Integer;
begin
  if Ready then
    for E := 0 to Count(LzEnt, ENT) - 1 do
      if (At(LzEnt, E * ENT + E_HOLDER) = O) and (PStr(PtrOf(At(LzEnt, E * ENT + E_KEY))) = K) and
         (IntOf(At(LzGrp, IntOf(At(LzEnt, E * ENT + E_GROUP)) * GRP + G_STATE)) = GS_RUNNING) then Exit(E);
  Fault('a build defined ' + StrToUnicode(K) + ', which it did not declare');
  Result := -1;
end;

{ entry E's property gets V (an accessor cell when its attributes say so) once the build has returned (Commit) }
procedure ResolveEntry(E: Integer; V: TValue);
begin
  Put(LzEnt, E * ENT + E_NEW, V);
  { whenDefined's functions see the value the build defined, whether the script deleted the property or not }
  Notify(E, V);
end;

{ resolve(object, key, value): a running build's data property }
function Lazy_Resolve(AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean;
var K: PStr; E: Integer;
begin
  if not ToPropKey(Arg(AArgs, AArgc, 2), K) then Exit(False);
  E := RunningEntry(Arg(AArgs, AArgc, 1), K);
  if (IntOf(At(LzEnt, E * ENT + E_FLAGS)) and pfAccessor) <> 0 then Fault(StrToUnicode(K) + ' is an accessor');
  ResolveEntry(E, Arg(AArgs, AArgc, 3));
  ARes := VUndefined;
  Result := True;
end;

{ resolveAccessor(object, key, get, set): a running build's accessor property }
function Lazy_ResolveAccessor(AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean;
var K: PStr; E: Integer; A: PAccessor;
begin
  if not ToPropKey(Arg(AArgs, AArgc, 2), K) then Exit(False);
  E := RunningEntry(Arg(AArgs, AArgc, 1), K);
  if (IntOf(At(LzEnt, E * ENT + E_FLAGS)) and pfAccessor) = 0 then Fault(StrToUnicode(K) + ' is a data property');
  A := NewAccessor(Arg(AArgs, AArgc, 3), Arg(AArgs, AArgc, 4));
  ResolveEntry(E, MkPtr(A));
  ARes := VUndefined;
  Result := True;
end;

{ force(group): the group built (once), its build's result }
function Lazy_Force(AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean;
var G: Integer;
begin
  GroupArg(AArgs, AArgc, 1, G);
  Result := Force(G, False, ARes);
end;

function LazyAccessor(O: PObj): Boolean;
begin
  Result := O^.Native = Pointer(@LazyAccess);
end;

{ a placeholder's getter (no argument) and setter (one): the build, then the property read or written on the
  object that holds it, the receiver this }
function LazyAccess(AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean;
var E, G: Integer; K: PStr; Ok: Boolean;
begin
  E := Integer(NativeData);
  G := IntOf(At(LzEnt, E * ENT + E_GROUP));
  K := PStr(PtrOf(At(LzEnt, E * ENT + E_KEY)));
  if IntOf(At(LzGrp, G * GRP + G_STATE)) = GS_RUNNING then
    Fault('a build used ' + StrToUnicode(K) + ' before defining it');
  PushRoot(AArgs[0]);
  if AArgc > 0 then PushRoot(AArgs[1]) else PushRoot(VUndefined);
  if not Force(G, False, ARes) then begin PopRoots(2); Exit(False); end;
  K := PStr(PtrOf(At(LzEnt, E * ENT + E_KEY)));
  if AArgc = 0 then
    Result := GetFromObject(ObjOf(At(LzEnt, E * ENT + E_HOLDER)), K, RootAt(TempTop - 2), ARes)
  else
  begin
    Result := SetWithReceiver(At(LzEnt, E * ENT + E_HOLDER), K, RootAt(TempTop - 1), RootAt(TempTop - 2), Ok);
    { the VM's set paths meet a placeholder before its setter and set the built property themselves, refusing as
      they refuse; a refusal here could not be the caller's (silent when it is not strict) }
    if Result and not Ok then Fault('a refused set reached the placeholder of ' + StrToUnicode(K));
    ARes := VUndefined;
  end;
  PopRoots(2);
end;

{ whenDefined(object, key, f): true when object's key is a placeholder, and then f is called with the value its build
  defines, inside the build (f may use only what its prelude captured); false otherwise, f not called }
function Lazy_WhenDefined(AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean;
var K: PStr; P: PObj; S, E: Integer; Fns: TValue;
begin
  ARes := VFalse;
  Result := True;
  if not IsObject(Arg(AArgs, AArgc, 1)) or not IsCallable(Arg(AArgs, AArgc, 3)) then Fault('whenDefined(object, key, f)');
  if not ToPropKey(Arg(AArgs, AArgc, 2), K) then Exit(False);
  P := ObjOf(AArgs[1]);
  S := ShapeLookup(P^.Shape, K);
  if (S < 0) or not LazySlot(P, S) then Exit;
  E := EntryOfCell(P, S);
  if IntOf(At(LzEnt, E * ENT + E_STATE)) <> ES_WAITING then Exit;
  PushRoot(AArgs[3]);
  Fns := At(LzEnt, E * ENT + E_WHEN);
  if not IsObject(Fns) then
  begin
    Fns := MkPtr(NewArray(0, 2));
    Put(LzEnt, E * ENT + E_WHEN, Fns);
  end;
  ArrayPush(ObjOf(Fns), RootAt(TempTop - 1));
  PopRoots(1);
  ARes := VTrue;
end;

{ ---- an embedder's holds ---- }

{ hold I of this engine }
function MakeHold(I: Integer): TLazyHold;
begin
  Result.Engine := LzSerial;
  Result.Index := I;
end;

function LazyHold(O: TValue; K: PStr; var H: TLazyHold): Boolean;
var P: PObj; S, E: Integer; V: TValue;
begin
  if not IsObject(O) then
    raise EArgumentException.Create('LazyHold: ' + string(StrToUnicode(K)) + ' of a value that is not an object');
  PushRoot(O);
  PushRoot(MkPtr(K));
  EnsureTables;
  O := RootAt(TempTop - 2);
  K := PStr(PtrOf(RootAt(TempTop - 1)));
  E := -1;
  P := ObjOf(O);
  S := ShapeLookup(P^.Shape, K);
  if (S >= 0) and LazySlot(P, S) then
  begin
    E := EntryOfCell(P, S);
    if IntOf(At(LzEnt, E * ENT + E_STATE)) <> ES_WAITING then E := -1;
  end;
  if E >= 0 then
  begin
    PopRoots(2);
    if (IntOf(At(LzEnt, E * ENT + E_FLAGS)) and pfAccessor) <> 0 then
      raise EArgumentException.Create('LazyHold: ' + string(StrToUnicode(K)) + ' is a deferred accessor');
    { held already: the same hold }
    if IsInt(At(LzEnt, E * ENT + E_HOLD)) then
    begin
      H := MakeHold(IntOf(At(LzEnt, E * ENT + E_HOLD)));
      Exit(True);
    end;
    H := MakeHold(Count(LzHeld, HLD));
    ArrayPush(ObjOf(LzHeld), MkInt(E));
    ArrayPush(ObjOf(LzHeld), VUndefined);
    Put(LzEnt, E * ENT + E_HOLD, MkInt(H.Index));
    Exit(True);
  end;
  { not deferred, or no such property: its value now }
  V := VUndefined;
  Result := GetV(O, K, V);
  PopRoots(2);
  if not Result then Exit;
  PushRoot(V);
  H := MakeHold(Count(LzHeld, HLD));
  ArrayPush(ObjOf(LzHeld), MkInt(-1));
  ArrayPush(ObjOf(LzHeld), RootAt(TempTop - 1));
  PopRoots(1);
end;

function LazyHeld(const H: TLazyHold; var V: TValue): Boolean;
var E, N: Integer; Serial: Int64; Ours: Boolean;
begin
  { Ready first: it numbers this engine (LzSerial) when nothing has used its tables yet. Each threadvar is read in a
    statement of its own (Core patterns, Thread Variables on Hot Paths) }
  Ours := Ready;
  if Ours then
  begin
    Serial := LzSerial;
    Ours := H.Engine = Serial;
  end;
  if Ours then
  begin
    N := Count(LzHeld, HLD);
    Ours := (H.Index >= 0) and (H.Index < N);
  end;
  if not Ours then
    raise EArgumentOutOfRangeException.Create('LazyHeld: not a hold of this engine');
  E := IntOf(At(LzHeld, H.Index * HLD + H_ENTRY));
  if (E >= 0) and not ForceEntry(E) then Exit(False);
  V := At(LzHeld, H.Index * HLD + H_VALUE);
  Result := True;
end;

function LazyAddIntrinsic(V: TValue): Boolean;
var L: TValue;
begin
  if LzBuilding = 0 then Exit(False);
  PushRoot(V);
  L := At(LzGrp, (LzBuilding - 1) * GRP + G_INTRINSICS);
  if not IsObject(L) then
  begin
    L := MkPtr(NewArray(0, 16));
    Put(LzGrp, (LzBuilding - 1) * GRP + G_INTRINSICS, L);
  end;
  ArrayPush(ObjOf(L), RootAt(TempTop - 1));
  PopRoots(1);
  Result := True;
end;

procedure LazyNotePrivate(AIndex, ARealm: Integer);
var L: TValue; N: Integer;
begin
  if LzBuilding = 0 then Exit;
  L := At(LzGrp, (LzBuilding - 1) * GRP + G_PRIVATES);
  if not IsObject(L) then
  begin
    L := MkPtr(NewArray(0, 32));
    Put(LzGrp, (LzBuilding - 1) * GRP + G_PRIVATES, L);
  end;
  { room for both first: a name without its realm would be no name }
  N := Integer(ObjOf(L)^.Elements^.Len);
  EnsureElementsCap(ObjOf(L), N + 2);
  L := At(LzGrp, (LzBuilding - 1) * GRP + G_PRIVATES);
  ArrayPush(ObjOf(L), MkInt(AIndex));
  ArrayPush(ObjOf(L), MkInt(ARealm));
end;

function LazyMapIntrinsic(AGF, AGT: Integer; V: TValue; var R: TValue): Boolean;
var L, Tmp: TValue; K: Integer;
begin
  Result := False;
  if not Ready then Exit;
  L := At(LzGrp, AGF * GRP + G_INTRINSICS);
  if not IsObject(L) then Exit;
  K := 0;
  while (K < Integer(ObjOf(L)^.Elements^.Len)) and (ObjOf(L)^.Elements^.Data[K] <> V) do Inc(K);
  if K >= Integer(ObjOf(L)^.Elements^.Len) then Exit;
  { the other realm's build, run now when it has not: the same class is its K-th }
  if not Force(AGT, False, Tmp) then
  begin
    Pending := VUndefined;
    Exit;
  end;
  L := At(LzGrp, AGT * GRP + G_INTRINSICS);
  if not IsObject(L) or (K >= Integer(ObjOf(L)^.Elements^.Len)) then Exit;
  R := ObjOf(L)^.Elements^.Data[K];
  Result := True;
end;

function LazyNatives: TValue;
begin
  PushRoot(MkPtr(NewPlainObject(ObjectProto, 8)));
  DefineNative(RootAt(TempTop - 1), 'group', Lazy_Group, 1);
  DefineNative(RootAt(TempTop - 1), 'property', Lazy_Property, 4);
  DefineNative(RootAt(TempTop - 1), 'resolve', Lazy_Resolve, 3);
  DefineNative(RootAt(TempTop - 1), 'resolveAccessor', Lazy_ResolveAccessor, 4);
  DefineNative(RootAt(TempTop - 1), 'force', Lazy_Force, 1);
  DefineNative(RootAt(TempTop - 1), 'whenDefined', Lazy_WhenDefined, 3);
  Result := RootAt(TempTop - 1);
  PopRoots(1);
end;

initialization
  {$I Goccia.LazySetup.ThreadState.inc}

end.
