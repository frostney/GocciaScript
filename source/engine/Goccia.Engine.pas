unit Goccia.Engine;
{ An engine's set-up and end, on the thread that runs it.

  Every piece of engine state (heap, atoms, shapes, stacks, builtins, the job
  queue) is a threadvar, so a thread that calls EngineInit has an engine of
  its own and shares nothing with the others: values never cross threads.
  EngineInit is for a thread that has none; TGocciaEngine (Goccia.Embed) gives
  a thread several, by swapping the threadvars (Goccia.EngineSwitch).
  With FPC's native ELF TLS (the -dtls_threadvars toolchain) a threadvar costs
  about what a global does: single-thread runs execute 0-0.7% more
  instructions than with globals. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}

interface

uses
  Classes,
  Math,
  SysUtils,

  Goccia.Core,
  Goccia.Instructions,
  Goccia.VM;

var
  { the nursery an engine gets when its host names none (TGocciaEngine, EngineInit without one). GOCCIA_NURSERY_KB
    (or GOCCIA_NURSERY_MB) sets it for every host at start-up, the test runner's engines included, so a GC stress
    run collects where it means to. WebAssembly uses a smaller default so each fresh instance does not commit 8 MB of
    linear memory for short runs while still fitting set-up without a collection during it. }
  {$IFDEF CPUWASM}
  EngineNurseryBytes: SizeInt = 1 * 1024 * 1024;
  {$ELSE}
  EngineNurseryBytes: SizeInt = 8 * 1024 * 1024;
  {$ENDIF}
{ builds this thread's engine, which must have none: heap, VM, builtins and the JS preludes; NurseryBytes 0 EngineNurseryBytes }
procedure EngineInit(ANurseryBytes: SizeInt = 0);
{ a realm's intrinsics and global object (the builtins' Init procedures, after HeapInit and VMInit) }
procedure InitIntrinsics;
{ frees this thread's engine; values, templates and closures from it are invalid afterwards }
procedure EngineDone;
{ the per-thread part of EngineInit, for an engine cloned into this thread (Goccia.Clone, ADR 0274): the floating-point
  masks, the stacks and stack guard, the JIT's state, the engine's lazy set-up number and the time origin; EngineAttachedVars lists the threadvars it
  sets, which an engine image leaves out }
procedure EngineAttachClone;
{ the deterministic profile's clocks and time zone for this thread's engine, and performance's time origin under them
  (Goccia.HostEnvironment) }
procedure UseDeterministicClocks;
function EngineAttachedVars: TArray<Pointer>;
{ parses, compiles and runs Source as a script, then the microtasks and async waits it left; Err gets an uncaught
  error's message. AAwaitsNotify as in RunHostLoop: another thread may notify the waits (test262's agents). }
function EngineRunScript(const ASource, AFileName: UnicodeString; var AErr: UnicodeString;
  AAwaitsNotify: Boolean = False): Boolean;

implementation

uses
  Goccia.ArrayProto,
  Goccia.Atomics,
  Goccia.Builtins,
  Goccia.Builtins2,
  Goccia.Builtins3,
  Goccia.Builtins4,
  Goccia.Builtins5,
  Goccia.Date,
  Goccia.Disposal,
  Goccia.EngineFault,
  Goccia.EngineSwitch,
  Goccia.Eval,
  Goccia.HostEnvironment,
  Goccia.Intl,
  Goccia.IterHelpers,
  Goccia.JSON,
  Goccia.Lazy,
  Goccia.LazySetup,
  Goccia.Modules,
  Goccia.ObjModel,
  Goccia.Promise,
  Goccia.RegExpV,
  Goccia.ShadowRealm,
  Goccia.Shared,
  Goccia.Temporal,
  Goccia.Temporal.Calendar,
  Goccia.ThreadState,
  Goccia.Typed,
  Goccia.TypedArrays,
  Goccia.Weak;

procedure EngineInit(ANurseryBytes: SizeInt);
begin
  { (one that TGocciaEngine is making is current already, and one that is saved would come back over this one) }
  if ThreadHasEngine or ((EnginesOnThread > 0) and (CurrentEngine = nil)) then
    raise Exception.Create('This thread has an engine: end it, or make both with TGocciaEngine');
  { a clone that follows this engine on the thread clears what its teardown leaves (Goccia.Clone) }
  MarkThreadHadEngine;
  { JS arithmetic produces NaN and Infinity instead of trapping; the masks are per thread, and a new thread
    starts with the exceptions enabled }
  SetExceptionMask([exInvalidOp, exDenormalized, exZeroDivide, exOverflow, exUnderflow, exPrecision]);
  if ANurseryBytes <= 0 then ANurseryBytes := EngineNurseryBytes;
  HeapInit(ANurseryBytes);
  VMInit;
  InitIntrinsics;
  { performance's time origin: the system's clocks (a host that mocks or provides them takes it again) }
  HostClock := nil;
  TimeOriginInit;
end;

procedure EngineAttachClone;
begin
  SetExceptionMask([exInvalidOp, exDenormalized, exZeroDivide, exOverflow, exUnderflow, exPrecision]);
  HeapAttachClone;
  VMAttachClone;
  LazyAttachClone;
  TimeOriginInit;
end;

procedure UseDeterministicClocks;
begin
  HostClock := TGocciaHostEnvironment.DeterministicTime;
  TimeZoneOverride := TGocciaHostEnvironment.DeterministicTimeZone;
  TimeOriginInit;
end;

function EngineAttachedVars: TArray<Pointer>;
begin
  Result := Concat(HeapAttachedVars, VMAttachedVars, LazyAttachedVars);
end;

procedure InitIntrinsics;
var WasBlocked, WasInitializing, OwnShapes: Boolean; Refusals: Int64;
begin
  Refusals := MemoryRefusalCount;
  WasBlocked := BeginJitSetup;
  WasInitializing := IntrinsicsInit;
  IntrinsicsInit := True;
  OwnShapes := ShapesOwnBegin;
  try
    try
      InitBuiltins;
      InitBuiltins2;
      InitRegExp;
      InitEval;
      InitPromise;
      InitBuiltins3;
      InitBuiltins4;
      InitAtomics;
      InitObjModel;
      InitArrayProto;
      InitIterHelpers;
      InitTypedArrays;
      InitDisposal;
      InitModules;
      InitBuiltins5;
      InitTemporal;
      InitJSON;
      InitDate;
      InitIntl;
      InitShadowRealm;
      RecordTypedArrayGuard;
    except
      on E: Exception do
      begin
        { a prelude the memory limit refused ends its installer with a plain Exception: the limit is smaller than the
          set-up, which the host reports as a spent limit (EMemoryLimitSetup) }
        if (HeapCeiling > 0) and (MemoryRefusalCount <> Refusals) and not IsEngineFault(E) then
          raise EMemoryLimitSetup.Create(UTF8Encode(SetupMemoryLimitMessage));
        raise;
      end;
    end;
  finally
    IntrinsicsInit := WasInitializing;
    ShapesOwnEnd(OwnShapes);
    EndJitSetup(WasBlocked);
  end;
  RealmInitProc := @InitIntrinsics;
  { tenure the realm's intrinsics: one minor collection moves every survivor of set-up to the old space, so the
    threadvars that hold intrinsics (MapIterNextFn and the rest AddRoot registers) never point into the nursery
    while a script runs. Left young, an intrinsic moved at the script's first collection, and a native that copied
    one into a local before an allocation went on with a forwarding cell (`iterator.next is not a function`). A
    --gc-stress run collected during set-up and so never saw it; with this every run starts as one did. }
  CollectMinor;
  { a refusal the set-up's last steps met, still waiting for a back edge or call, would reach the host's first call
    or the script's first line: it is the set-up's too }
  if (HeapCeiling > 0) and (MemoryRefusalCount <> Refusals) and MemoryRefusalOutstanding then
    raise EMemoryLimitSetup.Create(UTF8Encode(SetupMemoryLimitMessage));
end;

procedure EngineDone;
begin
  WeakDone;
  ModulesDone;
  VMDone;
  { a SharedArrayBuffer the heap still holds gives its block reference back (another engine may share it) }
  SharedDone;
  ExternalBuffersDone;
  HeapDone;
  FreeAllTemplates;
  FreeLazySources;
  RegExpDone;
  FreeLunisolarCaches;
end;

function EngineRunScript(const ASource, AFileName: UnicodeString; var AErr: UnicodeString;
  AAwaitsNotify: Boolean): Boolean;
var T: PFuncTemplate; S: TValue;
begin
  AErr := '';
  if not ParseAndCompile(ASource, AFileName, False, T, AErr, 1) then Exit(False);
  Result := RunScript(T) and RunMicrotasks and RunHostLoop(AAwaitsNotify);
  if not Result then
  begin
    if ToStringV(Pending, S) and IsString(S) then AErr := StrToUnicode(StrOf(S)) else AErr := 'uncaught exception';
    Pending := VUndefined;
  end;
end;

{ GOCCIA_NURSERY_KB / GOCCIA_NURSERY_MB: the GC stress nursery, read once for the whole process. A value that is not
  a number, not positive, or a size SizeInt cannot hold (a 32-bit build's 2 GB) leaves the default }
procedure ReadNurseryEnvironment;
var N: Int64;
begin
  N := StrToInt64Def(GetEnvironmentVariable('GOCCIA_NURSERY_KB'), 0);
  if (N > 0) and (N <= High(SizeInt) div 1024) then
  begin
    EngineNurseryBytes := N * 1024;
    Exit;
  end;
  N := StrToInt64Def(GetEnvironmentVariable('GOCCIA_NURSERY_MB'), 0);
  if (N > 0) and (N <= High(SizeInt) div (1024 * 1024)) then EngineNurseryBytes := N * 1024 * 1024;
end;

{ GOCCIA_GC_VERIFY: any value but the empty string verifies the heap around every collection (Goccia.Core GCVerify),
  as goccia's --gc-verify does, read once for the whole process, so every host's engines take it, GocciaTestRunner's
  in scripts/engine/gcstress-tests.py and the test262 host's among them }
procedure ReadGCVerifyEnvironment;
begin
  if GetEnvironmentVariable('GOCCIA_GC_VERIFY') <> '' then GCVerify := True;
end;

initialization
  ReadNurseryEnvironment;
  ReadGCVerifyEnvironment;

end.
