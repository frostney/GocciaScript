unit Goccia.NativeLimits;

{$I Goccia.inc}

interface

uses
  SysUtils;

const
  MAX_NATIVE_DATA_DEPTH = 256;
  // The most one native allocation may ask for on this target. FPC works out
  // a dynamic array's or string's size, its header included, in SizeInt, so
  // on a 32-bit target a larger byte count wraps to a small allocation
  // instead of failing. The margin covers the header.
  MAX_NATIVE_ALLOCATION_BYTES = Int64(High(SizeInt)) - 65536;

procedure EnterNativeDataDepth(const AOperation: string = '');
procedure LeaveNativeDataDepth;
{ A unit of native work charged to the run through NativeWorkHook, which the
  engine installs for as long as the thread has a VM (Goccia.VM,
  PollInstructionUnits): it observes the run's deadline, its instruction
  budget, a memory refusal and a host's abort. When the hook refuses, it raises
  ENativeWorkStopped with the engine's error pending: the uncatchable abort of
  a spent limit or a host's cancellation, or the catchable RangeError of a
  memory refusal; the native then returns False and throws nothing else
  (ENativeWorkStopped). A thread with no VM
  has no run, so there it checks nothing. }
procedure CheckNativeWork;
{ CheckNativeWork without a charge: the deadline, a budget another engine
  spent and a host's abort, for a pass over a whole input or tree that every
  parse makes, so that the run's instruction count stays what the parse
  itself charges. }
procedure CheckNativeLimits;
function CheckedNativeByteSize(const AElementCount,
  AElementSize: Int64): Int64;
procedure ReserveNativeBytes(const ABytes: Int64);
procedure ReleaseNativeBytes(const ABytes: Int64);
{ Goccia.StringJoin's gate: before a native join allocates ABytes, for its tables or
  its result, raises ENativeMemoryLimit "Invalid string length" for a result
  no string can hold (TOO_LONG_RESULT_BYTES). }
procedure CheckStringResultBytes(const ABytes: Int64);
{ Goccia.StringJoin's charge: reserves ABytes when positive, as ReserveNativeBytes
  does, with its catchable RangeError when they do not fit, and releases
  -ABytes when negative. }
procedure ChargeJoinBytes(const ABytes: Int64);

type
  { The engine's ledger for native bytes: AReserve charges ABytes,
    False refusing them; otherwise it releases them. While a thread has
    one, a refusal raises ENativeMemoryLimit for that engine to throw. }
  TNativeBytesHook = function(const ABytes: Int64;
    const AReserve: Boolean): Boolean;
  ENativeMemoryLimit = class(Exception);
  { The nesting guard's refusal, for the engine to throw as a RangeError. }
  ENativeDepthLimit = class(Exception);
  { The engine's charge for native work: AUnits of it counted against the
    run's limits. False leaves the engine's error pending: a limit's or a
    host's cancellation that ends the run, or a catchable RangeError when a
    memory limit refusal is delivered there. }
  TNativeWorkHook = function(const AUnits: QWord): Boolean;
  { CheckNativeWork's refusal under a TNativeWorkHook: the engine's error is
    pending (see TNativeWorkHook), and the native returns False without
    throwing anything else, so that error is what the script sees. }
  ENativeWorkStopped = class(Exception);
  { The engine's wait for an event another thread sets: up to
    ATimeoutMilliseconds for AEvent, which a host's abort of the run also
    sets. False once the host has aborted the run, then without waiting. }
  TNativeWaitHook = function(const AEvent: PRTLEvent;
    const ATimeoutMilliseconds: Cardinal): Boolean;
  { The engine's look at the run's limits from the work that reads a source
    before it runs: True once the run is to stop (its deadline has passed,
    its host has asked through its abort handle, or an abort is recorded),
    with that abort recorded for the engine to report. }
  TCompileLimitHook = function: Boolean;
  { CheckCompileLimits's refusal: the run's limits stopped it while a source
    was transformed, parsed or compiled. The engine reports the run's abort
    (the timeout, or the host's cancellation), not this exception's message;
    a handler that catches every exception lets this one through. }
  ECompileStopped = class(Exception);

const
  { The steps between two looks at the run's limits (CheckCompileLimits):
    tokens the parser or the pre-parser takes, characters a long token or
    comment holds, statements and expressions the compiler compiles or a
    pass over the tree visits, instructions a pass over the code reads,
    constructs and characters the JSX transform copies. }
  COMPILE_LIMIT_STEPS = 1024;

threadvar
  { thread-owned: the embedder's native memory charge, set on the thread before or after its engine exists }
  NativeBytesHook: TNativeBytesHook;
  { Set by the engine (Goccia.VM) for the life of the thread's VM: what
    CheckNativeWork charges. }
  NativeWorkHook: TNativeWorkHook;
  { Set by the engine (Goccia.VM) for the life of the thread's VM: how
    WaitForNativeEvent waits. }
  NativeWaitHook: TNativeWaitHook;
  { Set by the engine (Goccia.VM) for the life of the thread's VM: what
    CheckCompileLimits asks. }
  CompileLimitHook: TCompileLimitHook;

{ The look at the run's limits that the JSX transform, the lexer, the
  parser, the pre-parser and the compiler take every COMPILE_LIMIT_STEPS
  steps: each step decrements ACountdown, and the step that takes it to 0
  calls this, which starts the next count. Raises ECompileStopped once the
  run is to stop (CompileLimitHook). A thread with no VM has no run, so
  there it checks nothing. }
procedure CheckCompileLimits(var ACountdown: Integer);
{ CheckCompileLimits's look taken now, with no countdown: at a step that
  is costly enough to look at each time (a search of a list as long as the
  source, a class element), and as the step a pass over a whole text or a
  conversion takes when it belongs to a compile (Goccia.TextSemantics TTextPassStep,
  Goccia.BigInteger TBigIntegerStep, Goccia.RegExp.Compiler TRegExpCompileStep). }
procedure CheckCompileLimitsNow;

{ Waits up to ATimeoutMilliseconds for AEvent, set by a thread the caller
  waits for, through NativeWaitHook: a host's abort of the run wakes the
  wait and makes it False, and no wait starts after it. AEvent nil only
  asks. A thread with no VM has no run, so there it waits for AEvent alone
  and is always True. }
function WaitForNativeEvent(const AEvent: PRTLEvent;
  const ATimeoutMilliseconds: Cardinal): Boolean;

implementation

uses
  Goccia.Error.Messages,
  Goccia.Error.Suggestions,
  Goccia.StringJoin,
  Goccia.ThreadState;

{ FPC 3.3.1 writes a call of a procedural threadvar as a direct call of the variable in its GNU assembler output
  (`call U_$...`, for the AFL build, -Aas): called through a local copy, it is called through a register }
function CallNativeBytesHook(const ABytes: Int64; const AReserve: Boolean): Boolean;
var H: TNativeBytesHook;
begin
  H := NativeBytesHook;
  Result := H(ABytes, AReserve);
end;


threadvar
  GNativeDataDepth: Integer;

procedure EnterNativeDataDepth(const AOperation: string);
begin
  Inc(GNativeDataDepth);
  try
    if GNativeDataDepth > MAX_NATIVE_DATA_DEPTH then
    begin
      raise ENativeDepthLimit.Create(SErrorMaxCallStackExceeded);
    end;
    CheckNativeWork;
  except
    Dec(GNativeDataDepth);
    raise;
  end;
end;

procedure LeaveNativeDataDepth;
begin
  if GNativeDataDepth > 0 then
    Dec(GNativeDataDepth);
end;

function WaitForNativeEvent(const AEvent: PRTLEvent;
  const ATimeoutMilliseconds: Cardinal): Boolean;
var
  H: TNativeWaitHook;
begin
  { one threadvar read, and the call through the local copy }
  H := NativeWaitHook;
  if Assigned(H) then
    Exit(H(AEvent, ATimeoutMilliseconds));
  if (AEvent <> nil) and (ATimeoutMilliseconds > 0) then
    RTLEventWaitFor(AEvent, ATimeoutMilliseconds);
  Result := True;
end;

{ the work hook with AUnits units: CheckNativeWork's and CheckNativeLimits'
  one body }
procedure PollNativeWork(const AUnits: QWord);
var
  H: TNativeWorkHook;
begin
  { one threadvar read, and the call through the local copy }
  H := NativeWorkHook;
  if Assigned(H) and not H(AUnits) then
    raise ENativeWorkStopped.Create('native work stopped by the run''s limits');
end;

procedure CheckNativeWork;
begin
  PollNativeWork(1);
end;

procedure CheckNativeLimits;
begin
  PollNativeWork(0);
end;

procedure CheckCompileLimits(var ACountdown: Integer);
var
  H: TCompileLimitHook;
begin
  ACountdown := COMPILE_LIMIT_STEPS;
  { one threadvar read, and the call through the local copy }
  H := CompileLimitHook;
  if Assigned(H) and H() then
    raise ECompileStopped.Create('the run''s limits stopped its compile');
end;

procedure CheckCompileLimitsNow;
var
  Countdown: Integer;
begin
  Countdown := 0;
  CheckCompileLimits(Countdown);
end;

function CheckedNativeByteSize(const AElementCount,
  AElementSize: Int64): Int64;
begin
  if (AElementCount < 0) or (AElementSize < 0) or
     ((AElementSize > 0) and
      (AElementCount > MAX_NATIVE_ALLOCATION_BYTES div AElementSize)) then
    raise ENativeMemoryLimit.Create(SErrorMemoryLimitExceeded);
  Result := AElementCount * AElementSize;
end;

procedure ReserveNativeBytes(const ABytes: Int64);
begin
  if ABytes <= 0 then
    Exit;
  if Assigned(NativeBytesHook) and not CallNativeBytesHook(ABytes, True) then
    raise ENativeMemoryLimit.Create(SErrorMemoryLimitExceeded);
end;

procedure ReleaseNativeBytes(const ABytes: Int64);
begin
  if Assigned(NativeBytesHook) and (ABytes > 0) then
    CallNativeBytesHook(ABytes, False);
end;

procedure CheckStringResultBytes(const ABytes: Int64);
begin
  if ABytes = TOO_LONG_RESULT_BYTES then
    raise ENativeMemoryLimit.Create(SErrorInvalidStringLength);
end;

procedure ChargeJoinBytes(const ABytes: Int64);
begin
  if ABytes > 0 then
    ReserveNativeBytes(ABytes)
  else if ABytes < 0 then
    ReleaseNativeBytes(-ABytes);
end;

initialization
  {$I Goccia.NativeLimits.ThreadState.inc}

end.
