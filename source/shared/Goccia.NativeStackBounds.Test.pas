program Goccia.NativeStackBounds.Test;

{$I Goccia.inc}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  {$IFDEF LINUX}BaseUnix,{$ENDIF}
  Classes,
  SysUtils,

  Goccia.NativeStackBounds,
  TestingPascalLibrary,
  Goccia.ThreadLaunch;

const
  { larger than the main thread's stack on every target: 8 MiB on Linux and macOS as a rule, and the 16 MiB reserve
    Free Pascal gives a Windows executable }
  THREAD_STACK = 64 * 1024 * 1024;
  { what the thread's size and what it can use may differ by: guard pages, and what it used before its Execute }
  THREAD_STACK_TOLERANCE = 1024 * 1024;

type
  TNativeStackBoundsTests = class(TTestSuite)
  private
    procedure TestAThreadsBoundsHoldItsWholeStack;
    procedure TestAThreadCanUseItsStackDownToTheLimit;
    procedure TestAStackAboveDoesNotHoldTheCaller;
    procedure TestTheLimitsOfAStackAboveAreNotKept;
    {$IFDEF LINUX}
    procedure TestTheMainThreadsBoundsWithoutTheMemoryMap;
    {$ENDIF}
  public
    procedure SetupTests; override;
  end;

  { a thread on a stack of THREAD_STACK bytes that reads its bounds and then recurses down to its NativeStackLimit }
  TStackThread = class(TThread)
  private
    FLow: NativeUInt;
    FSize: NativeUInt;
    FRTLLow: NativeUInt;
    FFound: Boolean;
    FLimit: NativeUInt;
    FUsed: NativeUInt;
  protected
    procedure Execute; override;
  end;

{ the lowest address a recursion that fills its frames reached; it stops four frames above ALimit }
function DeepestPosition(const ALimit: NativeUInt): NativeUInt;
const
  FRAME_BYTES = 4096;
var
  Frame: array[0..FRAME_BYTES - 1] of Byte;
begin
  FillChar(Frame, SizeOf(Frame), 1);
  Result := NativeStackPosition;
  if Result - ALimit > 4 * FRAME_BYTES then
    Result := DeepestPosition(ALimit);
  { read after the call, so that the frame is there while the call runs }
  if Frame[Result mod FRAME_BYTES] <> 1 then
    Result := High(NativeUInt);
end;

procedure TStackThread.Execute;
var
  Deepest: NativeUInt;
begin
  FFound := TryGetThreadStackBounds(FLow, FSize);
  FRTLLow := NativeUInt(StackBottom);
  FLimit := NativeStackLimit;
  { 0 when the bounds do not hold this frame: nothing would end the recursion }
  if FLimit <> 0 then
  begin
    Deepest := DeepestPosition(FLimit);
    if Deepest < NativeStackPosition then
      FUsed := NativeStackPosition - Deepest;
  end;
end;

function RanStackThread: TStackThread;
begin
  Result := TStackThread.Create(True, THREAD_STACK);
  LaunchThread(Result);
  JoinThread(Result);
end;

{ Without stack checking the bounds are the thread's whole stack. A development build of this program checks the stack
  and raises EStackOverflow past the RTL's StackBottom, so its bounds never reach below that (they never use it on
  Darwin). }
procedure TNativeStackBoundsTests.TestAThreadsBoundsHoldItsWholeStack;
var
  Thread: TStackThread;
begin
  Thread := RanStackThread;
  try
    Expect<Boolean>(Thread.FFound).ToBe(True);
    {$IF DEFINED(PRODUCTION) OR DEFINED(DARWIN)}
    Expect<Boolean>(Thread.FSize >= THREAD_STACK - THREAD_STACK_TOLERANCE).ToBe(True);
    {$ELSE}
    Expect<Boolean>(Thread.FLow >= Thread.FRTLLow).ToBe(True);
    {$IFEND}
  finally
    Thread.Free;
  end;
end;

{ the bounds name memory the thread can use: a bottom below its stack ends this program }
procedure TNativeStackBoundsTests.TestAThreadCanUseItsStackDownToTheLimit;
var
  Thread: TStackThread;
begin
  Thread := RanStackThread;
  try
    Expect<Boolean>(Thread.FLimit <> 0).ToBe(True);
    Expect<Boolean>(Thread.FUsed + NATIVE_STACK_RESERVE + THREAD_STACK_TOLERANCE >= Thread.FSize).ToBe(True);
  finally
    Thread.Free;
  end;
end;

{ the distance to a stack further up wraps, which a development build must not take for an error }
procedure TNativeStackBoundsTests.TestAStackAboveDoesNotHoldTheCaller;
var
  Here: TNativeStack;
begin
  Here := FindNativeStack;
  Expect<Boolean>(RunsOffNativeStack(Here.Low, Here.High)).ToBe(False);
  Expect<Boolean>(RunsOffNativeStack(Here.High, Here.High + SMALLEST_NATIVE_STACK)).ToBe(True);
end;

{ on 32-bit targets too, where the distance to a stack further up is a negative number }
procedure TNativeStackBoundsTests.TestTheLimitsOfAStackAboveAreNotKept;
var
  Here, Above: TNativeStack;
begin
  Here := FindNativeStack;
  Above := Here;
  Above.Low := Here.High;
  Above.Bottom := Here.High;
  Above.High := Here.High + SMALLEST_NATIVE_STACK;
  UseNativeStack(Above);
  RefreshNativeStack;
  Expect<Boolean>(NativeStackLimitsNow.Bottom = Here.Bottom).ToBe(True);
  { its own stays as it was found }
  UseNativeStack(Here);
  RefreshNativeStack;
  Expect<Boolean>(NativeStackLimitsNow.Size = Here.High - Here.Bottom).ToBe(True);
end;

{$IFDEF LINUX}
{ A program that may open no file cannot read /proc/self/maps, as where there is no /proc. The runtime library's bounds
  would not do: it takes the top of the stack from the first frame it saw. }
procedure TNativeStackBoundsTests.TestTheMainThreadsBoundsWithoutTheMemoryMap;
const
  RLIMIT_NOFILE = 7;
var
  Listed, Unlisted: TNativeStack;
  Files, None: TRLimit;
begin
  Listed := FindNativeStack;
  Expect<Integer>(FpGetRLimit(RLIMIT_NOFILE, @Files)).ToBe(0);
  None := Files;
  None.rlim_cur := 0;
  Expect<Integer>(FpSetRLimit(RLIMIT_NOFILE, @None)).ToBe(0);
  try
    Unlisted := FindNativeStack;
  finally
    FpSetRLimit(RLIMIT_NOFILE, @Files);
  end;
  Expect<Boolean>(Listed.Kind = nskThread).ToBe(True);
  Expect<Boolean>(Unlisted.Kind = nskThread).ToBe(True);
  Expect<Boolean>(Unlisted.High = Listed.High).ToBe(True);
  Expect<Boolean>(Unlisted.Low >= Listed.Low).ToBe(True);
end;
{$ENDIF}

procedure TNativeStackBoundsTests.SetupTests;
begin
  Test('The bounds of a thread hold its whole stack, or what the build checks of it',
    TestAThreadsBoundsHoldItsWholeStack);
  Test('A thread can use its stack down to its limit', TestAThreadCanUseItsStackDownToTheLimit);
  Test('A stack further up does not hold the caller', TestAStackAboveDoesNotHoldTheCaller);
  Test('The limits of a stack further up are not kept for this one', TestTheLimitsOfAStackAboveAreNotKept);
  {$IFDEF LINUX}
  Test('The bounds of the main thread are the same without the memory map', TestTheMainThreadsBoundsWithoutTheMemoryMap);
  {$ENDIF}
end;

begin
  TestRunnerProgram.AddSuite(TNativeStackBoundsTests.Create('NativeStackBounds'));
  TestRunnerProgram.Run;
  ExitCode := TestResultToExitCode;
end.
