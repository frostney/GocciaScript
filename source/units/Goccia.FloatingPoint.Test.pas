program Goccia.FloatingPoint.Test;

{$I Goccia.inc}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Classes,
  Math,

  TestingPascalLibrary,

  Goccia.FloatingPoint,
  Goccia.NumberBits,
  Goccia.ThreadLaunch;

type
  TFloatingPointTests = class(TTestSuite)
  private
    procedure TestScopeConfiguresAndRestoresEnvironment;
    procedure TestScopeLeavesThreadsStartedLaterAlone;
    {$IFDEF GOCCIA_FLUSH_TO_ZERO_CONTROL}
    procedure TestScopeUnderflowsGraduallyUnderHostFlushToZero;
    {$ENDIF}
  public
    procedure SetupTests; override;
  end;

procedure TFloatingPointTests.SetupTests;
begin
  Test('scope configures and restores the floating-point environment',
    TestScopeConfiguresAndRestoresEnvironment);
  Test('a thread started after the scope does not get the host''s settings',
    TestScopeLeavesThreadsStartedLaterAlone);
  {$IFDEF GOCCIA_FLUSH_TO_ZERO_CONTROL}
  Test('scope underflows gradually under a host''s flush-to-zero mode',
    TestScopeUnderflowsGraduallyUnderHostFlushToZero);
  {$ENDIF}
end;

procedure TFloatingPointTests.TestScopeConfiguresAndRestoresEnvironment;
var
  OriginalMask: TGocciaExceptionMask;
  OriginalRounding: TGocciaRoundingMode;
  OriginalPrecision: TFPUPrecisionMode;
  FloatingPointState: TGocciaFloatingPointState;
begin
  OriginalMask := GetExceptionMask;
  OriginalRounding := GetRoundMode;
  OriginalPrecision := GetPrecisionMode;

  EnterGocciaFloatingPointScope(FloatingPointState);
  try
    Expect<Boolean>(GetExceptionMask = [exInvalidOp, exDenormalized,
      exZeroDivide, exOverflow, exUnderflow, exPrecision]).ToBe(True);
    Expect<Boolean>(GetRoundMode = rmNearest).ToBe(True);
    Expect<Boolean>(GetPrecisionMode = pmDouble).ToBe(True);
  finally
    LeaveGocciaFloatingPointScope(FloatingPointState);
  end;

  Expect<Boolean>(GetExceptionMask = OriginalMask).ToBe(True);
  Expect<Boolean>(GetRoundMode = OriginalRounding).ToBe(True);
  Expect<Boolean>(GetPrecisionMode = OriginalPrecision).ToBe(True);
end;

type
  { Reports the settings it started with, and leaves the usual ones for the
    threads after it. }
  TSettingsThread = class(TThread)
  protected
    procedure Execute; override;
  public
    StartMask: TGocciaExceptionMask;
    StartRounding: TGocciaRoundingMode;
  end;

const
  USUAL_MASK = [exDenormalized, exUnderflow, exPrecision];

procedure TSettingsThread.Execute;
begin
  StartMask := GetExceptionMask;
  StartRounding := GetRoundMode;
  SetExceptionMask(USUAL_MASK);
  SetRoundMode(rmNearest);
end;

procedure RunSettingsThread(out AMask: TGocciaExceptionMask;
  out ARounding: TGocciaRoundingMode);
var
  Thread: TSettingsThread;
begin
  Thread := TSettingsThread.Create(True);
  try
    LaunchThread(Thread);
    JoinThread(Thread);
    AMask := Thread.StartMask;
    ARounding := Thread.StartRounding;
  finally
    Thread.Free;
  end;
end;

{ Free Pascal starts each thread with the settings that a setter stored last,
  on whichever thread. The host's own, which the scope puts back, are not for
  a thread that the engine starts later, and nor are those that making an
  engine leaves on the thread: a new thread starts as one before them did. On
  64-bit Windows that is with the processor's settings, whatever is stored. }
procedure TFloatingPointTests.TestScopeLeavesThreadsStartedLaterAlone;
var
  OriginalMask, HostMask, MaskBefore, Mask: TGocciaExceptionMask;
  OriginalRounding, HostRounding, RoundingBefore, Rounding:
    TGocciaRoundingMode;
  FloatingPointState: TGocciaFloatingPointState;
begin
  OriginalMask := GetExceptionMask;
  OriginalRounding := GetRoundMode;
  SetExceptionMask([exPrecision]);
  SetRoundMode(rmUp);
  try
    { The usual settings for the threads to come, and the host's here. }
    RunSettingsThread(MaskBefore, RoundingBefore);
    RunSettingsThread(MaskBefore, RoundingBefore);
    EnterGocciaFloatingPointScope(FloatingPointState);
    LeaveGocciaFloatingPointScope(FloatingPointState);
    MaskFloatingPointExceptions;
    HostMask := GetExceptionMask;
    HostRounding := GetRoundMode;
    RunSettingsThread(Mask, Rounding);
  finally
    SetExceptionMask(OriginalMask);
    SetRoundMode(OriginalRounding);
  end;
  Expect<Boolean>(Mask = MaskBefore).ToBe(True);
  Expect<Boolean>(Rounding = RoundingBefore).ToBe(True);
  { The host's would show. }
  Expect<Boolean>(RoundingBefore = rmNearest).ToBe(True);
  { Masking for good, as making an engine does, changes this thread's mask and
    nothing else of it. }
  Expect<Boolean>(HostMask = [exInvalidOp, exDenormalized, exZeroDivide,
    exOverflow, exUnderflow, exPrecision]).ToBe(True);
  Expect<Boolean>(HostRounding = rmUp).ToBe(True);
end;

{$IFDEF GOCCIA_FLUSH_TO_ZERO_CONTROL}
const
  // Exact powers of two, as bit patterns: on i386, LdExp(1.0, ...) picks the
  // Single overload, whose result underflows to zero.
  TWO_POW_MINUS_600 = UInt64($1A70000000000000);
  TWO_POW_MINUS_460 = UInt64($2330000000000000);
  TWO_POW_MINUS_1060 = UInt64($0000000000004000); // Subnormal.
  TWO_POW_100 = UInt64($4630000000000000);
  TWO_POW_MINUS_960 = UInt64($03F0000000000000);
  {$IF DEFINED(GOCCIA_CPU_AARCH64)}
  FPSR_INEXACT = LongWord($10); // An operation had no exact result.
  {$ENDIF}

var
  // Globals, so the compiler cannot fold the products below.
  NormalFactor, SmallFactor, SubnormalOperand, ScaleFactor: Double;

{ A host may run with flush-to-zero set, as audio and graphics code often
  does. Inside the scope a subnormal result and a subnormal operand keep
  their values, and leaving it gives the host its exact registers back. }
procedure TFloatingPointTests.TestScopeUnderflowsGraduallyUnderHostFlushToZero;
var
  Original, HostControl, Restored: LongWord;
  {$IF DEFINED(GOCCIA_CPU_AARCH64)}
  HostStatus, RestoredStatus: LongWord;
  {$ENDIF}
  FloatingPointState: TGocciaFloatingPointState;
  Product, Scaled: Double;
  {$IF DEFINED(GOCCIA_CPU_X86_64) OR DEFINED(GOCCIA_CPU_X86)}
  DefaultControlWord, ScopeDefaultControlWord: Word;
  DefaultVectorControl, ScopeDefaultVectorControl: LongWord;
  {$ENDIF}
begin
  NormalFactor := BitsToDouble(TWO_POW_MINUS_600);
  SmallFactor := BitsToDouble(TWO_POW_MINUS_460);
  SubnormalOperand := BitsToDouble(TWO_POW_MINUS_1060);
  ScaleFactor := BitsToDouble(TWO_POW_100);
  {$IF DEFINED(GOCCIA_CPU_AARCH64)}
  Original := GetFPCR;
  HostControl := Original or FPCR_FLUSH_TO_ZERO;
  SetFPCR(HostControl);
  HostStatus := GetFPSR and not FPSR_INEXACT;
  SetFPSR(HostStatus);
  {$ELSE}
  Original := GetMXCSR;
  // Flush-to-zero, denormals-are-zero and rounding toward -Infinity, set in
  // MXCSR alone: on i386 the x87 control word keeps the caller's mode.
  HostControl := (Original and not LongWord($6000)) or LongWord($2000) or
    MXCSR_FLUSH_TO_ZERO or MXCSR_DENORMALS_ARE_ZERO;
  SetMXCSR(HostControl);
  DefaultControlWord := Default8087CW;
  DefaultVectorControl := DefaultMXCSR;
  {$ENDIF}
  try
    EnterGocciaFloatingPointScope(FloatingPointState);
    try
      Product := NormalFactor * SmallFactor;
      Scaled := SubnormalOperand * ScaleFactor;
      {$IF DEFINED(GOCCIA_CPU_AARCH64)}
      // As an operation without an exact result does.
      SetFPSR(GetFPSR or FPSR_INEXACT);
      {$ENDIF}
      {$IF DEFINED(GOCCIA_CPU_X86_64) OR DEFINED(GOCCIA_CPU_X86)}
      // FPC's thread start loads these process-wide defaults, so the scope's
      // settings must not reach them.
      ScopeDefaultControlWord := Default8087CW;
      ScopeDefaultVectorControl := DefaultMXCSR;
      {$ENDIF}
    finally
      LeaveGocciaFloatingPointScope(FloatingPointState);
    end;
    {$IF DEFINED(GOCCIA_CPU_AARCH64)}
    Restored := GetFPCR;
    RestoredStatus := GetFPSR;
    {$ELSE}
    Restored := GetMXCSR;
    {$ENDIF}
  finally
    {$IF DEFINED(GOCCIA_CPU_AARCH64)}
    SetFPCR(Original);
    {$ELSE}
    SetMXCSR(Original);
    {$ENDIF}
  end;
  // Compared as bits: the host's denormals-are-zero mode, now undone, would
  // also have compared a subnormal equal to zero.
  Expect<UInt64>(DoubleToBits(Product)).ToBe(TWO_POW_MINUS_1060);
  Expect<UInt64>(DoubleToBits(Scaled)).ToBe(TWO_POW_MINUS_960);
  Expect<UInt64>(Restored).ToBe(HostControl);
  {$IF DEFINED(GOCCIA_CPU_AARCH64)}
  Expect<UInt64>(RestoredStatus).ToBe(HostStatus);
  {$ENDIF}
  {$IF DEFINED(GOCCIA_CPU_X86_64) OR DEFINED(GOCCIA_CPU_X86)}
  Expect<UInt64>(ScopeDefaultVectorControl).ToBe(DefaultVectorControl);
  Expect<UInt64>(ScopeDefaultControlWord).ToBe(DefaultControlWord);
  {$ENDIF}
end;
{$ENDIF}

begin
  TestRunnerProgram.AddSuite(
    TFloatingPointTests.Create('Goccia.FloatingPoint'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
