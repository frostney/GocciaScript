unit Goccia.FloatingPoint;

{$I Goccia.inc}

interface

uses
  Math;

type
  {$IFDEF FPC}
  TGocciaExceptionMask = TFPUExceptionMask;
  TGocciaRoundingMode = TFPURoundingMode;
  {$ELSE}
  TGocciaExceptionMask = TArithmeticExceptionMask;
  TGocciaRoundingMode = TRoundingMode;
  {$ENDIF}

  TGocciaFloatingPointState = record
    {$IF DEFINED(FPC) AND (DEFINED(GOCCIA_CPU_X86_64) OR DEFINED(GOCCIA_CPU_X86))}
    { The caller's x87 control word and its whole SSE control and status
      register (MXCSR). }
    ControlWord: Word;
    VectorControl: LongWord;
    {$ELSE}
    { On ARM64, where most processors have no trap bits in FPCR, these are what
      Free Pascal's runtime keeps for the calling thread. }
    ExceptionMask: TGocciaExceptionMask;
    RoundingMode: TGocciaRoundingMode;
    {$IF DEFINED(FPC) AND DEFINED(GOCCIA_CPU_AARCH64)}
    { The caller's floating-point control and status registers (FPCR, FPSR). }
    Control, Status: LongWord;
    {$ELSE}
    PrecisionMode: TFPUPrecisionMode;
    {$ENDIF}
    {$ENDIF}
  end;

{$IF DEFINED(FPC) AND (DEFINED(GOCCIA_CPU_X86_64) OR DEFINED(GOCCIA_CPU_X86))}
const
  { MXCSR bits that replace a subnormal result or operand with zero. }
  MXCSR_FLUSH_TO_ZERO = LongWord($8000);
  MXCSR_DENORMALS_ARE_ZERO = LongWord($0040);
{$ELSEIF DEFINED(FPC) AND DEFINED(GOCCIA_CPU_AARCH64)}
const
  { FPCR.FZ replaces a subnormal result or operand with zero. }
  FPCR_FLUSH_TO_ZERO = LongWord(1) shl 24;

function GetFPCR: LongWord;
procedure SetFPCR(const AValue: LongWord);
function GetFPSR: LongWord;
procedure SetFPSR(const AValue: LongWord);
{$ENDIF}

procedure EnterGocciaFloatingPointScope(
  out AState: TGocciaFloatingPointState);
procedure LeaveGocciaFloatingPointScope(
  const AState: TGocciaFloatingPointState);

{ Masks every exception on the calling thread, for good, and changes nothing
  else: an operation then gives NaN or an infinity instead of a trap. }
procedure MaskFloatingPointExceptions;

implementation

{ ECMAScript arithmetic is IEEE 754 binary64 with gradual underflow, so the
  scope also clears the flush-to-zero modes a host may have set: the
  subnormal results a run computes would otherwise come out zero.

  FPC's Set8087CW, SetMXCSR and SetNativeFPUControlWord, and the mask, rounding
  and precision setters built on them, also store the value for the whole
  process, and each thread that FPC starts afterwards begins with it. The
  scope's settings belong to the calling thread alone, so on these processors
  it loads the registers itself and leaves what is stored as it was. }

const
  ALL_EXCEPTIONS = [exInvalidOp, exDenormalized, exZeroDivide, exOverflow,
    exUnderflow, exPrecision];

{$IF DEFINED(FPC) AND (DEFINED(GOCCIA_CPU_X86_64) OR DEFINED(GOCCIA_CPU_X86))}
const
  X87_EXCEPTION_MASKS = Word($003F);
  X87_PRECISION_CONTROL = Word($0300);
  X87_DOUBLE_PRECISION = Word($0200);
  X87_ROUNDING_CONTROL = Word($0C00);
  MXCSR_EXCEPTION_MASKS = LongWord($1F80);
  MXCSR_ROUNDING_CONTROL = LongWord($6000);

{ Every call from a host loads the control word twice. On an x64 machine that took
  50 ns more where the function began 16 bytes past a multiple of 32. }
{$CODEALIGN PROC=32}

{ As in Set8087CW, fnclex first clears pending x87 exceptions, so unmasking one
  cannot raise it. }
procedure LoadControlWord(const AValue: Word);
var
  Value: Word;
begin
  Value := AValue;
  asm
    fnclex
    fldcw Value
  end;
end;

procedure LoadVectorControl(const AValue: LongWord);
var
  Value: LongWord;
begin
  Value := AValue;
  asm
    ldmxcsr Value
  end;
end;

{ Nearest rounding, double precision and every exception masked, on both
  units; flush-to-zero and denormals-are-zero off. The caller gets back its
  exact registers, MXCSR's status flags included. }
procedure EnterGocciaFloatingPointScope(
  out AState: TGocciaFloatingPointState);
begin
  AState.ControlWord := Get8087CW;
  AState.VectorControl := GetMXCSR;
  LoadControlWord((AState.ControlWord and
    not (X87_ROUNDING_CONTROL or X87_PRECISION_CONTROL)) or
    X87_EXCEPTION_MASKS or X87_DOUBLE_PRECISION);
  LoadVectorControl((AState.VectorControl and not (MXCSR_ROUNDING_CONTROL or
    MXCSR_FLUSH_TO_ZERO or MXCSR_DENORMALS_ARE_ZERO)) or
    MXCSR_EXCEPTION_MASKS);
end;

procedure LeaveGocciaFloatingPointScope(
  const AState: TGocciaFloatingPointState);
begin
  LoadControlWord(AState.ControlWord);
  LoadVectorControl(AState.VectorControl);
end;

procedure MaskFloatingPointExceptions;
begin
  LoadControlWord(Get8087CW or X87_EXCEPTION_MASKS);
  LoadVectorControl(GetMXCSR or MXCSR_EXCEPTION_MASKS);
end;
{$ELSEIF DEFINED(FPC) AND DEFINED(GOCCIA_CPU_AARCH64)}
const
  FPCR_ROUNDING_MODE = LongWord(3) shl 22;
  { The enable bits of the six exceptions: 8 to 12 and 15. }
  FPCR_TRAPS = LongWord($9F00);

function GetFPCR: LongWord; assembler; nostackframe;
asm
  mrs x0, fpcr
end;

procedure SetFPCR(const AValue: LongWord); assembler; nostackframe;
asm
  // A 32-bit argument leaves x0's upper half unspecified; FPCR's is RES0.
  mov w0, w0
  msr fpcr, x0
end;

function GetFPSR: LongWord; assembler; nostackframe;
asm
  mrs x0, fpsr
end;

procedure SetFPSR(const AValue: LongWord); assembler; nostackframe;
asm
  mov w0, w0
  msr fpsr, x0
end;

{ Nearest rounding and every exception masked, in the register and in what the
  runtime keeps for the thread; flush-to-zero off. }
procedure EnterGocciaFloatingPointScope(
  out AState: TGocciaFloatingPointState);
begin
  AState.Control := GetFPCR;
  AState.Status := GetFPSR;
  AState.ExceptionMask := softfloat_exception_mask;
  AState.RoundingMode := softfloat_rounding_mode;
  softfloat_exception_mask := ALL_EXCEPTIONS;
  softfloat_rounding_mode := rmNearest;
  SetFPCR(AState.Control and
    not (FPCR_TRAPS or FPCR_ROUNDING_MODE or FPCR_FLUSH_TO_ZERO));
end;

procedure LeaveGocciaFloatingPointScope(
  const AState: TGocciaFloatingPointState);
begin
  SetFPCR(AState.Control);
  { The host's exception flags, without those of the engine's arithmetic. }
  SetFPSR(AState.Status);
  softfloat_rounding_mode := AState.RoundingMode;
  softfloat_exception_mask := AState.ExceptionMask;
end;

procedure MaskFloatingPointExceptions;
begin
  softfloat_exception_mask := ALL_EXCEPTIONS;
  SetFPCR(GetFPCR and not FPCR_TRAPS);
end;
{$ELSE}
procedure EnterGocciaFloatingPointScope(
  out AState: TGocciaFloatingPointState);
begin
  AState.ExceptionMask := GetExceptionMask;
  AState.RoundingMode := GetRoundMode;
  AState.PrecisionMode := GetPrecisionMode;

  SetExceptionMask(ALL_EXCEPTIONS);
  SetRoundMode(rmNearest);
  SetPrecisionMode(pmDouble);
end;

procedure LeaveGocciaFloatingPointScope(
  const AState: TGocciaFloatingPointState);
begin
  SetPrecisionMode(AState.PrecisionMode);
  SetRoundMode(AState.RoundingMode);
  SetExceptionMask(AState.ExceptionMask);
end;

procedure MaskFloatingPointExceptions;
begin
  SetExceptionMask(ALL_EXCEPTIONS);
end;
{$ENDIF}

end.
