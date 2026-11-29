unit Goccia.MemoryLimit;

{$I Goccia.inc}

interface

uses
  SysUtils;

type
  { The interpreter's refusal of an allocation past its memory budget, still
    named by the JSON reporter (ExceptionClassToErrorType). Nothing raises it
    now: the engine raises no Pascal exception for its memory limit. A full
    collection that leaves more live than the limit refuses at the next safe
    point with a catchable RangeError, and eight refusals in a row that free
    nothing end the run with AbortKind 3 (Goccia.VM MemoryLimitHit; ADR 0185,
    ADR 0202), which GocciaRunner reports as MemoryLimitError from the run's
    result. }
  TGocciaMemoryLimitError = class(Exception)
  private
    FRequestedBytes: Int64;
    FBudgetBytes: Int64;
  public
    constructor Create(const ARequestedBytes, ABudgetBytes: Int64);
    { Size of the allocation that was refused. Zero when the refusing site
      could not attribute a size. }
    property RequestedBytes: Int64 read FRequestedBytes;
    { The ceiling in force when the refusal happened. }
    property BudgetBytes: Int64 read FBudgetBytes;
  end;

implementation

constructor TGocciaMemoryLimitError.Create(const ARequestedBytes,
  ABudgetBytes: Int64);
begin
  inherited CreateFmt(
    'Allocation of %d bytes would exceed the memory budget of %d bytes',
    [ARequestedBytes, ABudgetBytes]);
  FRequestedBytes := ARequestedBytes;
  FBudgetBytes := ABudgetBytes;
end;

end.
