unit Goccia.InstructionBudget;

{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}

interface

type
  { Shared by the engines doing one job. Zero limit measures without capping. Each engine takes units in reserves
    and spends them locally, so the shared counter is touched once per reserve, not once per instruction. }
  IGocciaInstructionBudget = interface
    function Limit: Int64;
    { A capped counter includes the first refused unit and then stays fixed at Limit + 1. Otherwise it includes units
      engines hold in reserve, so it is exact once every engine of the job has ended; an uncapped count saturates at
      High(Int64). }
    function Count: QWord;
    { Count without Units an engine still holds in reserve: what that engine reports while others may still run }
    function CountWithout(Units: QWord): QWord;
    { A nonzero charge succeeds in full or is refused. A zero charge checks whether a cap has been exceeded. }
    function TryCharge(Units: QWord): Boolean;
    { At least MinUnits and at most MaxUnits; under a cap also at most an eighth of what is left, but MinUnits when that
      is more, so reserves shrink as the cap nears. Units other engines hold unspent count as taken, so an engine can be
      refused while they hold them (ADR 0197). 0 and the cap spent when fewer than MinUnits are left. MinUnits is at
      least 1. }
    function Reserve(MinUnits, MaxUnits: QWord): QWord;
    { returns reserved units an engine did not spend; nothing once a cap was refused, or once an uncapped total
      overflowed High(QWord), after which it stays saturated }
    procedure Refund(Units: QWord);
  end;

{ a budget for one job; Limit 0 measures without a cap, and a negative Limit raises EArgumentOutOfRangeException }
function NewInstructionBudget(Limit: Int64): IGocciaInstructionBudget;
{ a budget for a part of what others pay for: what it is charged, each of Outer is charged too, at once, and so is each
  that those charge, once however many of them do. It is refused what one of them refuses }
function NewInstructionBudgetWithin(Limit: Int64; const Outer: array of IGocciaInstructionBudget): IGocciaInstructionBudget;
{ whether what Budget, made by a function above, is charged is charged to Outer too }
function InstructionBudgetCharges(const Budget, Outer: IGocciaInstructionBudget): Boolean;
{ the units that can still be charged to Budget: the least that it and each budget it charges has left, 0 once one of
  them was refused some; -1 when none of them has a cap }
function InstructionBudgetLeft(const Budget: IGocciaInstructionBudget): Int64;
{ the lowest cap of Budget and the budgets it charges, 0 when none of them has one }
function InstructionBudgetLimit(const Budget: IGocciaInstructionBudget): Int64;

implementation

uses
  Math,
  SysUtils;

type
  { A lock rather than 64-bit atomics, which 32-bit targets lack: engines take it once per reserve, not per
    instruction. }
  TInstructionBudget = class(TInterfacedObject, IGocciaInstructionBudget)
  private
    FLimit: Int64;
    { a capped job: the units left, -1 once refused }
    FLeft: Int64;
    { an uncapped job: the units charged and reserved; FOverflowed once a reserve went past High(QWord), after which
      the total stays saturated }
    FUsed: QWord;
    FOverflowed: Boolean;
    FLock: TRTLCriticalSection;
  public
    constructor Create(ALimit: Int64);
    destructor Destroy; override;
    { this budget's part of the functions below, without the outer ones }
    function OwnReserve(MinUnits, MaxUnits: QWord): QWord;
    procedure OwnRefund(Units: QWord);
    function OwnHolds: Boolean;
    function Limit: Int64;
    function Count: QWord;
    function CountWithout(Units: QWord): QWord;
    function TryCharge(Units: QWord): Boolean;
    function Reserve(MinUnits, MaxUnits: QWord): QWord; virtual;
    procedure Refund(Units: QWord); virtual;
    function Holds: Boolean; virtual;
  end;

  { a budget that another one charges. Own is that budget as this unit's class, nil for a host's own class }
  TOuterBudget = record
    Budget: IGocciaInstructionBudget;
    Own: TInstructionBudget;
  end;

  TInnerInstructionBudget = class(TInstructionBudget)
  private
    { every budget that this one charges, directly or through another, each once. Fixed once made, and asked without
      this budget's own lock held }
    FOuter: array of TOuterBudget;
    procedure Add(const ABudget: IGocciaInstructionBudget);
    procedure RefundOuter(ACount: Integer; Units: QWord);
  public
    function Reserve(MinUnits, MaxUnits: QWord): QWord; override;
    procedure Refund(Units: QWord); override;
    function Holds: Boolean; override;
  end;

constructor TInstructionBudget.Create(ALimit: Int64);
begin
  inherited Create;
  InitCriticalSection(FLock);
  FLimit := ALimit;
  FLeft := ALimit;
  FUsed := 0;
  FOverflowed := False;
end;

destructor TInstructionBudget.Destroy;
begin
  DoneCriticalSection(FLock);
  inherited Destroy;
end;

function TInstructionBudget.Limit: Int64;
begin
  Result := FLimit;
end;

function TInstructionBudget.CountWithout(Units: QWord): QWord;
begin
  EnterCriticalSection(FLock);
  try
    if FLimit > 0 then
    begin
      if FLeft < 0 then Exit(QWord(FLimit) + 1);
      Result := QWord(FLimit - FLeft);
    end
    else Result := FUsed;
    if Result >= Units then Dec(Result, Units) else Result := 0;
    if (FLimit = 0) and (Result > QWord(High(Int64))) then Result := QWord(High(Int64));
  finally
    LeaveCriticalSection(FLock);
  end;
end;

function TInstructionBudget.Count: QWord;
begin
  Result := CountWithout(0);
end;

function TInstructionBudget.TryCharge(Units: QWord): Boolean;
begin
  if Units = 0 then Exit(Holds);
  Result := Reserve(Units, Units) = Units;
end;

function TInstructionBudget.OwnHolds: Boolean;
begin
  EnterCriticalSection(FLock);
  try
    Result := (FLimit = 0) or (FLeft >= 0);
  finally
    LeaveCriticalSection(FLock);
  end;
end;

function TInstructionBudget.Holds: Boolean;
begin
  Result := OwnHolds;
end;

function TInstructionBudget.Reserve(MinUnits, MaxUnits: QWord): QWord;
begin
  Result := OwnReserve(MinUnits, MaxUnits);
end;

procedure TInstructionBudget.Refund(Units: QWord);
begin
  OwnRefund(Units);
end;

function TInstructionBudget.OwnReserve(MinUnits, MaxUnits: QWord): QWord;
begin
  if MinUnits = 0 then MinUnits := 1;
  if MaxUnits < MinUnits then MaxUnits := MinUnits;
  EnterCriticalSection(FLock);
  try
    if FLimit > 0 then
    begin
      if FLeft < 0 then Exit(0);
      if MinUnits > QWord(FLeft) then
      begin
        FLeft := -1;
        Exit(0);
      end;
      Result := QWord(FLeft) div 8;
      if Result > MaxUnits then Result := MaxUnits;
      if Result < MinUnits then Result := MinUnits;
      Dec(FLeft, Int64(Result));
    end
    else
    begin
      Result := MaxUnits;
      if MaxUnits <= High(QWord) - FUsed then Inc(FUsed, MaxUnits)
      else
      begin
        FUsed := High(QWord);
        FOverflowed := True;
      end;
    end;
  finally
    LeaveCriticalSection(FLock);
  end;
end;

procedure TInstructionBudget.OwnRefund(Units: QWord);
begin
  if Units = 0 then Exit;
  EnterCriticalSection(FLock);
  try
    if FLimit > 0 then
    begin
      if FLeft < 0 then Exit;
      if Units > QWord(FLimit - FLeft) then Units := QWord(FLimit - FLeft);
      Inc(FLeft, Int64(Units));
    end
    { a total that overflowed lost track of what it held, so it stays saturated }
    else if FOverflowed then Exit
    else if Units >= FUsed then FUsed := 0
    else Dec(FUsed, Units);
  finally
    LeaveCriticalSection(FLock);
  end;
end;

procedure TInnerInstructionBudget.Add(const ABudget: IGocciaInstructionBudget);
var I: Integer; Inner: TInnerInstructionBudget;
begin
  if ABudget = nil then Exit;
  for I := 0 to High(FOuter) do
    if FOuter[I].Budget = ABudget then Exit;
  SetLength(FOuter, Length(FOuter) + 1);
  FOuter[High(FOuter)].Budget := ABudget;
  if ABudget is TInstructionBudget then FOuter[High(FOuter)].Own := ABudget as TInstructionBudget;
  if not (ABudget is TInnerInstructionBudget) then Exit;
  Inner := ABudget as TInnerInstructionBudget;
  for I := 0 to High(Inner.FOuter) do Add(Inner.FOuter[I].Budget);
end;

function TInnerInstructionBudget.Holds: Boolean;
var I: Integer;
begin
  Result := OwnHolds;
  for I := 0 to High(FOuter) do
  begin
    if not Result then Exit;
    if FOuter[I].Own <> nil then Result := FOuter[I].Own.OwnHolds else Result := FOuter[I].Budget.TryCharge(0);
  end;
end;

procedure TInnerInstructionBudget.RefundOuter(ACount: Integer; Units: QWord);
var I: Integer;
begin
  for I := 0 to ACount - 1 do
    if FOuter[I].Own <> nil then FOuter[I].Own.OwnRefund(Units) else FOuter[I].Budget.Refund(Units);
end;

function TInnerInstructionBudget.Reserve(MinUnits, MaxUnits: QWord): QWord;
var I: Integer; Got: QWord;
begin
  if MinUnits = 0 then MinUnits := 1;
  Result := OwnReserve(MinUnits, MaxUnits);
  if Result = 0 then Exit;
  for I := 0 to High(FOuter) do
  begin
    if FOuter[I].Own <> nil then Got := FOuter[I].Own.OwnReserve(MinUnits, Result)
    else Got := FOuter[I].Budget.Reserve(MinUnits, Result);
    if Got = Result then Continue;
    { all of them hold the same number: the least that one of them gave }
    OwnRefund(Result - Got);
    RefundOuter(I, Result - Got);
    Result := Got;
    if Got = 0 then Exit;
  end;
end;

procedure TInnerInstructionBudget.Refund(Units: QWord);
begin
  OwnRefund(Units);
  RefundOuter(Length(FOuter), Units);
end;

function NewInstructionBudget(Limit: Int64): IGocciaInstructionBudget;
begin
  { checked before the object exists: a constructor that raised would free a lock it never made }
  if Limit < 0 then raise EArgumentOutOfRangeException.Create('Instruction budget cannot be negative');
  Result := TInstructionBudget.Create(Limit);
end;

function NewInstructionBudgetWithin(Limit: Int64; const Outer: array of IGocciaInstructionBudget): IGocciaInstructionBudget;
var Inner: TInnerInstructionBudget; I: Integer;
begin
  if Limit < 0 then raise EArgumentOutOfRangeException.Create('Instruction budget cannot be negative');
  Inner := TInnerInstructionBudget.Create(Limit);
  Result := Inner;
  for I := 0 to High(Outer) do Inner.Add(Outer[I]);
end;

function InstructionBudgetCharges(const Budget, Outer: IGocciaInstructionBudget): Boolean;
var Inner: TInnerInstructionBudget; I: Integer;
begin
  Result := Budget = Outer;
  if Result or (Budget = nil) then Exit;
  if not (Budget is TInnerInstructionBudget) then Exit;
  Inner := Budget as TInnerInstructionBudget;
  for I := 0 to High(Inner.FOuter) do
    if Inner.FOuter[I].Budget = Outer then Exit(True);
end;

{ what one budget has left, without those that it charges }
function OwnLeft(const Budget: IGocciaInstructionBudget): Int64;
var Limit: Int64; Count: QWord;
begin
  Limit := Budget.Limit;
  if Limit <= 0 then Exit(-1);
  Count := Budget.Count;
  if Count >= QWord(Limit) then Exit(0);
  Result := Limit - Int64(Count);
end;

function InstructionBudgetLeft(const Budget: IGocciaInstructionBudget): Int64;
var Inner: TInnerInstructionBudget; I: Integer; Left: Int64;
begin
  Result := OwnLeft(Budget);
  if not (Budget is TInnerInstructionBudget) then Exit;
  Inner := Budget as TInnerInstructionBudget;
  for I := 0 to High(Inner.FOuter) do
  begin
    Left := OwnLeft(Inner.FOuter[I].Budget);
    if (Left >= 0) and ((Result < 0) or (Left < Result)) then Result := Left;
  end;
end;

function InstructionBudgetLimit(const Budget: IGocciaInstructionBudget): Int64;
var Inner: TInnerInstructionBudget; I: Integer; Limit: Int64;
begin
  Result := Max(0, Budget.Limit);
  if not (Budget is TInnerInstructionBudget) then Exit;
  Inner := Budget as TInnerInstructionBudget;
  for I := 0 to High(Inner.FOuter) do
  begin
    Limit := Inner.FOuter[I].Budget.Limit;
    if (Limit > 0) and ((Result = 0) or (Limit < Result)) then Result := Limit;
  end;
end;

end.
