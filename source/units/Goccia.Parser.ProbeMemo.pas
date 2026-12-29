// What the parser's probes have found out, by source offset, for the probes
// after them.
//
// A probe that starts again (TGocciaParser.IsArrowFunction) has to find what
// it would have found had it run once: a scan takes another way where an
// earlier one noted its result, and lexes other tokens on it. So the memo
// takes back what the run that was given up has noted, in time proportional to
// that run's notes.

unit Goccia.Parser.ProbeMemo;

{$I Goccia.inc}

interface

uses
  Goccia.HashMap;

type
  TGocciaProbeMemo<TValue> = class(THashMap<Integer, TValue>)
  private type
    TChange = record
      Key: Integer;
      Known: Boolean;
      Value: TValue;
    end;
  private const
    INITIAL_CHANGES = 16;
  private
    // Since StartRun, or since the memo was created.
    FChanges: array of TChange;
    FChangeCount: Integer;
    procedure NoteChange(const AKey: Integer);
  public
    procedure Add(const AKey: Integer; const AValue: TValue); override;
    function Remove(const AKey: Integer): Boolean; override;
    procedure Clear; override;
    procedure StartRun;
    // Puts back what the memo held at StartRun, and starts a run.
    procedure UndoRun;
    // UndoRun or StartRun. No interface over the memos has it: the wasm32
    // compiler stops at a CORBA interface under $M+ (frostney/fpc-toolchain#223).
    procedure StepRun(const AUndo: Boolean);
  end;

implementation

procedure TGocciaProbeMemo<TValue>.NoteChange(const AKey: Integer);
begin
  if FChangeCount = Length(FChanges) then
    if FChangeCount = 0 then
      SetLength(FChanges, INITIAL_CHANGES)
    else
      SetLength(FChanges, FChangeCount * 2);
  FChanges[FChangeCount].Key := AKey;
  FChanges[FChangeCount].Known := TryGetValue(AKey,
    FChanges[FChangeCount].Value);
  Inc(FChangeCount);
end;

procedure TGocciaProbeMemo<TValue>.Add(const AKey: Integer;
  const AValue: TValue);
begin
  NoteChange(AKey);
  inherited Add(AKey, AValue);
end;

function TGocciaProbeMemo<TValue>.Remove(const AKey: Integer): Boolean;
begin
  NoteChange(AKey);
  Result := inherited Remove(AKey);
end;

procedure TGocciaProbeMemo<TValue>.Clear;
begin
  inherited Clear;
  StartRun;
end;

procedure TGocciaProbeMemo<TValue>.StartRun;
begin
  FChangeCount := 0;
end;

procedure TGocciaProbeMemo<TValue>.UndoRun;
var
  I: Integer;
begin
  for I := FChangeCount - 1 downto 0 do
    if FChanges[I].Known then
      inherited Add(FChanges[I].Key, FChanges[I].Value)
    else
      inherited Remove(FChanges[I].Key);
  StartRun;
end;

procedure TGocciaProbeMemo<TValue>.StepRun(const AUndo: Boolean);
begin
  if AUndo then
    UndoRun
  else
    StartRun;
end;

end.
