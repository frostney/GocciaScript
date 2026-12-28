program Goccia.Parser.ProbeMemo.Test;

{$I Goccia.inc}

uses
  TestingPascalLibrary,

  Goccia.Parser.ProbeMemo,
  Goccia.TestSetup;

type
  TProbeMemoTests = class(TTestSuite)
  private
    procedure TestUndoPutsBackWhatTheMemoHeld;
    procedure TestUndoTakesBackOnlyTheLastRun;
    procedure TestUndoTakesBackAMemoCreatedInTheRun;
  public
    procedure SetupTests; override;
  end;

procedure TProbeMemoTests.SetupTests;
begin
  Test('UndoRun puts back what the memo held', TestUndoPutsBackWhatTheMemoHeld);
  Test('UndoRun takes back only the last run', TestUndoTakesBackOnlyTheLastRun);
  Test('UndoRun empties a memo created during the run',
    TestUndoTakesBackAMemoCreatedInTheRun);
end;

procedure TProbeMemoTests.TestUndoPutsBackWhatTheMemoHeld;
var
  Memo: TGocciaProbeMemo<Integer>;
  Value: Integer;
begin
  Memo := TGocciaProbeMemo<Integer>.Create;
  try
    Memo.AddOrSetValue(1, 10);
    Memo.AddOrSetValue(2, 20);
    Memo.StartRun;
    Memo.AddOrSetValue(1, 11);
    Memo.AddOrSetValue(1, 12);
    Memo.Remove(2);
    Memo.AddOrSetValue(3, 30);
    Memo.Remove(3);
    Memo[4] := 40;
    Memo.UndoRun;
    Expect<Integer>(Memo.Count).ToBe(2);
    Expect<Boolean>(Memo.TryGetValue(1, Value)).ToBe(True);
    Expect<Integer>(Value).ToBe(10);
    Expect<Boolean>(Memo.TryGetValue(2, Value)).ToBe(True);
    Expect<Integer>(Value).ToBe(20);
  finally
    Memo.Free;
  end;
end;

procedure TProbeMemoTests.TestUndoTakesBackOnlyTheLastRun;
var
  I, Value: Integer;
  Memo: TGocciaProbeMemo<Integer>;
begin
  Memo := TGocciaProbeMemo<Integer>.Create;
  try
    for I := 1 to 100 do
    begin
      Memo.StartRun;
      Memo.AddOrSetValue(I, I);
    end;
    Memo.UndoRun;
    Expect<Integer>(Memo.Count).ToBe(99);
    Expect<Boolean>(Memo.TryGetValue(100, Value)).ToBe(False);
    // What was taken back is not taken back again.
    Memo.UndoRun;
    Expect<Integer>(Memo.Count).ToBe(99);
  finally
    Memo.Free;
  end;
end;

procedure TProbeMemoTests.TestUndoTakesBackAMemoCreatedInTheRun;
var
  I: Integer;
  Memo: TGocciaProbeMemo<Integer>;
begin
  Memo := TGocciaProbeMemo<Integer>.Create;
  try
    for I := 1 to 100 do
      Memo.AddOrSetValue(I, I);
    Memo.UndoRun;
    Expect<Integer>(Memo.Count).ToBe(0);
  finally
    Memo.Free;
  end;
end;

begin
  TestRunnerProgram.AddSuite(TProbeMemoTests.Create('Probe memo'));
  RunGocciaTests;
  ExitCode := TestResultToExitCode;
end.
