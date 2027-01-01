program Goccia.UnicodeStringList.Test;

{$I Goccia.inc}

uses
  Math,
  SysUtils,

  TestingPascalLibrary,

  Goccia.TimingUtils,
  Goccia.UnicodeStringList;

const
  { The timed test keeps the long list's names unique against a batch of as
    many short lists as the bound: ten times the names may take thirty times
    as long. }
  UNIQUE_SHORT_COUNT = 2000;
  UNIQUE_LONG_COUNT = 20000;
  UNIQUE_BOUND = 30;
  UNIQUE_ROUNDS = 3;
  UNIQUE_LONG_TRIES = 3;

type
  TUnicodeStringListTests = class(TTestSuite)
  private
    function NamedList(const ACount: Integer): TUnicodeStringList;
    procedure TestShortListAnswersByScan;
    procedure TestLongListFollowsAdditionsAndRemovals;
    procedure TestRepeatedStringStaysUntilItsLastCopyGoes;
    procedure TestReplacedItemIsForgotten;
    procedure TestComparisonIsExact;
    procedure TestEmptyStringIsFoundAfterCountGrows;
    procedure TestKeepingNamesUniqueIsLinear;
  public
    procedure SetupTests; override;
  end;

procedure TUnicodeStringListTests.SetupTests;
begin
  Test('a short list answers HasString', TestShortListAnswersByScan);
  Test('a long list''s HasString follows additions and removals',
    TestLongListFollowsAdditionsAndRemovals);
  Test('a repeated string stays until its last copy is removed',
    TestRepeatedStringStaysUntilItsLastCopyGoes);
  Test('a replaced item is no longer found', TestReplacedItemIsForgotten);
  Test('HasString compares UTF-16 code units exactly',
    TestComparisonIsExact);
  Test('an empty string added by growing Count is found',
    TestEmptyStringIsFoundAfterCountGrows);
  Test('keeping names unique costs time linear in them',
    TestKeepingNamesUniqueIsLinear);
end;

function TUnicodeStringListTests.NamedList(
  const ACount: Integer): TUnicodeStringList;
var
  I: Integer;
begin
  Result := TUnicodeStringList.Create;
  for I := 0 to ACount - 1 do
    Result.Add('n' + IntToStr(I));
end;

procedure TUnicodeStringListTests.TestShortListAnswersByScan;
var
  List: TUnicodeStringList;
begin
  List := NamedList(3);
  try
    Expect<Boolean>(List.HasString('n0')).ToBe(True);
    Expect<Boolean>(List.HasString('n2')).ToBe(True);
    Expect<Boolean>(List.HasString('n3')).ToBe(False);
    List.Delete(0);
    Expect<Boolean>(List.HasString('n0')).ToBe(False);
  finally
    List.Free;
  end;
end;

procedure TUnicodeStringListTests.TestLongListFollowsAdditionsAndRemovals;
var
  List: TUnicodeStringList;
begin
  List := NamedList(100);
  try
    // The first test on a long list builds its index; the rest follow it.
    Expect<Boolean>(List.HasString('n99')).ToBe(True);
    List.Add('added');
    List.Insert(0, 'inserted');
    Expect<Boolean>(List.HasString('added')).ToBe(True);
    Expect<Boolean>(List.HasString('inserted')).ToBe(True);
    List.Delete(List.IndexOf('n5'));
    List.Remove('n6');
    List.ExtractIndex(List.IndexOf('n7'));
    List.DeleteRange(List.IndexOf('n10'), 3);
    Expect<Boolean>(List.HasString('n5')).ToBe(False);
    Expect<Boolean>(List.HasString('n6')).ToBe(False);
    Expect<Boolean>(List.HasString('n7')).ToBe(False);
    Expect<Boolean>(List.HasString('n10')).ToBe(False);
    Expect<Boolean>(List.HasString('n12')).ToBe(False);
    Expect<Boolean>(List.HasString('n13')).ToBe(True);
    List.Count := 20;
    Expect<Boolean>(List.HasString('n50')).ToBe(False);
    List.Clear;
    Expect<Boolean>(List.HasString('n0')).ToBe(False);
    Expect<Boolean>(List.HasString('added')).ToBe(False);
    List.Add('n0');
    Expect<Boolean>(List.HasString('n0')).ToBe(True);
  finally
    List.Free;
  end;
end;

procedure TUnicodeStringListTests.TestRepeatedStringStaysUntilItsLastCopyGoes;
var
  List: TUnicodeStringList;
begin
  List := NamedList(40);
  try
    List.Add('twice');
    List.Add('twice');
    Expect<Boolean>(List.HasString('twice')).ToBe(True);
    List.Remove('twice');
    Expect<Boolean>(List.HasString('twice')).ToBe(True);
    List.Remove('twice');
    Expect<Boolean>(List.HasString('twice')).ToBe(False);
  finally
    List.Free;
  end;
end;

procedure TUnicodeStringListTests.TestReplacedItemIsForgotten;
var
  List: TUnicodeStringList;
begin
  List := NamedList(40);
  try
    Expect<Boolean>(List.HasString('n3')).ToBe(True);
    List[3] := 'replacement';
    Expect<Boolean>(List.HasString('n3')).ToBe(False);
    Expect<Boolean>(List.HasString('replacement')).ToBe(True);
  finally
    List.Free;
  end;
end;

procedure TUnicodeStringListTests.TestComparisonIsExact;
const
  // Below and above the length at which the list starts its index.
  COUNTS: array[0..1] of Integer = (1, 40);
var
  List: TUnicodeStringList;
  I: Integer;
begin
  for I := Low(COUNTS) to High(COUNTS) do
  begin
    List := NamedList(COUNTS[I]);
    try
      List.Add('caf' + #$00E9);
      Expect<Boolean>(List.HasString('caf' + #$00E9)).ToBe(True);
      // Case and canonically equivalent forms are other names.
      Expect<Boolean>(List.HasString('N0')).ToBe(False);
      Expect<Boolean>(List.HasString('cafe' + #$0301)).ToBe(False);
      Expect<Boolean>(List.HasString('n0' + #$200C)).ToBe(False);
    finally
      List.Free;
    end;
  end;
end;

procedure TUnicodeStringListTests.TestEmptyStringIsFoundAfterCountGrows;
var
  List: TUnicodeStringList;
begin
  List := NamedList(40);
  try
    Expect<Boolean>(List.HasString('')).ToBe(False);
    Expect<Boolean>(List.HasString('n0')).ToBe(True);
    List.Count := 45;
    Expect<Boolean>(List.HasString('')).ToBe(True);
  finally
    List.Free;
  end;
end;

{ Keeping a list unique by testing each name before adding it, as the
  binding-name collectors do. One long list is compared with a batch of short
  ones, the fastest of each over the rounds. The two are of similar length on
  purpose, as in tests/built-ins/RegExp/compile-cost.js (#3905): a busy machine
  can stop every long stretch and spare a short one, and then no number of
  trials brings their ratio back. The long list takes about a third of the
  batch, so where the batch gets through undisturbed it does too. With a scan
  per name it takes about three times the batch. }
procedure TUnicodeStringListTests.TestKeepingNamesUniqueIsLinear;

  function UniqueNanoseconds(const ACount, ALists: Integer): Int64;
  var
    List: TUnicodeStringList;
    Name: UnicodeString;
    I, J: Integer;
    Start: Int64;
  begin
    Start := GetNanoseconds;
    for J := 1 to ALists do
    begin
      List := TUnicodeStringList.Create;
      try
        for I := 0 to ACount - 1 do
        begin
          Name := 'n' + IntToStr(I);
          if not List.HasString(Name) then
            List.Add(Name);
        end;
        if List.Count <> ACount then
          Fail(Format('%d unique names gave a list of %d',
            [ACount, List.Count]));
      finally
        List.Free;
      end;
    end;
    Result := GetNanoseconds - Start;
  end;

var
  Batch, Long: Int64;
  Round, Attempt: Integer;
begin
  Batch := High(Int64);
  Long := High(Int64);
  for Round := 1 to UNIQUE_ROUNDS do
  begin
    Batch := Min(Batch, UniqueNanoseconds(UNIQUE_SHORT_COUNT, UNIQUE_BOUND));
    for Attempt := 1 to UNIQUE_LONG_TRIES do
    begin
      Long := Min(Long, UniqueNanoseconds(UNIQUE_LONG_COUNT, 1));
      if Long < Batch then
        Break;
    end;
  end;
  if Long >= Batch then
    Fail(Format('%d unique names took %d us against %d us for %d times %d', [
      UNIQUE_LONG_COUNT, Long div 1000, Batch div 1000, UNIQUE_BOUND,
      UNIQUE_SHORT_COUNT]));
  Expect<Boolean>(Long < Batch).ToBe(True);
end;

begin
  TestRunnerProgram.AddSuite(
    TUnicodeStringListTests.Create('UnicodeStringList'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
