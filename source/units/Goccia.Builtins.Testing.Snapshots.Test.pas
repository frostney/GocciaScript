program Goccia.Builtins.Testing.Snapshots.Test;

{$I Goccia.inc}

uses
  Classes,
  SysUtils,

  TestingPascalLibrary,

  Goccia.Builtins.Testing.Snapshots,
  Goccia.StringHash;

type
  TSnapshotStateTests = class(TTestSuite)
  private
    { how often the state asked for room, and which time it is refused, 0 for never }
    class var FHeldCalls, FRefuseAt: Integer;
    class procedure CountHold(const ABytes: Int64); static;
    procedure TestLocalRunCreatesMissingSnapshot;
    procedure TestNoUpdateFailsMissingSnapshot;
    procedure TestNoUpdateFailsStaleSnapshot;
    procedure TestUpdateReplacesStaleAndRemovesObsolete;
    procedure TestSnapshotFileRoundTripsEscapedContent;
    procedure TestCheckedKeyCountsAndKeepsItsSnapshot;
    procedure TestCheckedKeyWritesNoSnapshotFile;
    procedure TestKeptTextIsHeldBeforeItIsStored;
    procedure TestRefusedHoldKeepsUncheckedSnapshots;
    procedure TestInlineSnapshotQueuesSourceEdit;
    procedure TestExistingInlineSnapshotWorksWithoutPersistentSource;
    procedure TestMissingInlineSnapshotRejectsStdin;
    procedure TestSkippedTestPreservesSnapshots;
    procedure TestIncompleteRunPreservesUncheckedSnapshots;
    procedure TestUpdateDeletesEmptySnapshotFile;
    procedure TestSortsArbitrarilyLongNumericKeys;
    procedure TestSortsPunctuationLikeVitest;
    procedure TestNormalizesCRLFSnapshotValues;
    procedure TestIgnoresCommentedExports;
    procedure TestMalformedSnapshotDataBecomesEmpty;
    procedure TestLoneSurrogatesRoundTripAndStayDistinct;
    procedure TestLoneSurrogateKeysAndPreserve;
    procedure TestReadsLowercaseAndBracedUnicodeEscapes;
    procedure TestMalformedAndPairUnicodeEscapes;
  public
    procedure SetupTests; override;
  end;

procedure TSnapshotStateTests.SetupTests;
begin
  Test('Local run creates a missing snapshot',
    TestLocalRunCreatesMissingSnapshot);
  Test('No-update mode fails a missing snapshot',
    TestNoUpdateFailsMissingSnapshot);
  Test('No-update mode fails a stale snapshot',
    TestNoUpdateFailsStaleSnapshot);
  Test('Update mode replaces stale and removes obsolete snapshots',
    TestUpdateReplacesStaleAndRemovesObsolete);
  Test('Snapshot files round-trip escaped template content',
    TestSnapshotFileRoundTripsEscapedContent);
  Test('A checked key counts and keeps its snapshot',
    TestCheckedKeyCountsAndKeepsItsSnapshot);
  Test('A checked key writes no snapshot file',
    TestCheckedKeyWritesNoSnapshotFile);
  Test('What the state keeps is held before it is stored, and once',
    TestKeptTextIsHeldBeforeItIsStored);
  Test('A refused hold keeps the snapshots that were not checked',
    TestRefusedHoldKeepsUncheckedSnapshots);
  Test('Inline snapshot queues a source edit',
    TestInlineSnapshotQueuesSourceEdit);
  Test('Existing inline snapshot works without persistent source',
    TestExistingInlineSnapshotWorksWithoutPersistentSource);
  Test('Missing inline snapshot rejects stdin',
    TestMissingInlineSnapshotRejectsStdin);
  Test('Skipped tests preserve their snapshots',
    TestSkippedTestPreservesSnapshots);
  Test('Incomplete runs preserve unchecked snapshots',
    TestIncompleteRunPreservesUncheckedSnapshots);
  Test('Update mode deletes an empty snapshot file',
    TestUpdateDeletesEmptySnapshotFile);
  Test('Snapshot sorting accepts arbitrarily long numeric keys',
    TestSortsArbitrarilyLongNumericKeys);
  Test('Snapshot sorting uses Vitest punctuation order',
    TestSortsPunctuationLikeVitest);
  Test('Snapshot values normalize CRLF line endings',
    TestNormalizesCRLFSnapshotValues);
  Test('Commented exports are ignored', TestIgnoresCommentedExports);
  Test('Malformed snapshot data is treated as empty',
    TestMalformedSnapshotDataBecomesEmpty);
  Test('Lone surrogates round-trip as escapes and stay distinct',
    TestLoneSurrogatesRoundTripAndStayDistinct);
  Test('Lone surrogates in snapshot keys round-trip and preserve',
    TestLoneSurrogateKeysAndPreserve);
  Test('Snapshot files decode lowercase and braced Unicode escapes',
    TestReadsLowercaseAndBracedUnicodeEscapes);
  Test('Snapshot files handle malformed and surrogate-pair Unicode escapes',
    TestMalformedAndPairUnicodeEscapes);
end;

procedure TSnapshotStateTests.TestNormalizesCRLFSnapshotValues;
var
  Failure: string;
  Host: TGocciaMemorySnapshotHost;
  HostRef: IGocciaSnapshotHost;
  State: TGocciaSnapshotState;
begin
  Host := TGocciaMemorySnapshotHost.Create;
  HostRef := Host;
  Host.WriteSnapshotFile('// Snapshot v1' + #13#10#13#10 +
    'exports[`crlf 1`] = `' + #13#10 + 'value' + #13#10 + '`;' + #13#10);
  State := TGocciaSnapshotState.Create(HostRef, sumNone);
  try
    Expect<Boolean>(State.MatchExternal('crlf', '', #10 + 'value' + #10,
      Failure)).ToBe(True);
  finally
    State.Free;
    HostRef := nil;
  end;
end;

procedure TSnapshotStateTests.TestIgnoresCommentedExports;
var
  Errors: TStringList;
  Host: TGocciaMemorySnapshotHost;
  HostRef: IGocciaSnapshotHost;
  State: TGocciaSnapshotState;
begin
  Host := TGocciaMemorySnapshotHost.Create;
  HostRef := Host;
  Host.WriteSnapshotFile('// exports[`ignored 1`] = `ignored`;' + #10);
  State := TGocciaSnapshotState.Create(HostRef, sumNone);
  Errors := TStringList.Create;
  try
    State.Finish(Errors);
    Expect<Integer>(Errors.Count).ToBe(0);
  finally
    Errors.Free;
    State.Free;
    HostRef := nil;
  end;
end;

procedure TSnapshotStateTests.TestMalformedSnapshotDataBecomesEmpty;
var
  Failure: string;
  Host: TGocciaMemorySnapshotHost;
  HostRef: IGocciaSnapshotHost;
  State: TGocciaSnapshotState;
begin
  Host := TGocciaMemorySnapshotHost.Create;
  HostRef := Host;
  Host.WriteSnapshotFile('exports[`valid 1`] = `old`;' + #10 +
    '/* unterminated');
  State := TGocciaSnapshotState.Create(HostRef, sumNone);
  try
    Expect<Boolean>(State.MatchExternal('valid', '', 'old', Failure)).ToBe(False);
    Expect<Boolean>(Pos('is missing', Failure) > 0).ToBe(True);
  finally
    State.Free;
    HostRef := nil;
  end;
end;

procedure TSnapshotStateTests.TestSortsArbitrarilyLongNumericKeys;
var
  Errors: TStringList;
  Failure: string;
  Host: TGocciaMemorySnapshotHost;
  HostRef: IGocciaSnapshotHost;
  State: TGocciaSnapshotState;
begin
  Host := TGocciaMemorySnapshotHost.Create;
  HostRef := Host;
  State := TGocciaSnapshotState.Create(HostRef, sumNew);
  Errors := TStringList.Create;
  try
    Expect<Boolean>(State.MatchExternal(
      'key 99999999999999999999999999999999999999999999999999', '',
      'large', Failure)).ToBe(True);
    Expect<Boolean>(State.MatchExternal('key 2', '', 'small', Failure)).ToBe(True);
    State.Finish(Errors);
    Expect<Integer>(Errors.Count).ToBe(0);
    Expect<Boolean>(Pos('key 2', Host.SnapshotContent) < Pos(
      'key 99999999999999999999999999999999999999999999999999',
      Host.SnapshotContent)).ToBe(True);
  finally
    Errors.Free;
    State.Free;
    HostRef := nil;
  end;
end;

procedure TSnapshotStateTests.TestSortsPunctuationLikeVitest;
var
  Errors: TStringList;
  Failure: string;
  Host: TGocciaMemorySnapshotHost;
  HostRef: IGocciaSnapshotHost;
  State: TGocciaSnapshotState;
begin
  Host := TGocciaMemorySnapshotHost.Create;
  HostRef := Host;
  State := TGocciaSnapshotState.Create(HostRef, sumNew);
  Errors := TStringList.Create;
  try
    Expect<Boolean>(State.MatchExternal('t -', '', 'dash', Failure)).ToBe(True);
    Expect<Boolean>(State.MatchExternal('t .', '', 'dot', Failure)).ToBe(True);
    State.Finish(Errors);
    Expect<Integer>(Errors.Count).ToBe(0);
    Expect<Boolean>(Pos('t . 1', Host.SnapshotContent) <
      Pos('t - 1', Host.SnapshotContent)).ToBe(True);
  finally
    Errors.Free;
    State.Free;
    HostRef := nil;
  end;
end;

procedure TSnapshotStateTests.TestSkippedTestPreservesSnapshots;
var
  Errors: TStringList;
  Host: TGocciaMemorySnapshotHost;
  HostRef: IGocciaSnapshotHost;
  State: TGocciaSnapshotState;
begin
  Host := TGocciaMemorySnapshotHost.Create;
  HostRef := Host;
  Host.WriteSnapshotFile('// Snapshot v1' + #10#10 +
    'exports[`suite > skipped 1`] = `one`;' + #10#10 +
    'exports[`suite > skipped > hint 1`] = `two`;' + #10);
  State := TGocciaSnapshotState.Create(HostRef, sumAll);
  Errors := TStringList.Create;
  try
    State.PreserveTestSnapshots('suite > skipped');
    State.Finish(Errors);
    Expect<Boolean>(Host.SnapshotExists).ToBe(True);
    Expect<Boolean>(Pos('suite > skipped 1', Host.SnapshotContent) > 0)
      .ToBe(True);
    Expect<Boolean>(Pos('suite > skipped > hint 1', Host.SnapshotContent) > 0)
      .ToBe(True);
  finally
    Errors.Free;
    State.Free;
    HostRef := nil;
  end;
end;

procedure TSnapshotStateTests.TestIncompleteRunPreservesUncheckedSnapshots;
var
  Errors: TStringList;
  Host: TGocciaMemorySnapshotHost;
  HostRef: IGocciaSnapshotHost;
  State: TGocciaSnapshotState;
begin
  Host := TGocciaMemorySnapshotHost.Create;
  HostRef := Host;
  Host.WriteSnapshotFile('// Snapshot v1' + #10#10 +
    'exports[`not run 1`] = `value`;' + #10);
  State := TGocciaSnapshotState.Create(HostRef, sumAll);
  Errors := TStringList.Create;
  try
    State.Finish(Errors, False);
    Expect<Boolean>(Host.SnapshotExists).ToBe(True);
    Expect<Boolean>(Pos('not run 1', Host.SnapshotContent) > 0).ToBe(True);
  finally
    Errors.Free;
    State.Free;
    HostRef := nil;
  end;
end;

procedure TSnapshotStateTests.TestUpdateDeletesEmptySnapshotFile;
var
  Errors: TStringList;
  Host: TGocciaMemorySnapshotHost;
  HostRef: IGocciaSnapshotHost;
  State: TGocciaSnapshotState;
begin
  Host := TGocciaMemorySnapshotHost.Create;
  HostRef := Host;
  Host.WriteSnapshotFile(
    '// Vitest Snapshot v1, https://vitest.dev/guide/snapshot.html' + #10);
  State := TGocciaSnapshotState.Create(HostRef, sumAll);
  Errors := TStringList.Create;
  try
    State.Finish(Errors);
    Expect<Boolean>(Host.SnapshotExists).ToBe(False);
  finally
    Errors.Free;
    State.Free;
    HostRef := nil;
  end;
end;

procedure TSnapshotStateTests.TestLocalRunCreatesMissingSnapshot;
var
  Errors: TStringList;
  Failure: string;
  Host: TGocciaMemorySnapshotHost;
  HostRef: IGocciaSnapshotHost;
  State: TGocciaSnapshotState;
begin
  Host := TGocciaMemorySnapshotHost.Create;
  HostRef := Host;
  State := TGocciaSnapshotState.Create(HostRef, sumNew);
  Errors := TStringList.Create;
  try
    Expect<Boolean>(State.MatchExternal('suite > creates', '', '42', Failure)).ToBe(True);
    State.Finish(Errors);
    Expect<Integer>(Errors.Count).ToBe(0);
    Expect<Boolean>(Host.SnapshotExists).ToBe(True);
    Expect<Boolean>(Pos('exports[`suite > creates 1`] = `42`;',
      Host.SnapshotContent) > 0).ToBe(True);
  finally
    Errors.Free;
    State.Free;
    HostRef := nil;
  end;
end;

procedure TSnapshotStateTests.TestNoUpdateFailsMissingSnapshot;
var
  Failure: string;
  HostRef: IGocciaSnapshotHost;
  State: TGocciaSnapshotState;
begin
  HostRef := TGocciaMemorySnapshotHost.Create;
  State := TGocciaSnapshotState.Create(HostRef, sumNone);
  try
    Expect<Boolean>(State.MatchExternal('missing', '', '42', Failure)).ToBe(False);
    Expect<Boolean>(Pos('is missing', Failure) > 0).ToBe(True);
  finally
    State.Free;
    HostRef := nil;
  end;
end;

procedure TSnapshotStateTests.TestNoUpdateFailsStaleSnapshot;
var
  Failure: string;
  Host: TGocciaMemorySnapshotHost;
  HostRef: IGocciaSnapshotHost;
  State: TGocciaSnapshotState;
begin
  Host := TGocciaMemorySnapshotHost.Create;
  HostRef := Host;
  Host.WriteSnapshotFile('// Snapshot v1' + #10#10 +
    'exports[`stale 1`] = `old`;' + #10);
  State := TGocciaSnapshotState.Create(HostRef, sumNew);
  try
    Expect<Boolean>(State.MatchExternal('stale', '', 'new', Failure)).ToBe(False);
    Expect<Boolean>(Pos('mismatched', Failure) > 0).ToBe(True);
  finally
    State.Free;
    HostRef := nil;
  end;
end;

procedure TSnapshotStateTests.TestUpdateReplacesStaleAndRemovesObsolete;
var
  Errors: TStringList;
  Failure: string;
  Host: TGocciaMemorySnapshotHost;
  HostRef: IGocciaSnapshotHost;
  State: TGocciaSnapshotState;
begin
  Host := TGocciaMemorySnapshotHost.Create;
  HostRef := Host;
  Host.WriteSnapshotFile('// Snapshot v1' + #10#10 +
    'exports[`kept 1`] = `old`;' + #10#10 +
    'exports[`obsolete 1`] = `gone`;' + #10);
  State := TGocciaSnapshotState.Create(HostRef, sumAll);
  Errors := TStringList.Create;
  try
    Expect<Boolean>(State.MatchExternal('kept', '', 'new', Failure)).ToBe(True);
    State.Finish(Errors);
    Expect<Integer>(Errors.Count).ToBe(0);
    Expect<Boolean>(Pos('exports[`kept 1`] = `new`;',
      Host.SnapshotContent) > 0).ToBe(True);
    Expect<Boolean>(Pos('obsolete', Host.SnapshotContent) = 0).ToBe(True);
  finally
    Errors.Free;
    State.Free;
    HostRef := nil;
  end;
end;

procedure TSnapshotStateTests.TestSnapshotFileRoundTripsEscapedContent;
var
  Errors: TStringList;
  Failure: string;
  Host: TGocciaMemorySnapshotHost;
  HostRef: IGocciaSnapshotHost;
  State: TGocciaSnapshotState;
begin
  Host := TGocciaMemorySnapshotHost.Create;
  HostRef := Host;
  State := TGocciaSnapshotState.Create(HostRef, sumNew);
  Errors := TStringList.Create;
  try
    Expect<Boolean>(State.MatchExternal('escaped', '',
      'a`b\c${value}', Failure)).ToBe(True);
    State.Finish(Errors);
  finally
    Errors.Free;
    State.Free;
  end;

  State := TGocciaSnapshotState.Create(HostRef, sumNone);
  try
    Expect<Boolean>(State.MatchExternal('escaped', '',
      'a`b\c${value}', Failure)).ToBe(True);
  finally
    State.Free;
    HostRef := nil;
  end;
end;

procedure TSnapshotStateTests.TestCheckedKeyCountsAndKeepsItsSnapshot;
var
  Errors: TStringList;
  Failure: string;
  Host: TGocciaMemorySnapshotHost;
  HostRef: IGocciaSnapshotHost;
  State: TGocciaSnapshotState;
begin
  Host := TGocciaMemorySnapshotHost.Create;
  HostRef := Host;
  Host.WriteSnapshotFile('// Snapshot v1' + #10#10 +
    'exports[`t 1`] = `one`;' + #10#10 +
    'exports[`t 2`] = `two`;' + #10#10 +
    'exports[`t > h 1`] = `three`;' + #10);
  State := TGocciaSnapshotState.Create(HostRef, sumAll);
  Errors := TStringList.Create;
  try
    { a matcher that stopped early: t 1 is counted and checked }
    State.CheckKey('t', '', False);
    { an inline matcher's: t > h 1 is counted, its external entry left unchecked }
    State.CheckKey('t', 'h', True);
    { a key no file holds writes nothing }
    State.CheckKey('new', '', False);
    Expect<Boolean>(State.MatchExternal('t', '', 'two', Failure)).ToBe(True);
    State.Finish(Errors);
    Expect<Integer>(Errors.Count).ToBe(0);
    Expect<Boolean>(Pos('exports[`t 1`] = `one`;', Host.SnapshotContent) > 0)
      .ToBe(True);
    Expect<Boolean>(Pos('exports[`t 2`] = `two`;', Host.SnapshotContent) > 0)
      .ToBe(True);
    Expect<Boolean>(Pos('t > h 1', Host.SnapshotContent) > 0).ToBe(False);
    Expect<Boolean>(Pos('new 1', Host.SnapshotContent) > 0).ToBe(False);
  finally
    Errors.Free;
    State.Free;
    HostRef := nil;
  end;
end;

procedure TSnapshotStateTests.TestCheckedKeyWritesNoSnapshotFile;
var
  Errors: TStringList;
  Host: TGocciaMemorySnapshotHost;
  HostRef: IGocciaSnapshotHost;
  State: TGocciaSnapshotState;
begin
  Host := TGocciaMemorySnapshotHost.Create;
  HostRef := Host;
  State := TGocciaSnapshotState.Create(HostRef, sumAll);
  Errors := TStringList.Create;
  try
    { a matcher that stopped early, with no snapshot file yet }
    State.CheckKey('t', '', False);
    State.CheckKey('t', 'h', True);
    State.Finish(Errors);
    Expect<Integer>(Errors.Count).ToBe(0);
    Expect<Boolean>(Host.SnapshotExists).ToBe(False);
  finally
    Errors.Free;
    State.Free;
    HostRef := nil;
  end;
end;

class procedure TSnapshotStateTests.CountHold(const ABytes: Int64);
begin
  Inc(FHeldCalls);
  if FHeldCalls = FRefuseAt then
    raise EOutOfMemory.Create('refused');
end;

{ a counter for each key, one record for a snapshot with its key, one for all edits of an inline snapshot; a refusal
  stores nothing }
procedure TSnapshotStateTests.TestKeptTextIsHeldBeforeItIsStored;
var
  Errors: TStringList;
  Failure: string;
  Host: TGocciaMemorySnapshotHost;
  HostRef: IGocciaSnapshotHost;
  Raised: string;
  State: TGocciaSnapshotState;
begin
  Host := TGocciaMemorySnapshotHost.Create;
  HostRef := Host;
  State := TGocciaSnapshotState.Create(HostRef, sumAll);
  Errors := TStringList.Create;
  try
    FHeldCalls := 0;
    FRefuseAt := 0;
    State.OnHold := @CountHold;
    State.MatchExternal('kept', '', 'value', Failure);
    Expect<Integer>(FHeldCalls).ToBe(2);
    State.MatchInline('inline', '', 'value', '', False, 'example.js', 7, 12, 0, Failure);
    Expect<Integer>(FHeldCalls).ToBe(4);
    { the same place again: the key's counter is there, and so is the edit }
    State.MatchInline('inline', '', 'value', '', False, 'example.js', 7, 12, 0, Failure);
    Expect<Integer>(FHeldCalls).ToBe(4);
    Expect<Integer>(Host.InlineEditCount).ToBe(1);
    { another text there is no second edit }
    Raised := '';
    try
      State.MatchInline('inline', '', 'other', '', False, 'example.js', 7, 12, 0, Failure);
    except
      on E: Exception do
        Raised := E.Message;
    end;
    Expect<string>(Raised).ToBe('Conflicting inline snapshots at example.js:7:12');
    Expect<Integer>(Host.InlineEditCount).ToBe(1);
    State.CheckKey('checked', 'hint', False);
    Expect<Integer>(FHeldCalls).ToBe(5);
    { the snapshot itself is refused, and then an inline one }
    FRefuseAt := FHeldCalls + 2;
    Raised := '';
    try
      State.MatchExternal('refused', '', 'value', Failure);
    except
      on E: EOutOfMemory do
        Raised := E.Message;
    end;
    Expect<string>(Raised).ToBe('refused');
    Expect<Integer>(FHeldCalls).ToBe(FRefuseAt);
    FRefuseAt := FHeldCalls + 2;
    Raised := '';
    try
      State.MatchInline('refused too', '', 'value', '', False, 'example.js', 9, 12, 0, Failure);
    except
      on E: EOutOfMemory do
        Raised := E.Message;
    end;
    Expect<string>(Raised).ToBe('refused');
    Expect<Integer>(Host.InlineEditCount).ToBe(1);
    State.Finish(Errors);
    Expect<Integer>(Errors.Count).ToBe(0);
    Expect<Boolean>(Pos('exports[`kept 1`]', Host.SnapshotContent) > 0).ToBe(True);
    Expect<Integer>(Pos('refused', Host.SnapshotContent)).ToBe(0);
  finally
    Errors.Free;
    State.Free;
    HostRef := nil;
  end;
end;

{ a name that does not share the byte of its hash with AName, as one of 256 does by the seed of the process: a name that
  shares it has no number either once AName's counter had no room }
function NameWithAnotherHashByte(const AName: string): string;
begin
  Result := 'other';
  while (HashUnicodeString(UnicodeString(Result)) xor HashUnicodeString(UnicodeString(AName))) and $FF = 0 do
    Result := Result + '+';
end;

{ the test that asks for `seeded 1` has no room for the name's counter: --update-snapshots does not take that for a
  snapshot that no test has, and the test's second snapshot does not take the first one's place. Another name goes on }
procedure TSnapshotStateTests.TestRefusedHoldKeepsUncheckedSnapshots;
const
  NEW_VALUE: array[TGocciaSnapshotUpdateMode] of string = ('value', 'value', 'changed');
var
  Errors: TStringList;
  Failure: string;
  Host: TGocciaMemorySnapshotHost;
  HostRef: IGocciaSnapshotHost;
  Mode: TGocciaSnapshotUpdateMode;
  Other: string;
  Refused: Boolean;
  State: TGocciaSnapshotState;
begin
  Other := NameWithAnotherHashByte('seeded');
  for Mode in [sumNone, sumAll] do
  begin
    Host := TGocciaMemorySnapshotHost.Create;
    HostRef := Host;
    Host.WriteSnapshotFile('// Snapshot v1' + #10#10 +
      'exports[`' + Other + ' 1`] = `value`;' + #10#10 +
      'exports[`seeded 1`] = `value`;' + #10#10 +
      'exports[`seeded 2`] = `second`;' + #10);
    State := TGocciaSnapshotState.Create(HostRef, Mode);
    Errors := TStringList.Create;
    try
      FHeldCalls := 0;
      FRefuseAt := 1;
      State.OnHold := @CountHold;
      Refused := False;
      try
        State.MatchExternal('seeded', '', 'value', Failure);
      except
        on EOutOfMemory do
          Refused := True;
      end;
      Expect<Boolean>(Refused).ToBe(True);
      Expect<Boolean>(State.MatchExternal('seeded', '', 'second', Failure)).ToBe(False);
      Expect<string>(Failure).ToBe('Snapshot `seeded` has no number: there was no memory to count an earlier one');
      Expect<Boolean>(State.MatchInline('seeded', '', 'second', '', False, 'example.js', 3, 5, 0, Failure)).ToBe(False);
      Expect<Boolean>(State.MatchExternal(Other, '', NEW_VALUE[Mode], Failure)).ToBe(True);
      State.Finish(Errors);
      Expect<Integer>(Errors.Count).ToBe(0);
      Expect<Boolean>(Host.SnapshotExists).ToBe(True);
      Expect<Integer>(Host.InlineEditCount).ToBe(0);
      Expect<Boolean>(Pos('exports[`' + Other + ' 1`] = `' + NEW_VALUE[Mode] + '`;', Host.SnapshotContent) > 0).ToBe(True);
      Expect<Boolean>(Pos('exports[`seeded 1`] = `value`;', Host.SnapshotContent) > 0).ToBe(True);
      Expect<Boolean>(Pos('exports[`seeded 2`] = `second`;', Host.SnapshotContent) > 0).ToBe(True);
    finally
      Errors.Free;
      State.Free;
      HostRef := nil;
    end;
  end;
end;

procedure TSnapshotStateTests.TestInlineSnapshotQueuesSourceEdit;
var
  Errors: TStringList;
  Failure: string;
  Host: TGocciaMemorySnapshotHost;
  HostRef: IGocciaSnapshotHost;
  State: TGocciaSnapshotState;
begin
  Host := TGocciaMemorySnapshotHost.Create;
  HostRef := Host;
  State := TGocciaSnapshotState.Create(HostRef, sumNew);
  Errors := TStringList.Create;
  try
    Expect<Boolean>(State.MatchInline('inline', '', 'value', '', False,
      'inline.test.js', 4, 28, 0, Failure)).ToBe(True);
    State.Finish(Errors);
    Expect<Integer>(Host.InlineEditCount).ToBe(1);
    Expect<Integer>(Host.InlineEdit(0).Line).ToBe(4);
    Expect<string>(Host.InlineEdit(0).SourcePath).ToBe('inline.test.js');
    Expect<Integer>(Host.InlineEdit(0).Column).ToBe(28);
    Expect<Integer>(Host.InlineEdit(0).SnapshotArgumentIndex).ToBe(0);
    Expect<string>(Host.InlineEdit(0).Snapshot).ToBe('value');
    Expect<Boolean>(Host.Flushed).ToBe(True);
  finally
    Errors.Free;
    State.Free;
    HostRef := nil;
  end;
end;

procedure TSnapshotStateTests.TestExistingInlineSnapshotWorksWithoutPersistentSource;
var
  Failure: string;
  HostRef: IGocciaSnapshotHost;
  State: TGocciaSnapshotState;
begin
  HostRef := TGocciaMemorySnapshotHost.Create(False);
  State := TGocciaSnapshotState.Create(HostRef, sumNew);
  try
    Expect<Boolean>(State.MatchInline('stdin', '', 'value', 'value', True,
      '', 1, 1, 0, Failure)).ToBe(True);
  finally
    State.Free;
    HostRef := nil;
  end;
end;

procedure TSnapshotStateTests.TestMissingInlineSnapshotRejectsStdin;
var
  Failure: string;
  HostRef: IGocciaSnapshotHost;
  State: TGocciaSnapshotState;
begin
  HostRef := TGocciaMemorySnapshotHost.Create(False);
  State := TGocciaSnapshotState.Create(HostRef, sumNew);
  try
    Expect<Boolean>(State.MatchInline('stdin', '', 'value', '', False,
      '', 1, 1, 0, Failure)).ToBe(False);
    Expect<Boolean>(Pos('stdin', Failure) > 0).ToBe(True);
  finally
    State.Free;
    HostRef := nil;
  end;
end;

procedure TSnapshotStateTests.TestLoneSurrogatesRoundTripAndStayDistinct;
const
  LONE_HIGH = #$D800;
  LONE_HIGH_MAX = #$DBFF;
  LONE_LOW = #$DC00;
  LONE_LOW_MAX = #$DFFF;
  SURROGATE_PAIR = #$D83D#$DE00;
  BEFORE_SURROGATES = #$D7FF;
  AFTER_SURROGATES = #$E000;
  REPLACEMENT_CHAR = #$FFFD;
var
  Errors: TStringList;
  Failure: string;
  Host: TGocciaMemorySnapshotHost;
  HostRef: IGocciaSnapshotHost;
  State: TGocciaSnapshotState;
begin
  Host := TGocciaMemorySnapshotHost.Create;
  HostRef := Host;
  State := TGocciaSnapshotState.Create(HostRef, sumNew);
  Errors := TStringList.Create;
  try
    Expect<Boolean>(State.MatchExternal('high', '',
      '"a' + LONE_HIGH + 'b"', Failure)).ToBe(True);
    Expect<Boolean>(State.MatchExternal('low', '',
      '"a' + LONE_LOW + 'b"', Failure)).ToBe(True);
    Expect<Boolean>(State.MatchExternal('boundaries', '',
      '"' + BEFORE_SURROGATES + LONE_HIGH + '|' + LONE_HIGH_MAX + '|' +
      LONE_LOW + '|' + LONE_LOW_MAX + AFTER_SURROGATES +
      LONE_HIGH + LONE_LOW + LONE_HIGH_MAX + LONE_LOW_MAX + '"',
      Failure)).ToBe(True);
    Expect<Boolean>(State.MatchExternal('mixed', '',
      '"' + LONE_LOW + LONE_HIGH + LONE_HIGH + SURROGATE_PAIR +
      LONE_LOW + '\' + LONE_HIGH + '\uD800"', Failure)).ToBe(True);
    State.Finish(Errors);
    Expect<Integer>(Errors.Count).ToBe(0);
    Expect<Boolean>(Pos('exports[`high 1`] = `"a\uD800b"`;',
      Host.SnapshotContent) > 0).ToBe(True);
    Expect<Boolean>(Pos('exports[`low 1`] = `"a\uDC00b"`;',
      Host.SnapshotContent) > 0).ToBe(True);
    Expect<Boolean>(Pos('exports[`boundaries 1`] = `"' + BEFORE_SURROGATES +
      '\uD800|\uDBFF|\uDC00|\uDFFF' + AFTER_SURROGATES +
      LONE_HIGH + LONE_LOW + LONE_HIGH_MAX + LONE_LOW_MAX + '"`;',
      Host.SnapshotContent) > 0).ToBe(True);
    Expect<Boolean>(Pos('exports[`mixed 1`] = `"\uDC00\uD800\uD800' +
      SURROGATE_PAIR + '\uDC00\\\uD800\\uD800"`;',
      Host.SnapshotContent) > 0).ToBe(True);
  finally
    Errors.Free;
    State.Free;
  end;

  State := TGocciaSnapshotState.Create(HostRef, sumNone);
  try
    Expect<Boolean>(State.MatchExternal('high', '',
      '"a' + LONE_HIGH + 'b"', Failure)).ToBe(True);
    Expect<Boolean>(State.MatchExternal('low', '',
      '"a' + LONE_LOW + 'b"', Failure)).ToBe(True);
    Expect<Boolean>(State.MatchExternal('boundaries', '',
      '"' + BEFORE_SURROGATES + LONE_HIGH + '|' + LONE_HIGH_MAX + '|' +
      LONE_LOW + '|' + LONE_LOW_MAX + AFTER_SURROGATES +
      LONE_HIGH + LONE_LOW + LONE_HIGH_MAX + LONE_LOW_MAX + '"',
      Failure)).ToBe(True);
    Expect<Boolean>(State.MatchExternal('mixed', '',
      '"' + LONE_LOW + LONE_HIGH + LONE_HIGH + SURROGATE_PAIR +
      LONE_LOW + '\' + LONE_HIGH + '\uD800"', Failure)).ToBe(True);
  finally
    State.Free;
  end;

  State := TGocciaSnapshotState.Create(HostRef, sumNone);
  try
    Expect<Boolean>(State.MatchExternal('high', '', '"ab"', Failure)).ToBe(False);
    Expect<Boolean>(Pos('Expected: "a\uD800b"', Failure) > 0).ToBe(True);
    Expect<Boolean>(Pos('Received: "ab"', Failure) > 0).ToBe(True);
    Expect<Boolean>(State.MatchExternal('low', '', '"a' + LONE_HIGH + 'b"',
      Failure)).ToBe(False);
    Expect<Boolean>(Pos('Expected: "a\uDC00b"', Failure) > 0).ToBe(True);
    Expect<Boolean>(Pos('Received: "a\uD800b"', Failure) > 0).ToBe(True);
  finally
    State.Free;
  end;

  State := TGocciaSnapshotState.Create(HostRef, sumNone);
  try
    Expect<Boolean>(State.MatchExternal('high', '', '"a\uD800b"', Failure)).ToBe(False);
    Expect<Boolean>(Pos('Expected: "a\uD800b"', Failure) > 0).ToBe(True);
    Expect<Boolean>(Pos('Received: "a\\uD800b"', Failure) > 0).ToBe(True);
    Expect<Boolean>(State.MatchExternal('low', '',
      '"a' + REPLACEMENT_CHAR + 'b"', Failure)).ToBe(False);
  finally
    State.Free;
    HostRef := nil;
  end;
end;

procedure TSnapshotStateTests.TestLoneSurrogateKeysAndPreserve;
const
  LONE_HIGH = #$D800;
  LONE_LOW = #$DC00;
var
  Errors: TStringList;
  Failure: string;
  Host: TGocciaMemorySnapshotHost;
  HostRef: IGocciaSnapshotHost;
  State: TGocciaSnapshotState;
begin
  Host := TGocciaMemorySnapshotHost.Create;
  HostRef := Host;
  State := TGocciaSnapshotState.Create(HostRef, sumNew);
  Errors := TStringList.Create;
  try
    Expect<Boolean>(State.MatchExternal('s' + LONE_HIGH + 'n', '', '"high"',
      Failure)).ToBe(True);
    Expect<Boolean>(State.MatchExternal('s\uDC00' + LONE_LOW + 'n', '', '"low"',
      Failure)).ToBe(True);
    Expect<Boolean>(State.MatchExternal('sn', '', '"plain"',
      Failure)).ToBe(True);
    Expect<Boolean>(State.MatchExternal('hinted', 'h' + LONE_HIGH, '"h-high"',
      Failure)).ToBe(True);
    Expect<Boolean>(State.MatchExternal('hinted', 'h' + LONE_LOW, '"h-low"',
      Failure)).ToBe(True);
    Expect<Boolean>(State.MatchExternal('hinted', 'h', '"h-plain"',
      Failure)).ToBe(True);
    State.Finish(Errors);
    Expect<Integer>(Errors.Count).ToBe(0);
    Expect<Boolean>(Pos('exports[`s\uD800n 1`] = `"high"`;',
      Host.SnapshotContent) > 0).ToBe(True);
    Expect<Boolean>(Pos('exports[`s\\uDC00\uDC00n 1`] = `"low"`;',
      Host.SnapshotContent) > 0).ToBe(True);
    Expect<Boolean>(Pos('exports[`sn 1`] = `"plain"`;',
      Host.SnapshotContent) > 0).ToBe(True);
    Expect<Boolean>(Pos('exports[`hinted > h\uD800 1`] = `"h-high"`;',
      Host.SnapshotContent) > 0).ToBe(True);
    Expect<Boolean>(Pos('exports[`hinted > h\uDC00 1`] = `"h-low"`;',
      Host.SnapshotContent) > 0).ToBe(True);
    Expect<Boolean>(Pos('exports[`hinted > h 1`] = `"h-plain"`;',
      Host.SnapshotContent) > 0).ToBe(True);
  finally
    Errors.Free;
    State.Free;
  end;

  State := TGocciaSnapshotState.Create(HostRef, sumNone);
  Errors := TStringList.Create;
  try
    State.PreserveTestSnapshots('s' + LONE_HIGH + 'n');
    State.PreserveTestSnapshots('hinted');
    Expect<Boolean>(State.MatchExternal('sn', '', '"plain"',
      Failure)).ToBe(True);
    State.Finish(Errors);
    Expect<Integer>(Errors.Count).ToBe(1);
    Expect<string>(Errors[0]).ToBe('Obsolete snapshot: s\\uDC00\uDC00n 1');
  finally
    Errors.Free;
    State.Free;
    HostRef := nil;
  end;
end;

procedure TSnapshotStateTests.TestReadsLowercaseAndBracedUnicodeEscapes;
const
  LONE_HIGH = #$D800;
  LONE_LOW = #$DC00;
  SURROGATE_PAIR = #$D83D#$DE00;
var
  Failure: string;
  Host: TGocciaMemorySnapshotHost;
  HostRef: IGocciaSnapshotHost;
  State: TGocciaSnapshotState;
begin
  Host := TGocciaMemorySnapshotHost.Create;
  HostRef := Host;
  Host.WriteSnapshotFile('// Snapshot v1' + #10#10 +
    'exports[`escapes 1`] = `"a\ud800b\u{dc00}\u{1f600}"`;' + #10);
  State := TGocciaSnapshotState.Create(HostRef, sumNone);
  try
    Expect<Boolean>(State.MatchExternal('escapes', '',
      '"a' + LONE_HIGH + 'b' + LONE_LOW + SURROGATE_PAIR + '"',
      Failure)).ToBe(True);
  finally
    State.Free;
    HostRef := nil;
  end;
end;

procedure TSnapshotStateTests.TestMalformedAndPairUnicodeEscapes;
const
  SURROGATE_PAIR = #$D83D#$DE00;
var
  Failure: string;
  Host: TGocciaMemorySnapshotHost;
  HostRef: IGocciaSnapshotHost;
  State: TGocciaSnapshotState;
begin
  Host := TGocciaMemorySnapshotHost.Create;
  HostRef := Host;
  Host.WriteSnapshotFile('// Snapshot v1' + #10#10 +
    'exports[`bad-hex 1`] = `"\uZZZZ"`;' + #10#10 +
    'exports[`empty-brace 1`] = `"\u{}"`;' + #10#10 +
    'exports[`out-of-range 1`] = `"\u{110000}"`;' + #10#10 +
    'exports[`truncated 1`] = `\uD8`;' + #10#10 +
    'exports[`escaped-backslash 1`] = `"\u005CuD800"`;' + #10#10 +
    'exports[`pair-escapes 1`] = `"\uD83D\uDE00"`;' + #10);
  State := TGocciaSnapshotState.Create(HostRef, sumNone);
  try
    Expect<Boolean>(State.MatchExternal('bad-hex', '', '"uZZZZ"', Failure)).ToBe(True);
    Expect<Boolean>(State.MatchExternal('empty-brace', '', '"u{}"', Failure)).ToBe(True);
    Expect<Boolean>(State.MatchExternal('out-of-range', '', '"u{110000}"',
      Failure)).ToBe(True);
    Expect<Boolean>(State.MatchExternal('truncated', '', 'uD8', Failure)).ToBe(True);
    Expect<Boolean>(State.MatchExternal('escaped-backslash', '', '"\uD800"',
      Failure)).ToBe(True);
    Expect<Boolean>(State.MatchExternal('pair-escapes', '',
      '"' + SURROGATE_PAIR + '"', Failure)).ToBe(True);
  finally
    State.Free;
    HostRef := nil;
  end;
end;

begin
  TestRunnerProgram.AddSuite(TSnapshotStateTests.Create('Snapshot state'));
  TestRunnerProgram.Run;
  ExitCode := TestResultToExitCode;
end.
