program Goccia.TestRunner.SnapshotHost.Test;

{$I Goccia.inc}

uses
  {$IFDEF UNIX}BaseUnix,{$ENDIF}
  StrUtils,
  SysUtils,

  Goccia.FileUtils,
  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem,

  Goccia.Builtins.Testing.Snapshots,
  Goccia.TestRunner.SnapshotHost,
  Goccia.TextFiles;

type
  TSnapshotHostTests = class(TTestSuite)
  private
    FTempDir: string;

    procedure WriteSource(const APath, ASource: string);
    function MethodCallColumn(const ALine: string): Integer;

    procedure TestWritesExternalSnapshotBesideSource;
    procedure TestInsertsInlineSnapshot;
    procedure TestReplacesExistingInlineSnapshot;
    procedure TestPreservesPropertyShapeArgument;
    procedure TestRewritesTwoCallsOnSameLine;
    procedure TestResolvesArgumentDebugLocation;
    procedure TestRewritesSchemaShapeWithArrowRegExp;
    procedure TestRewritesCapturedModuleSource;
    procedure TestResolvesExpressionDebugLocation;
    procedure TestRewritesAfterUnicodeLineSeparator;
    procedure TestRewritesWithNonBreakingSpaceBeforeArguments;
    procedure TestRejectsLateFlushFromPreviousRun;
    procedure TestRefusesSymlinkedSnapshotFile;
    procedure TestRefusesSymlinkedSnapshotDirectory;
    procedure TestEscapesLoneSurrogatesInInlineSnapshots;
  public
    procedure SetupTests; override;
    procedure BeforeEach; override;
    procedure AfterEach; override;
  end;

procedure TSnapshotHostTests.SetupTests;
begin
  Test('Writes external snapshot beside source',
    TestWritesExternalSnapshotBesideSource);
  Test('Inserts an inline snapshot', TestInsertsInlineSnapshot);
  Test('Replaces an existing inline snapshot',
    TestReplacesExistingInlineSnapshot);
  Test('Preserves property shape argument',
    TestPreservesPropertyShapeArgument);
  Test('Rewrites two calls on the same line',
    TestRewritesTwoCallsOnSameLine);
  Test('Resolves bytecode argument debug location',
    TestResolvesArgumentDebugLocation);
  Test('Rewrites schema shape containing an arrow regular expression',
    TestRewritesSchemaShapeWithArrowRegExp);
  Test('Rewrites the source captured at the assertion call site',
    TestRewritesCapturedModuleSource);
  Test('Resolves bytecode expression-start debug locations',
    TestResolvesExpressionDebugLocation);
  Test('Rewrites after a Unicode line separator',
    TestRewritesAfterUnicodeLineSeparator);
  Test('Rewrites with non-breaking space before matcher arguments',
    TestRewritesWithNonBreakingSpaceBeforeArguments);
  {$IFDEF UNIX}
  Test('Refuses a snapshot file that is a symbolic link',
    TestRefusesSymlinkedSnapshotFile);
  Test('Refuses a __snapshots__ directory that is a symbolic link',
    TestRefusesSymlinkedSnapshotDirectory);
  {$ELSE}
  Skip('Refuses a snapshot file that is a symbolic link',
    TestRefusesSymlinkedSnapshotFile,
    'links are not available on this platform');
  Skip('Refuses a __snapshots__ directory that is a symbolic link',
    TestRefusesSymlinkedSnapshotDirectory,
    'links are not available on this platform');
  {$ENDIF}
  Test('Rejects a late inline flush from the previous run',
    TestRejectsLateFlushFromPreviousRun);
  Test('Escapes lone surrogates in inline snapshots',
    TestEscapesLoneSurrogatesInInlineSnapshots);
end;

procedure TSnapshotHostTests.BeforeEach;
begin
  ResetPendingInlineSnapshots;
  FTempDir := CreateUniqueTempDir('goccia_snapshot_host_');
end;

procedure TSnapshotHostTests.AfterEach;
begin
  if DirectoryExists(FTempDir) then
    RemoveTempTree(FTempDir);
end;

procedure TSnapshotHostTests.WriteSource(const APath, ASource: string);
begin
  WriteUTF8FileText(APath, ASource);
end;

function TSnapshotHostTests.MethodCallColumn(const ALine: string): Integer;
begin
  Result := Pos('toMatchInlineSnapshot(', ALine) +
    Length('toMatchInlineSnapshot');
end;

procedure TSnapshotHostTests.TestWritesExternalSnapshotBesideSource;
var
  Host: TGocciaTestRunnerSnapshotHost;
  HostRef: IGocciaSnapshotHost;
  SnapshotPath, SourcePath: string;
begin
  SourcePath := FTempDir + PathDelim + 'example.test.js';
  WriteSource(SourcePath, 'test("example", () => {});' + #10);
  Host := TGocciaTestRunnerSnapshotHost.Create(SourcePath);
  HostRef := Host;
  try
    Host.WriteSnapshotFile('// snapshot' + #10);
    SnapshotPath := FTempDir + PathDelim + '__snapshots__' + PathDelim +
      'example.test.js.snap';
    Expect<Boolean>(FileExists(SnapshotPath)).ToBe(True);
    Expect<string>(ReadUTF8FileText(SnapshotPath)).ToBe(
      '// snapshot' + #10);
  finally
    HostRef := nil;
  end;
end;

{ A clone can commit the .snap file as a link to a file outside the project;
  updating the snapshot must not overwrite (or read, or delete) its target. }
procedure TSnapshotHostTests.TestRefusesSymlinkedSnapshotFile;
{$IFDEF UNIX}
var
  Host: TGocciaTestRunnerSnapshotHost;
  HostRef: IGocciaSnapshotHost;
  Content, SnapshotPath, SourcePath, VictimPath: string;
  Refused: Boolean;
begin
  SourcePath := FTempDir + PathDelim + 'example.test.js';
  WriteSource(SourcePath, 'test("example", () => {});' + #10);
  VictimPath := FTempDir + PathDelim + 'victim.txt';
  WriteSource(VictimPath, 'VICTIM' + #10);
  ForceDirectories(FTempDir + PathDelim + '__snapshots__');
  SnapshotPath := FTempDir + PathDelim + '__snapshots__' + PathDelim +
    'example.test.js.snap';
  Expect<Integer>(fpSymlink(PAnsiChar(AnsiString(VictimPath)),
    PAnsiChar(AnsiString(SnapshotPath)))).ToBe(0);
  Host := TGocciaTestRunnerSnapshotHost.Create(SourcePath);
  HostRef := Host;
  try
    Refused := False;
    try
      Host.WriteSnapshotFile('// snapshot' + #10);
    except
      on E: Exception do
        Refused := Pos('symbolic link', E.Message) > 0;
    end;
    Expect<Boolean>(Refused).ToBe(True);
    Refused := False;
    try
      Host.ReadSnapshotFile(Content);
    except
      on E: Exception do
        Refused := Pos('symbolic link', E.Message) > 0;
    end;
    Expect<Boolean>(Refused).ToBe(True);
    Expect<string>(ReadUTF8FileText(VictimPath)).ToBe('VICTIM' + #10);
    Expect<Boolean>(HostPathIsSymlink(SnapshotPath)).ToBe(True);
  finally
    HostRef := nil;
    DeleteFile(SnapshotPath);
  end;
end;
{$ELSE}
begin
end;
{$ENDIF}

{ Likewise for the __snapshots__ directory: a link to a directory outside the
  project must not receive a snapshot file. }
procedure TSnapshotHostTests.TestRefusesSymlinkedSnapshotDirectory;
{$IFDEF UNIX}
var
  Host: TGocciaTestRunnerSnapshotHost;
  HostRef: IGocciaSnapshotHost;
  OutsidePath, SnapshotDirectory, SourcePath: string;
  Refused: Boolean;
begin
  SourcePath := FTempDir + PathDelim + 'example.test.js';
  WriteSource(SourcePath, 'test("example", () => {});' + #10);
  OutsidePath := FTempDir + PathDelim + 'outside';
  ForceDirectories(OutsidePath);
  SnapshotDirectory := FTempDir + PathDelim + '__snapshots__';
  Expect<Integer>(fpSymlink(PAnsiChar(AnsiString(OutsidePath)),
    PAnsiChar(AnsiString(SnapshotDirectory)))).ToBe(0);
  Host := TGocciaTestRunnerSnapshotHost.Create(SourcePath);
  HostRef := Host;
  try
    Refused := False;
    try
      Host.WriteSnapshotFile('// snapshot' + #10);
    except
      on E: Exception do
        Refused := Pos('symbolic link', E.Message) > 0;
    end;
    Expect<Boolean>(Refused).ToBe(True);
    Expect<Boolean>(FileExists(OutsidePath + PathDelim +
      'example.test.js.snap')).ToBe(False);
  finally
    HostRef := nil;
    DeleteFile(SnapshotDirectory);
  end;
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure TSnapshotHostTests.TestInsertsInlineSnapshot;
var
  Edit: TGocciaInlineSnapshotEdit;
  Host: TGocciaTestRunnerSnapshotHost;
  HostRef: IGocciaSnapshotHost;
  Line, Source, SourcePath: string;
begin
  Line := '  expect("hello").toMatchInlineSnapshot();';
  Source := 'test("example", () => {' + #10 + Line + #10 + '});' + #10;
  SourcePath := FTempDir + PathDelim + 'inline.test.js';
  WriteSource(SourcePath, Source);
  Host := TGocciaTestRunnerSnapshotHost.Create(SourcePath);
  HostRef := Host;
  try
    Edit.Line := 2;
    Edit.Column := MethodCallColumn(Line);
    Edit.SnapshotArgumentIndex := 0;
    Edit.Snapshot := '"hello"';
    Host.QueueInlineSnapshot(Edit);
    Host.FlushInlineSnapshots;
    FlushPendingInlineSnapshots;
    Source := ReadUTF8FileText(SourcePath);
    Expect<Boolean>(Pos('toMatchInlineSnapshot(`"hello"`)', Source) > 0)
      .ToBe(True);
  finally
    HostRef := nil;
  end;
end;

procedure TSnapshotHostTests.TestReplacesExistingInlineSnapshot;
var
  Edit: TGocciaInlineSnapshotEdit;
  Host: TGocciaTestRunnerSnapshotHost;
  HostRef: IGocciaSnapshotHost;
  Line, Source, SourcePath: string;
begin
  Line := '  expect("new").toMatchInlineSnapshot(`"old"`);';
  Source := 'test("example", () => {' + #10 + Line + #10 + '});' + #10;
  SourcePath := FTempDir + PathDelim + 'replace.test.js';
  WriteSource(SourcePath, Source);
  Host := TGocciaTestRunnerSnapshotHost.Create(SourcePath);
  HostRef := Host;
  try
    Edit.Line := 2;
    Edit.Column := MethodCallColumn(Line);
    Edit.SnapshotArgumentIndex := 0;
    Edit.Snapshot := '"new"';
    Host.QueueInlineSnapshot(Edit);
    Host.FlushInlineSnapshots;
    FlushPendingInlineSnapshots;
    Source := ReadUTF8FileText(SourcePath);
    Expect<Boolean>(Pos('toMatchInlineSnapshot(`"new"`)', Source) > 0)
      .ToBe(True);
    Expect<Boolean>(Pos('"old"', Source) = 0).ToBe(True);
  finally
    HostRef := nil;
  end;
end;

procedure TSnapshotHostTests.TestPreservesPropertyShapeArgument;
var
  Edit: TGocciaInlineSnapshotEdit;
  Host: TGocciaTestRunnerSnapshotHost;
  HostRef: IGocciaSnapshotHost;
  Line, Source, SourcePath: string;
begin
  Line := '  expect(value).toMatchInlineSnapshot({ value: ' +
    'expect.stringMatching(/a[)]/) });';
  Source := 'test("example", () => {' + #10 + Line + #10 + '});' + #10;
  SourcePath := FTempDir + PathDelim + 'properties.test.js';
  WriteSource(SourcePath, Source);
  Host := TGocciaTestRunnerSnapshotHost.Create(SourcePath);
  HostRef := Host;
  try
    Edit.Line := 2;
    Edit.Column := MethodCallColumn(Line);
    Edit.SnapshotArgumentIndex := 1;
    Edit.Snapshot := '{' + #10 + '  "value": StringMatching /a[)]/,' + #10 + '}';
    Host.QueueInlineSnapshot(Edit);
    Host.FlushInlineSnapshots;
    FlushPendingInlineSnapshots;
    Source := ReadUTF8FileText(SourcePath);
    Expect<Boolean>(Pos('expect.stringMatching(/a[)]/) }, `', Source) > 0)
      .ToBe(True);
    Expect<Boolean>(Pos('    {' + #10 + '      "value"', Source) > 0)
      .ToBe(True);
  finally
    HostRef := nil;
  end;
end;

procedure TSnapshotHostTests.TestRewritesTwoCallsOnSameLine;
var
  FirstEdit, SecondEdit: TGocciaInlineSnapshotEdit;
  FirstName, Line, Source, SourcePath: string;
  Host: TGocciaTestRunnerSnapshotHost;
  HostRef: IGocciaSnapshotHost;
begin
  FirstName := 'toMatchInlineSnapshot(';
  Line := 'expect("left").toMatchInlineSnapshot(); ' +
    'expect("right").toMatchInlineSnapshot();';
  SourcePath := FTempDir + PathDelim + 'same-line.test.js';
  WriteSource(SourcePath, Line + #10);
  Host := TGocciaTestRunnerSnapshotHost.Create(SourcePath);
  HostRef := Host;
  try
    FirstEdit.Line := 1;
    FirstEdit.Column := Pos(FirstName, Line) + Length(FirstName) - 1;
    FirstEdit.SnapshotArgumentIndex := 0;
    FirstEdit.Snapshot := '"left"';
    SecondEdit := FirstEdit;
    SecondEdit.Column := PosEx(FirstName, Line,
      FirstEdit.Column + 1) + Length(FirstName) - 1;
    SecondEdit.Snapshot := '"right"';
    Host.QueueInlineSnapshot(FirstEdit);
    Host.QueueInlineSnapshot(SecondEdit);
    Host.FlushInlineSnapshots;
    FlushPendingInlineSnapshots;
    Source := ReadUTF8FileText(SourcePath);
    Expect<Boolean>(Pos('toMatchInlineSnapshot(`"left"`)', Source) > 0)
      .ToBe(True);
    Expect<Boolean>(Pos('toMatchInlineSnapshot(`"right"`)', Source) > 0)
      .ToBe(True);
  finally
    HostRef := nil;
  end;
end;

procedure TSnapshotHostTests.TestResolvesArgumentDebugLocation;
var
  Edit: TGocciaInlineSnapshotEdit;
  Host: TGocciaTestRunnerSnapshotHost;
  HostRef: IGocciaSnapshotHost;
  Line, Source, SourcePath: string;
begin
  Line := '  expect("new").toMatchInlineSnapshot(`"old"`);';
  Source := 'test("example", () => {' + #10 + Line + #10 + '});' + #10;
  SourcePath := FTempDir + PathDelim + 'debug-location.test.js';
  WriteSource(SourcePath, Source);
  Host := TGocciaTestRunnerSnapshotHost.Create(SourcePath);
  HostRef := Host;
  try
    Edit.Line := 2;
    Edit.Column := Pos('`"old"`', Line);
    Edit.SnapshotArgumentIndex := 0;
    Edit.Snapshot := '"new"';
    Host.QueueInlineSnapshot(Edit);
    Host.FlushInlineSnapshots;
    FlushPendingInlineSnapshots;
    Source := ReadUTF8FileText(SourcePath);
    Expect<Boolean>(Pos('toMatchInlineSnapshot(`"new"`)', Source) > 0)
      .ToBe(True);
  finally
    HostRef := nil;
  end;
end;

procedure TSnapshotHostTests.TestRewritesSchemaShapeWithArrowRegExp;
var
  Edit: TGocciaInlineSnapshotEdit;
  Host: TGocciaTestRunnerSnapshotHost;
  HostRef: IGocciaSnapshotHost;
  Line, Source, SourcePath: string;
begin
  Line := '  expect(value).toMatchInlineSnapshot({ value: ' +
    'expect.schemaMatching({"~standard": { validate: value => ' +
    '/}/.test(value) ? { value } : { issues: [1] }, ' +
    'check(value) { return /[,)]/.test(value); } }}) });';
  Source := 'test("example", () => {' + #10 + Line + #10 + '});' + #10;
  SourcePath := FTempDir + PathDelim + 'schema-regexp.test.js';
  WriteSource(SourcePath, Source);
  Host := TGocciaTestRunnerSnapshotHost.Create(SourcePath);
  HostRef := Host;
  try
    Edit.Line := 2;
    Edit.Column := MethodCallColumn(Line);
    Edit.SnapshotArgumentIndex := 1;
    Edit.Snapshot := '{' + #10 + '  "value": SchemaMatching,' + #10 + '}';
    Host.QueueInlineSnapshot(Edit);
    Host.FlushInlineSnapshots;
    FlushPendingInlineSnapshots;
    Source := ReadUTF8FileText(SourcePath);
    Expect<Boolean>(Pos('/}/.test(value)', Source) > 0).ToBe(True);
    Expect<Boolean>(Pos('/[,)]/.test(value)', Source) > 0).ToBe(True);
    Expect<Boolean>(Pos('}) }, `' + #10 + '    {', Source) > 0).ToBe(True);
  finally
    HostRef := nil;
  end;
end;

procedure TSnapshotHostTests.TestRewritesCapturedModuleSource;
var
  Edit: TGocciaInlineSnapshotEdit;
  EntryPath, HelperPath, HelperSource, Line: string;
  Host: TGocciaTestRunnerSnapshotHost;
  HostRef: IGocciaSnapshotHost;
begin
  EntryPath := FTempDir + PathDelim + 'entry.test.js';
  HelperPath := FTempDir + PathDelim + 'helper.js';
  WriteSource(EntryPath, 'import "./helper.js";' + #10);
  Line := 'expect("helper").toMatchInlineSnapshot();';
  WriteSource(HelperPath, Line + #10);
  Host := TGocciaTestRunnerSnapshotHost.Create(EntryPath);
  HostRef := Host;
  try
    Edit.SourcePath := HelperPath;
    Edit.Line := 1;
    Edit.Column := MethodCallColumn(Line);
    Edit.SnapshotArgumentIndex := 0;
    Edit.Snapshot := '"helper"';
    Host.QueueInlineSnapshot(Edit);
    Host.FlushInlineSnapshots;
    FlushPendingInlineSnapshots;
    HelperSource := ReadUTF8FileText(HelperPath);
    Expect<Boolean>(Pos('toMatchInlineSnapshot(`"helper"`)',
      HelperSource) > 0).ToBe(True);
    Expect<string>(ReadUTF8FileText(EntryPath)).ToBe(
      'import "./helper.js";' + #10);
  finally
    HostRef := nil;
  end;
end;

procedure TSnapshotHostTests.TestResolvesExpressionDebugLocation;
var
  Edit: TGocciaInlineSnapshotEdit;
  Host: TGocciaTestRunnerSnapshotHost;
  HostRef: IGocciaSnapshotHost;
  Line, Source, SourcePath: string;
begin
  Line := '  expect("new").toMatchInlineSnapshot();';
  Source := 'test("example", () => {' + #10 + Line + #10 + '});' + #10;
  SourcePath := FTempDir + PathDelim + 'expression-location.test.js';
  WriteSource(SourcePath, Source);
  Host := TGocciaTestRunnerSnapshotHost.Create(SourcePath);
  HostRef := Host;
  try
    Edit.Line := 2;
    Edit.Column := Pos('expect(', Line);
    Edit.SnapshotArgumentIndex := 0;
    Edit.Snapshot := '"new"';
    Host.QueueInlineSnapshot(Edit);
    Host.FlushInlineSnapshots;
    FlushPendingInlineSnapshots;
    Source := ReadUTF8FileText(SourcePath);
    Expect<Boolean>(Pos('toMatchInlineSnapshot(`"new"`)', Source) > 0)
      .ToBe(True);
  finally
    HostRef := nil;
  end;
end;

procedure TSnapshotHostTests.TestRewritesAfterUnicodeLineSeparator;
const
  LINE_SEPARATOR = #$2028;
var
  Edit: TGocciaInlineSnapshotEdit;
  Host: TGocciaTestRunnerSnapshotHost;
  HostRef: IGocciaSnapshotHost;
  Line, Source, SourcePath: string;
begin
  Line := 'expect("unicode line").toMatchInlineSnapshot();';
  Source := 'test("first", () => expect(true).toBe(true));' +
    LINE_SEPARATOR + Line;
  SourcePath := FTempDir + PathDelim + 'unicode-line.test.js';
  WriteSource(SourcePath, Source);
  Host := TGocciaTestRunnerSnapshotHost.Create(SourcePath);
  HostRef := Host;
  try
    Edit.Line := 2;
    Edit.Column := MethodCallColumn(Line);
    Edit.SnapshotArgumentIndex := 0;
    Edit.Snapshot := '"unicode line"';
    Host.QueueInlineSnapshot(Edit);
    Host.FlushInlineSnapshots;
    FlushPendingInlineSnapshots;
    Source := ReadUTF8FileText(SourcePath);
    Expect<Boolean>(Pos('toMatchInlineSnapshot(`"unicode line"`)',
      Source) > 0).ToBe(True);
  finally
    HostRef := nil;
  end;
end;

procedure TSnapshotHostTests.TestRewritesWithNonBreakingSpaceBeforeArguments;
const
  NO_BREAK_SPACE = #$00A0;
var
  Edit: TGocciaInlineSnapshotEdit;
  Host: TGocciaTestRunnerSnapshotHost;
  HostRef: IGocciaSnapshotHost;
  Line, Source, SourcePath: string;
begin
  Line := 'expect("space").toMatchInlineSnapshot' + NO_BREAK_SPACE + '();';
  SourcePath := FTempDir + PathDelim + 'unicode-space.test.js';
  WriteSource(SourcePath, Line + #10);
  Host := TGocciaTestRunnerSnapshotHost.Create(SourcePath);
  HostRef := Host;
  try
    Edit.Line := 1;
    Edit.Column := Pos('toMatchInlineSnapshot', Line) +
      Length('toMatchInlineSnapshot');
    Edit.SnapshotArgumentIndex := 0;
    Edit.Snapshot := '"space"';
    Host.QueueInlineSnapshot(Edit);
    Host.FlushInlineSnapshots;
    FlushPendingInlineSnapshots;
    Source := ReadUTF8FileText(SourcePath);
    Expect<Boolean>(Pos('toMatchInlineSnapshot' + NO_BREAK_SPACE +
      '(`"space"`)', Source) > 0).ToBe(True);
  finally
    HostRef := nil;
  end;
end;

procedure TSnapshotHostTests.TestRejectsLateFlushFromPreviousRun;
var
  ClosedHost: TGocciaTestRunnerSnapshotHost;
  Edit: TGocciaInlineSnapshotEdit;
  NewHost, OldHost: TGocciaTestRunnerSnapshotHost;
  ClosedHostRef, NewHostRef, OldHostRef: IGocciaSnapshotHost;
  Source, SourcePath: string;
begin
  SourcePath := FTempDir + PathDelim + 'late-flush.test.js';
  Source := 'expect("value").toMatchInlineSnapshot();';
  WriteSource(SourcePath, Source + #10);
  OldHost := TGocciaTestRunnerSnapshotHost.Create(SourcePath);
  OldHostRef := OldHost;
  try
    Edit.Line := 1;
    Edit.Column := MethodCallColumn(Source);
    Edit.SnapshotArgumentIndex := 0;
    Edit.Snapshot := '"old"';
    OldHost.QueueInlineSnapshot(Edit);

    ClosedHost := TGocciaTestRunnerSnapshotHost.Create(SourcePath);
    ClosedHostRef := ClosedHost;
    Edit.Snapshot := '"closed"';
    ClosedHost.QueueInlineSnapshot(Edit);
    FlushPendingInlineSnapshots;
    ClosedHost.FlushInlineSnapshots;
    ResetPendingInlineSnapshots;

    NewHost := TGocciaTestRunnerSnapshotHost.Create(SourcePath);
    NewHostRef := NewHost;
    try
      Edit.Snapshot := '"new"';
      NewHost.QueueInlineSnapshot(Edit);
      NewHost.FlushInlineSnapshots;
      OldHost.FlushInlineSnapshots;
      FlushPendingInlineSnapshots;
      Source := ReadUTF8FileText(SourcePath);
      Expect<Boolean>(Pos('toMatchInlineSnapshot(`"new"`)', Source) > 0)
        .ToBe(True);
      Expect<Boolean>(Pos('`"old"`', Source) = 0).ToBe(True);
      Expect<Boolean>(Pos('`"closed"`', Source) = 0).ToBe(True);
    finally
      NewHostRef := nil;
    end;
  finally
    ClosedHostRef := nil;
    OldHostRef := nil;
  end;
end;

procedure TSnapshotHostTests.TestEscapesLoneSurrogatesInInlineSnapshots;
const
  LONE_HIGH = #$D800;
  LONE_LOW = #$DC00;
  SURROGATE_PAIR = #$D83D#$DE00;
var
  Edit: TGocciaInlineSnapshotEdit;
  Host: TGocciaTestRunnerSnapshotHost;
  HostRef: IGocciaSnapshotHost;
  Line, Source, SourcePath: string;
begin
  Line := '  expect(value).toMatchInlineSnapshot();';
  Source := 'test("surrogates", () => {' + #10 + Line + #10 + '});' + #10;
  SourcePath := FTempDir + PathDelim + 'inline-surrogates.test.js';
  WriteSource(SourcePath, Source);
  Host := TGocciaTestRunnerSnapshotHost.Create(SourcePath);
  HostRef := Host;
  try
    Edit.Line := 2;
    Edit.Column := MethodCallColumn(Line);
    Edit.SnapshotArgumentIndex := 0;
    Edit.Snapshot := '{' + #10 +
      '  "k' + LONE_HIGH + '": "a' + LONE_LOW + SURROGATE_PAIR + '\uD800",' + #10 +
      '}';
    Host.QueueInlineSnapshot(Edit);
    Host.FlushInlineSnapshots;
    FlushPendingInlineSnapshots;
    Source := ReadUTF8FileText(SourcePath);
    Expect<Boolean>(Pos('"k\uD800": "a\uDC00' + SURROGATE_PAIR + '\\uD800",',
      Source) > 0).ToBe(True);
  finally
    HostRef := nil;
  end;
end;

begin
  TestRunnerProgram.AddSuite(TSnapshotHostTests.Create('Snapshot file host'));
  TestRunnerProgram.Run;
  ExitCode := TestResultToExitCode;
end.
