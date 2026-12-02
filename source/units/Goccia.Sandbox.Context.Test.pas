program Goccia.Sandbox.Context.Test;

{$I Goccia.inc}

uses
  Classes,
  SysUtils,

  TestingPascalLibrary,

  Goccia.Sandbox.Context,
  Goccia.TestSetup;

type
  TSandboxContextDiffTests = class(TTestSuite)
  private
    procedure TestJsonDiffKeepsCaseTwins;
    procedure TestUnifiedDiffKeepsCaseTwins;
    procedure TestDiffOrderIsOrdinal;
  public
    procedure SetupTests; override;
  end;

{ Lines joined with #10, whatever line break the diff was written with. }
function Lines(const AText: string): string;
begin
  Result := StringReplace(AText, sLineBreak, #10, [rfReplaceAll]);
end;

{ A context whose baseline holds case twins, then a run that changes one
  twin, removes another and creates a third pair. }
function CreateTwinsContext: TGocciaSandboxContext;
begin
  Result := TGocciaSandboxContext.Create;
  Result.Fs.WriteAllText('/Changed.txt', 'same');
  Result.Fs.WriteAllText('/changed.txt', 'old');
  Result.Fs.WriteAllText('/Removed.txt', 'keep');
  Result.Fs.WriteAllText('/removed.txt', 'gone');
  Result.CaptureBaseline;
  Result.Fs.WriteAllText('/changed.txt', 'new!');
  Result.Fs.DeletePath('/removed.txt');
  Result.Fs.WriteAllText('/New.txt', 'N');
  Result.Fs.WriteAllText('/new.txt', 'nn');
end;

{ The "path" of every change in a JSON diff, in order, one per line. }
function JsonPaths(const ADiff: string): string;
const
  KEY = '"path": "';
var
  Rest: string;
  P: Integer;
begin
  Result := '';
  Rest := ADiff;
  P := Pos(KEY, Rest);
  while P > 0 do
  begin
    Delete(Rest, 1, P + Length(KEY) - 1);
    Result := Result + Copy(Rest, 1, Pos('"', Rest) - 1) + #10;
    P := Pos(KEY, Rest);
  end;
end;

{ The path of every "--- " header in a unified diff, in order, one per
  line. }
function UnifiedPaths(const ADiff: string): string;
var
  DiffLines: TStringList;
  I: Integer;
begin
  Result := '';
  DiffLines := TStringList.Create;
  try
    DiffLines.Text := ADiff;
    for I := 0 to DiffLines.Count - 1 do
      if Copy(DiffLines[I], 1, 4) = '--- ' then
        Result := Result + Copy(DiffLines[I], 5, MaxInt) + #10;
  finally
    DiffLines.Free;
  end;
end;

procedure TSandboxContextDiffTests.SetupTests;
begin
  Test('The JSON diff lists case twins created, changed and removed',
    TestJsonDiffKeepsCaseTwins);
  Test('The unified diff lists case twins created, changed and removed',
    TestUnifiedDiffKeepsCaseTwins);
  Test('Both diffs list paths in ordinal byte order',
    TestDiffOrderIsOrdinal);
end;

procedure TSandboxContextDiffTests.TestJsonDiffKeepsCaseTwins;
var
  Context: TGocciaSandboxContext;
begin
  Context := CreateTwinsContext;
  try
    Expect<string>(Lines(Context.DiffJson)).ToBe(
      '{' + #10 +
      '  "changes": [' + #10 +
      '    { "kind": "create", "path": "/New.txt", "oldBytes": 0, "newBytes": 1 },' + #10 +
      '    { "kind": "modify", "path": "/changed.txt", "oldBytes": 3, "newBytes": 4 },' + #10 +
      '    { "kind": "create", "path": "/new.txt", "oldBytes": 0, "newBytes": 2 },' + #10 +
      '    { "kind": "delete", "path": "/removed.txt", "oldBytes": 4, "newBytes": 0 }' + #10 +
      '  ]' + #10 +
      '}' + #10);
  finally
    Context.Free;
  end;
end;

procedure TSandboxContextDiffTests.TestUnifiedDiffKeepsCaseTwins;
var
  Context: TGocciaSandboxContext;
begin
  Context := CreateTwinsContext;
  try
    Expect<string>(Lines(Context.DiffUnified)).ToBe(
      '--- /New.txt' + #10 +
      '+++ /New.txt' + #10 +
      '@@ sandbox file changed @@' + #10 +
      '+N' + #10 +
      '--- /changed.txt' + #10 +
      '+++ /changed.txt' + #10 +
      '@@ sandbox file changed @@' + #10 +
      '-old' + #10 +
      '+new!' + #10 +
      '--- /new.txt' + #10 +
      '+++ /new.txt' + #10 +
      '@@ sandbox file changed @@' + #10 +
      '+nn' + #10 +
      '--- /removed.txt' + #10 +
      '+++ /removed.txt' + #10 +
      '@@ sandbox file deleted @@' + #10 +
      '-gone' + #10);
  finally
    Context.Free;
  end;
end;

procedure TSandboxContextDiffTests.TestDiffOrderIsOrdinal;
const
  { Ordinal byte order: upper case before lower case, and '-' (2D) before
    '.' (2E) before '_' (5F). A locale's collation or a case fold orders
    them otherwise. }
  EXPECTED =
    '/B.txt' + #10 +
    '/Z.txt' + #10 +
    '/a-b.txt' + #10 +
    '/a.txt' + #10 +
    '/a_b.txt' + #10 +
    '/b.txt' + #10 +
    '/windmill-sheet.png' + #10 +
    '/windmill.png' + #10;
  NAMES: array[0..7] of string = ('/windmill.png', '/a_b.txt', '/b.txt',
    '/Z.txt', '/windmill-sheet.png', '/a.txt', '/B.txt', '/a-b.txt');
var
  Context: TGocciaSandboxContext;
  Name: string;
begin
  Context := TGocciaSandboxContext.Create;
  try
    Context.CaptureBaseline;
    for Name in NAMES do
      Context.Fs.WriteAllText(Name, 'x');
    Expect<string>(JsonPaths(Context.DiffJson)).ToBe(EXPECTED);
    Expect<string>(UnifiedPaths(Context.DiffUnified)).ToBe(EXPECTED);
  finally
    Context.Free;
  end;
end;

begin
  TestRunnerProgram.AddSuite(
    TSandboxContextDiffTests.Create('SandboxContextDiff'));
  RunGocciaTests;
  ExitCode := TestResultToExitCode;
end.
