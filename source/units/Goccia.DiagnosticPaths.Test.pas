program Goccia.DiagnosticPaths.Test;

{$I Goccia.inc}

uses
  SysUtils,

  TestingPascalLibrary,

  Goccia.DiagnosticPaths;

type
  TDiagnosticPathsTests = class(TTestSuite)
  private
    FRoot: string;
    function InRoot(const ARelative: string): string;
    procedure TestOffShowsEveryName;
    procedure TestInsideTheRoot;
    procedure TestOutsideTheRoot;
    procedure TestNamesThatAreNotHostFiles;
    procedure TestRelativeNameOfAnExistingFile;
    procedure TestPartSuffix;
    procedure TestStackText;
  public
    procedure SetupTests; override;
  end;

function TDiagnosticPathsTests.InRoot(const ARelative: string): string;
begin
  Result := IncludeTrailingPathDelimiter(FRoot) +
    StringReplace(ARelative, '/', PathDelim, [rfReplaceAll]);
end;

procedure TDiagnosticPathsTests.SetupTests;
begin
  {$IFDEF MSWINDOWS}
  FRoot := DiagnosticPathRootOf('C:\diag\project');
  {$ELSE}
  FRoot := DiagnosticPathRootOf('/diag/project/');
  {$ENDIF}
  Test('With no root every name is shown as it is', TestOffShowsEveryName);
  Test('A file inside the root is shown relative to it with / separators',
    TestInsideTheRoot);
  Test('A file outside the root is <external>/<its name>',
    TestOutsideTheRoot);
  Test('A name that is not a host file is shown as it is',
    TestNamesThatAreNotHostFiles);
  Test('A relative name of an existing file is read against the working ' +
    'directory', TestRelativeNameOfAnExistingFile);
  Test('A multifile section keeps its [partN] suffix', TestPartSuffix);
  Test('A stack shows each frame''s file under the thread''s root',
    TestStackText);
end;

procedure TDiagnosticPathsTests.TestOffShowsEveryName;
begin
  Expect<string>(HiddenDiagnosticPath(InRoot('src/lib.mjs'), ''))
    .ToBe(InRoot('src/lib.mjs'));
  Expect<string>(DiagnosticPathRootOf('')).ToBe('');
end;

procedure TDiagnosticPathsTests.TestInsideTheRoot;
begin
  Expect<string>(HiddenDiagnosticPath(InRoot('src/lib.mjs'), FRoot))
    .ToBe('src/lib.mjs');
  Expect<string>(HiddenDiagnosticPath(InRoot('main.js'), FRoot))
    .ToBe('main.js');
  { a dot segment is collapsed before the comparison }
  Expect<string>(HiddenDiagnosticPath(InRoot('src/../other/x.js'), FRoot))
    .ToBe('other/x.js');
end;

procedure TDiagnosticPathsTests.TestOutsideTheRoot;
begin
  { a sibling whose name starts with the root's is not inside it }
  Expect<string>(HiddenDiagnosticPath(FRoot + '-old' + PathDelim + 'a.js',
    FRoot)).ToBe('<external>/a.js');
  Expect<string>(HiddenDiagnosticPath(InRoot('../shared/util.mjs'), FRoot))
    .ToBe('<external>/util.mjs');
  { the root itself is not a file inside it }
  Expect<string>(HiddenDiagnosticPath(FRoot, FRoot))
    .ToBe('<external>/project');
end;

procedure TDiagnosticPathsTests.TestNamesThatAreNotHostFiles;
begin
  Expect<string>(HiddenDiagnosticPath('<stdin>', FRoot)).ToBe('<stdin>');
  Expect<string>(HiddenDiagnosticPath('<eval>', FRoot)).ToBe('<eval>');
  Expect<string>(HiddenDiagnosticPath('', FRoot)).ToBe('');
  Expect<string>(HiddenDiagnosticPath('goccia:test', FRoot))
    .ToBe('goccia:test');
  Expect<string>(HiddenDiagnosticPath('no-such-module-name', FRoot))
    .ToBe('no-such-module-name');
end;

procedure TDiagnosticPathsTests.TestRelativeNameOfAnExistingFile;
var
  Directory, Name, Saved: string;
  F: TextFile;
begin
  Saved := GetCurrentDir;
  Directory := IncludeTrailingPathDelimiter(GetTempDir(False)) +
    'goccia-diagnostic-paths-' + IntToStr(GetProcessID);
  ForceDirectories(Directory);
  Name := 'entry.js';
  AssignFile(F, IncludeTrailingPathDelimiter(Directory) + Name);
  Rewrite(F);
  CloseFile(F);
  try
    SetCurrentDir(Directory);
    Expect<string>(HiddenDiagnosticPath(Name,
      DiagnosticPathRootOf(Directory))).ToBe('entry.js');
    Expect<string>(HiddenDiagnosticPath(Name, FRoot))
      .ToBe('<external>/entry.js');
  finally
    SetCurrentDir(Saved);
    DeleteFile(IncludeTrailingPathDelimiter(Directory) + Name);
    RemoveDir(Directory);
  end;
end;

procedure TDiagnosticPathsTests.TestPartSuffix;
begin
  Expect<string>(HiddenDiagnosticPath(InRoot('suite.js') + '[part2]', FRoot))
    .ToBe('suite.js[part2]');
  Expect<string>(HiddenDiagnosticPath('<stdin>[part1]', FRoot))
    .ToBe('<stdin>[part1]');
end;

procedure TDiagnosticPathsTests.TestStackText;
var
  Text: UnicodeString;
begin
  Text := 'Error: a' + #10'    at f (' + UnicodeString(InRoot('src/a.mjs')) +
    ':2:5)' + #10'    at <module> (' + UnicodeString(InRoot('../b.mjs')) +
    ':9:1)' + #10'    at map (native)';
  SetStackPathRoot('');
  Expect<string>(UTF8Encode(StackTextForDisplay(Text, 1)))
    .ToBe(UTF8Encode(Text));
  SetStackPathRoot(UnicodeString(FRoot));
  try
    Expect<string>(UTF8Encode(StackTextForDisplay(Text, 1))).ToBe(
      'Error: a' + #10'    at f (src/a.mjs:2:5)' +
      #10'    at <module> (<external>/b.mjs:9:1)' + #10'    at map (native)');
    { a header line is never read as a frame }
    Expect<string>(UTF8Encode(StackTextForDisplay('    at x (' +
      UnicodeString(InRoot('h.js')) + ':1:1)', 1))).ToBe('    at x (' +
      InRoot('h.js') + ':1:1)');
  finally
    SetStackPathRoot('');
  end;
end;

begin
  TestRunnerProgram.AddSuite(TDiagnosticPathsTests.Create('DiagnosticPaths'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
