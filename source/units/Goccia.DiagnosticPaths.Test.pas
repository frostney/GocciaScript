program Goccia.DiagnosticPaths.Test;

{$I Goccia.inc}

uses
  {$IFDEF UNIX}BaseUnix,{$ENDIF}
  SysUtils,

  Goccia.AllocationCounter,
  Goccia.FileUtils,
  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem,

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
    procedure TestSectionName;
    procedure TestStackText;
    procedure TestLinkedRootAndParentheses;
    procedure TestStdinSourceName;
    procedure TestStdinSourceNameMakesNoString;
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
  Test('A multifile section''s name maps as the path it is', TestSectionName);
  Test('A stack shows each frame''s file under the thread''s root',
    TestStackText);
  Test('A root spelled through a link, and a directory with " (" in its name',
    TestLinkedRootAndParentheses);
  Test('<stdin> and <stdin>[partN] are the names of source read from ' +
    'standard input', TestStdinSourceName);
  Test('Telling a stdin source name makes no string',
    TestStdinSourceNameMakesNoString);
end;

{ IsStdinSourceName as it was written with copies of the name's parts, which
  the names below are compared against }
function StdinSourceNameByCopies(const AName: UnicodeString): Boolean;
const
  PART_PREFIX = STDIN_SOURCE_NAME + SECTION_PART_OPEN;
var
  I: Integer;
begin
  if AName = STDIN_SOURCE_NAME then
    Exit(True);
  Result := False;
  if (Length(AName) < Length(PART_PREFIX) + 1 + Length(SECTION_PART_CLOSE)) or
     (Copy(AName, 1, Length(PART_PREFIX)) <> PART_PREFIX) or
     (Copy(AName, Length(AName) - Length(SECTION_PART_CLOSE) + 1,
       Length(SECTION_PART_CLOSE)) <> SECTION_PART_CLOSE) then
    Exit;
  for I := Length(PART_PREFIX) + 1 to Length(AName) - Length(SECTION_PART_CLOSE) do
    if (AName[I] < '0') or (AName[I] > '9') then
      Exit;
  Result := True;
end;

const
  { the starts, middles and ends the generated names are made of }
  NAME_HEADS: array[0..10] of UnicodeString = ('', '<', '<s', '<stdin',
    '<stdin>', '<STDIN>', '<stdin2>', '<stdin>[', '<stdin>[par',
    '<stdin>[part', '<goccia:modules>');
  NAME_MIDDLES: array[0..7] of UnicodeString = ('', '0', '1', '12', '007', 'x',
    '1x', #$0663);
  NAME_TAILS: array[0..6] of UnicodeString = ('', ']', ']x', ']]', '[part]',
    '>', 'part]');

{ every name made of one start, one middle and one end above }
function GeneratedNames: TArray<UnicodeString>;
var
  Head, Middle, Tail: Integer;
begin
  Result := nil;
  for Head := Low(NAME_HEADS) to High(NAME_HEADS) do
    for Middle := Low(NAME_MIDDLES) to High(NAME_MIDDLES) do
      for Tail := Low(NAME_TAILS) to High(NAME_TAILS) do
      begin
        SetLength(Result, Length(Result) + 1);
        Result[High(Result)] := NAME_HEADS[Head] + NAME_MIDDLES[Middle] +
          NAME_TAILS[Tail];
      end;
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
  { the root itself, a directory a permission suggestion names, is '.' }
  Expect<string>(HiddenDiagnosticPath(FRoot, FRoot)).ToBe('.');
  Expect<string>(HiddenDiagnosticPath(IncludeTrailingPathDelimiter(FRoot),
    FRoot)).ToBe('.');
end;

procedure TDiagnosticPathsTests.TestOutsideTheRoot;
begin
  { a sibling whose name starts with the root's is not inside it }
  Expect<string>(HiddenDiagnosticPath(FRoot + '-old' + PathDelim + 'a.js',
    FRoot)).ToBe('<external>/a.js');
  Expect<string>(HiddenDiagnosticPath(InRoot('../shared/util.mjs'), FRoot))
    .ToBe('<external>/util.mjs');
  { the root's parent is outside it }
  Expect<string>(HiddenDiagnosticPath(ExtractFileDir(FRoot), FRoot))
    .ToBe('<external>/diag');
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
  Directory := CreateUniqueTempDir('goccia-diagnostic-paths-');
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

procedure TDiagnosticPathsTests.TestSectionName;
begin
  { GocciaRunner --multifile names a section suite[part2].js }
  Expect<string>(HiddenDiagnosticPath(InRoot('suite[part2].js'), FRoot))
    .ToBe('suite[part2].js');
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
  Expect<string>(ShownHostPath(InRoot('src/a.mjs'))).ToBe(InRoot('src/a.mjs'));
  SetStackPathRoot(UnicodeString(FRoot));
  try
    Expect<string>(UTF8Encode(StackTextForDisplay(Text, 1))).ToBe(
      'Error: a' + #10'    at f (src/a.mjs:2:5)' +
      #10'    at <module> (<external>/b.mjs:9:1)' + #10'    at map (native)');
    { the shown names a thread keeps are dropped when its root changes }
    Expect<string>(UTF8Encode(StackSourceForDisplay(UnicodeString(
      InRoot('src/a.mjs'))))).ToBe('src/a.mjs');
    SetStackPathRoot(UnicodeString(DiagnosticPathRootOf(InRoot('src'))));
    Expect<string>(UTF8Encode(StackSourceForDisplay(UnicodeString(
      InRoot('src/a.mjs'))))).ToBe('a.mjs');
    SetStackPathRoot(UnicodeString(FRoot));
    { a path a message or a suggestion names, under the thread's root }
    Expect<string>(ShownHostPath(InRoot('src/a.mjs'))).ToBe('src/a.mjs');
    Expect<string>(ShownHostPath(ExtractFileDir(InRoot('src/a.mjs'))))
      .ToBe('src');
    Expect<string>(ShownHostPath(FRoot)).ToBe('.');
    Expect<string>(ShownHostPath(InRoot('../b.mjs'))).ToBe('<external>/b.mjs');
    { a header line is never read as a frame }
    Expect<string>(UTF8Encode(StackTextForDisplay('    at x (' +
      UnicodeString(InRoot('h.js')) + ':1:1)', 1))).ToBe('    at x (' +
      InRoot('h.js') + ':1:1)');
  finally
    SetStackPathRoot('');
  end;
end;

procedure TDiagnosticPathsTests.TestLinkedRootAndParentheses;
var
  Base, Real, Linked, Root: string;
  Text: UnicodeString;
  F: TextFile;
begin
  Base := CreateUniqueTempDir('goccia-diagnostic-roots-');
  Real := Base + PathDelim + 'proj (2)';
  ForceDirectories(Real + PathDelim + 'src');
  AssignFile(F, Real + PathDelim + 'src' + PathDelim + 'lib.mjs');
  Rewrite(F);
  CloseFile(F);
  try
    { a " (" in the root's own path, in a frame line too }
    Root := DiagnosticPathRootOf(Real);
    Expect<string>(HiddenDiagnosticPath(Real + PathDelim + 'src' + PathDelim +
      'lib.mjs', Root)).ToBe('src/lib.mjs');
    SetStackPathRoot(UnicodeString(Root));
    try
      Text := 'Error: a' + #10'    at g (' + UnicodeString(Real) + PathDelim +
        'src' + PathDelim + 'lib.mjs:1:24)';
      Expect<string>(UTF8Encode(StackTextForDisplay(Text, 1)))
        .ToBe('Error: a' + #10'    at g (src/lib.mjs:1:24)');
      { a name with " (" in it, before the file }
      Text := 'Error: a' + #10'    at a (b (' + UnicodeString(Real) +
        PathDelim + 'x.mjs:2:3)';
      Expect<string>(UTF8Encode(StackTextForDisplay(Text, 1)))
        .ToBe('Error: a' + #10'    at a (b (x.mjs:2:3)');
    finally
      SetStackPathRoot('');
    end;
    {$IFDEF UNIX}
    { the root named through a link: a file named by its real path is inside
      it, as macOS names a module under /private/var for a root under /var }
    Linked := Base + PathDelim + 'linked';
    Expect<Integer>(fpSymlink(PAnsiChar(AnsiString(Real)),
      PAnsiChar(AnsiString(Linked)))).ToBe(0);
    Expect<string>(HiddenDiagnosticPath(CanonicalHostPath(Real) + PathDelim +
      'src' + PathDelim + 'lib.mjs', DiagnosticPathRootOf(Linked)))
      .ToBe('src/lib.mjs');
    Expect<string>(HiddenDiagnosticPath(Linked + PathDelim + 'src' +
      PathDelim + 'lib.mjs', DiagnosticPathRootOf(Real))).ToBe('src/lib.mjs');
    { a file that is not there, spelled through the link: its nearest
      existing ancestor's real path places it }
    Expect<string>(HiddenDiagnosticPath(Linked + PathDelim + 'src' +
      PathDelim + 'missing' + PathDelim + 'gone.mjs',
      DiagnosticPathRootOf(Real))).ToBe('src/missing/gone.mjs');
    DeleteFile(Linked);
    {$ENDIF}
  finally
    DeleteFile(Real + PathDelim + 'src' + PathDelim + 'lib.mjs');
    RemoveDir(Real + PathDelim + 'src');
    RemoveDir(Real);
    RemoveDir(Base);
  end;
end;

procedure TDiagnosticPathsTests.TestStdinSourceName;
var
  Name: UnicodeString;
begin
  Expect<Boolean>(IsStdinSourceName('<stdin>')).ToBe(True);
  Expect<Boolean>(IsStdinSourceName('<stdin>[part1]')).ToBe(True);
  Expect<Boolean>(IsStdinSourceName('<stdin>[part12]')).ToBe(True);
  Expect<Boolean>(IsStdinSourceName('<stdin>[part]')).ToBe(False);
  Expect<Boolean>(IsStdinSourceName('<stdin>[partx]')).ToBe(False);
  Expect<Boolean>(IsStdinSourceName('<stdin>[part12]x')).ToBe(False);
  Expect<Boolean>(IsStdinSourceName('<stdin2>')).ToBe(False);
  Expect<Boolean>(IsStdinSourceName('<s')).ToBe(False);
  Expect<Boolean>(IsStdinSourceName('<')).ToBe(False);
  Expect<Boolean>(IsStdinSourceName('')).ToBe(False);
  Expect<Boolean>(IsStdinSourceName('<goccia:modules>')).ToBe(False);
  { one character away from a valid name, at each place the name is compared,
    and a character either side of the digits }
  Expect<Boolean>(IsStdinSourceName('xstdin>')).ToBe(False);
  Expect<Boolean>(IsStdinSourceName('<xtdin>')).ToBe(False);
  Expect<Boolean>(IsStdinSourceName('<sxdin>')).ToBe(False);
  Expect<Boolean>(IsStdinSourceName('<stxin>')).ToBe(False);
  Expect<Boolean>(IsStdinSourceName('<stdxn>')).ToBe(False);
  Expect<Boolean>(IsStdinSourceName('<stdix>')).ToBe(False);
  Expect<Boolean>(IsStdinSourceName('<stdinx')).ToBe(False);
  Expect<Boolean>(IsStdinSourceName('xstdin>[part1]')).ToBe(False);
  Expect<Boolean>(IsStdinSourceName('<stdin)[part1]')).ToBe(False);
  Expect<Boolean>(IsStdinSourceName('<stdin>(part1]')).ToBe(False);
  Expect<Boolean>(IsStdinSourceName('<stdin>[qart1]')).ToBe(False);
  Expect<Boolean>(IsStdinSourceName('<stdin>[pxrt1]')).ToBe(False);
  Expect<Boolean>(IsStdinSourceName('<stdin>[paxt1]')).ToBe(False);
  Expect<Boolean>(IsStdinSourceName('<stdin>[parx1]')).ToBe(False);
  Expect<Boolean>(IsStdinSourceName('<stdin>[part1)')).ToBe(False);
  Expect<Boolean>(IsStdinSourceName('<stdin>[part/]')).ToBe(False);
  Expect<Boolean>(IsStdinSourceName('<stdin>[part:]')).ToBe(False);
  Expect<Boolean>(IsStdinSourceName('<stdin>[part9]')).ToBe(True);
  { each generated name is told as the copies told it }
  for Name in GeneratedNames do
    if IsStdinSourceName(Name) <> StdinSourceNameByCopies(Name) then
      Fail('IsStdinSourceName("' + UTF8Encode(Name) + '") is ' +
        BoolToStr(IsStdinSourceName(Name), True));
end;

{ A stack trace asks it for each frame of a prelude, whose source is named
  <...> as well: copies of the name's parts made strings, and gave every call
  an exception frame }
procedure TDiagnosticPathsTests.TestStdinSourceNameMakesNoString;
var
  Names: TArray<UnicodeString>;
  I, Told: Integer;
  Allocations: Int64;
begin
  Names := GeneratedNames;
  Told := 0;
  StartCountingAllocations;
  for I := 0 to High(Names) do
    if IsStdinSourceName(Names[I]) then
      Inc(Told);
  Allocations := StopCountingAllocations;
  Expect<Int64>(Allocations).ToBe(0);
  { <stdin> twice (from <stdin> and from <stdin with >), <stdin>[part0],
    <stdin>[part1], <stdin>[part12] and <stdin>[part007] }
  Expect<Integer>(Told).ToBe(6);
end;

begin
  TestRunnerProgram.AddSuite(TDiagnosticPathsTests.Create('DiagnosticPaths'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
