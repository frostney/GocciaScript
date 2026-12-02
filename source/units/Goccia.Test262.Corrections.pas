unit Goccia.Test262.Corrections;

{$I Goccia.inc}

{ The corrections GocciaTest262Runner applies to its test262 checkout before
  it discovers a test. Each is an upstream tc39/test262 pull request's diff,
  kept in scripts/test262-patches and compiled into the runner by build.pas,
  that corrects a test the pinned suite still has wrong against the current
  specification. The runner applies them itself so that every run, in CI or
  on a contributor's machine, grades the same corrected tests.

  A correction goes through `git apply`, the tool that applies it in the
  suite's own checkout, so a test that imports another file of the suite sees
  that file corrected too. Applying is idempotent: a correction an earlier
  run applied is left as it is. One that neither applies nor is already there
  stops the run, because the pinned test has changed under it, and so does one
  the checkout's own commit already has, because the pin has taken its pull
  request in: either way the patch is due to be deleted. }

interface

uses
  SysUtils;

type
  TTest262Correction = record
    { the patch's file name in scripts/test262-patches }
    Name: string;
    { its bytes, base64-encoded so that the include build.pas writes keeps
      them exactly, CR included: a git diff with paths relative to the
      suite's root }
    EncodedPatch: string;
  end;

  TTest262CorrectionOutcome = (
    { the checkout now has it }
    tcoApplied,
    { an earlier run had applied it }
    tcoAlreadyApplied,
    { the checkout has none of the directories it changes files in: a
      partial suite, such as a synthetic one a test builds }
    tcoNotInSuite);

  ETest262Correction = class(Exception);

{ The suite-relative paths of the files APatch changes, adds or removes, in
  the order its headers name them, each once. False when a file of it names
  no path this reads: a quoted path (one with a character git escapes) or a
  rename with no change, which git can apply but which the runner could not
  then tell a partial suite by. }
function TryReadTest262CorrectionPaths(const APatch: RawByteString;
  out APaths: TStringArray): Boolean;

{ Applies ACorrection to the test262 checkout ASuiteDir and says what it found
  there. Raises ETest262Correction, naming the correction and the suite, when
  the correction neither applies nor is already in the checkout, when the
  checkout's own commit has it, when its paths cannot be read, or when git
  cannot be started. }
function ApplyTest262Correction(const ASuiteDir: string;
  const ACorrection: TTest262Correction): TTest262CorrectionOutcome;

{ How a run's console summary names an outcome }
function Test262CorrectionOutcomeText(
  const AOutcome: TTest262CorrectionOutcome): string;

implementation

uses
  Classes,
  Process,
  StrUtils,

  base64,
  ChildProcess,
  FileUtils;

const
  GIT_EXECUTABLE = 'git';
  { RunGit's status when git could not be started }
  GIT_NOT_STARTED = -1;
  FILE_HEADER_PREFIX = 'diff --git ';
  HUNK_PREFIX = '@@';
  OLD_PATH_PREFIX = '--- a/';
  NEW_PATH_PREFIX = '+++ b/';
  { git finds the repository that holds its working directory by walking up
    from it. Without this, a suite that is not a repository of its own but
    sits inside one (a test262 archive unpacked in a GocciaScript checkout)
    makes git read the patch's paths against the outer repository's root,
    where it finds none of them, and `git apply` then applies nothing and
    exits 0. }
  GIT_CEILING_VARIABLE = 'GIT_CEILING_DIRECTORIES';
  { variables that point git at another repository than the suite's }
  GIT_INDEX_VARIABLE = 'GIT_INDEX_FILE';
  GIT_REDIRECT_VARIABLES: array[0..5] of string = ('GIT_DIR', 'GIT_WORK_TREE',
    GIT_INDEX_VARIABLE, 'GIT_COMMON_DIR', 'GIT_OBJECT_DIRECTORY',
    GIT_CEILING_VARIABLE);

function TryReadTest262CorrectionPaths(const APatch: RawByteString;
  out APaths: TStringArray): Boolean;
var
  Lines: TStringList;
  I, Count: Integer;
  Line, Path: string;
  InHeader, FileHasPath: Boolean;

  procedure AddPath(const APath: string);
  var
    K: Integer;
  begin
    FileHasPath := True;
    for K := 0 to Count - 1 do
      if APaths[K] = APath then
        Exit;
    if Count = Length(APaths) then
      SetLength(APaths, Count * 2 + 4);
    APaths[Count] := APath;
    Inc(Count);
  end;

begin
  APaths := nil;
  Count := 0;
  Result := True;
  Lines := TStringList.Create;
  try
    Lines.Text := UTF8Decode(APatch);
    { a file's paths are in its header, from its "diff --git" line to its
      first hunk: a removed line in a hunk can start with "--- a/" too }
    InHeader := False;
    FileHasPath := True;
    for I := 0 to Lines.Count - 1 do
    begin
      Line := Lines[I];
      if StartsStr(FILE_HEADER_PREFIX, Line) then
      begin
        if not FileHasPath then
          Result := False;
        InHeader := True;
        FileHasPath := False;
        Continue;
      end;
      if StartsStr(HUNK_PREFIX, Line) then
        InHeader := False;
      if not InHeader then
        Continue;
      if StartsStr(OLD_PATH_PREFIX, Line) then
        Path := Copy(Line, Length(OLD_PATH_PREFIX) + 1, MaxInt)
      else if StartsStr(NEW_PATH_PREFIX, Line) then
        Path := Copy(Line, Length(NEW_PATH_PREFIX) + 1, MaxInt)
      else
        Continue;
      { git ends a header path with a tab when the name has a space }
      if Pos(#9, Path) > 0 then
        Path := Copy(Path, 1, Pos(#9, Path) - 1);
      if Path <> '' then
        AddPath(Path);
    end;
    if not FileHasPath then
      Result := False;
  finally
    Lines.Free;
  end;
  SetLength(APaths, Count);
  if Count = 0 then
    Result := False;
end;

function IsRedirectVariable(const AEntry: string): Boolean;
var
  K: Integer;
begin
  for K := 0 to High(GIT_REDIRECT_VARIABLES) do
    if StartsStr(GIT_REDIRECT_VARIABLES[K] + '=', AEntry) then
      Exit(True);
  Result := False;
end;

{ Runs git with AArguments in ASuiteDir, AInput on its standard input and
  AEnvironment's NAME=value entries added to its environment, and returns its
  exit status, or GIT_NOT_STARTED; AOutput is what it wrote to
  standard output and standard error, or why it could not be started. }
function RunGit(const ASuiteDir: string; const AArguments: array of string;
  const AInput: RawByteString; const AEnvironment: array of string;
  out AOutput: string): Integer;
var
  Git: TChildProcess;
  K: Integer;
  Entry: string;
  Buffer: array[0..4095] of Byte;
  ReadCount: LongInt;
  Collected: TMemoryStream;
  Raw: RawByteString;
begin
  AOutput := '';
  Collected := TMemoryStream.Create;
  Git := TChildProcess.Create(nil);
  try
    Git.Executable := GIT_EXECUTABLE;
    for K := 0 to High(AArguments) do
      Git.Parameters.Add(AArguments[K]);
    Git.CurrentDirectory := ASuiteDir;
    for K := 1 to GetEnvironmentVariableCount do
    begin
      Entry := GetEnvironmentString(K);
      if (Entry <> '') and not IsRedirectVariable(Entry) then
        Git.Environment.Add(Entry);
    end;
    Git.Environment.Add(GIT_CEILING_VARIABLE + '=' +
      ExtractFileDir(ExcludeTrailingPathDelimiter(ASuiteDir)));
    for K := 0 to High(AEnvironment) do
      Git.Environment.Add(AEnvironment[K]);
    Git.Options := [poUsePipes, poStderrToOutPut];
    try
      Git.Execute;
    except
      on E: EProcess do
      begin
        AOutput := E.Message;
        Exit(GIT_NOT_STARTED);
      end;
    end;
    if Length(AInput) > 0 then
      Git.Input.WriteBuffer(AInput[1], Length(AInput));
    Git.CloseInput;
    repeat
      ReadCount := Git.Output.Read(Buffer, SizeOf(Buffer));
      if ReadCount > 0 then
        Collected.WriteBuffer(Buffer, ReadCount);
    until ReadCount <= 0;
    Git.WaitOnExit;
    Result := Git.ExitStatus;
    SetLength(Raw, Collected.Size);
    if Collected.Size > 0 then
      Move(Collected.Memory^, Raw[1], Collected.Size);
    AOutput := UTF8Decode(Raw);
  finally
    Git.Free;
    Collected.Free;
  end;
end;

{ git apply with AOptions and the patch on standard input. Raises, naming the
  correction AName and the suite, when git could not be started. }
function RunGitApply(const ASuiteDir, AName: string;
  const AOptions: array of string; const APatch: RawByteString;
  const AEnvironment: array of string; out AOutput: string): Integer;
var
  Arguments: array of string;
  K: Integer;
begin
  SetLength(Arguments, Length(AOptions) + 2);
  Arguments[0] := 'apply';
  for K := 0 to High(AOptions) do
    Arguments[K + 1] := AOptions[K];
  Arguments[High(Arguments)] := '-';
  Result := RunGit(ASuiteDir, Arguments, APatch, AEnvironment, AOutput);
  if Result = GIT_NOT_STARTED then
    raise ETest262Correction.CreateFmt(
      'cannot apply the test262 correction %s to the suite at %s: it is ' +
      'applied with git, which could not be started: %s',
      [AName, ASuiteDir, AOutput]);
end;

{ True when the suite has a directory APaths name a file in. A correction is
  for such a suite, even one that adds a file or one whose file the suite has
  since removed, while a partial suite has none of them. }
function SuiteHasCorrectionDirectory(const ASuiteDir: string;
  const APaths: TStringArray): Boolean;
var
  K: Integer;
begin
  for K := 0 to High(APaths) do
    if DirectoryExists(ExtractFileDir(IncludeTrailingPathDelimiter(ASuiteDir) +
       SetDirSeparators(APaths[K]))) then
      Exit(True);
  Result := False;
end;

{ True when the suite is a git checkout whose HEAD commit already has the
  correction. It is checked against an index of its own, read from HEAD, so
  neither the working tree nor what the suite's own index has staged can make
  it look so. A suite that is not a checkout, or has no commit, gives False. }
function CommitHasCorrection(const ASuiteDir, AName: string;
  const APatch: RawByteString): Boolean;
var
  IndexPath, Output: string;
begin
  IndexPath := IncludeTrailingPathDelimiter(GetTempDir(False)) +
    Format('goccia-test262-index-%d', [GetProcessID]);
  try
    if RunGit(ASuiteDir, ['read-tree', '--index-output=' + IndexPath, 'HEAD'],
       '', [], Output) <> 0 then
      Exit(False);
    Result := RunGitApply(ASuiteDir, AName, ['--check', '--reverse',
      '--cached'], APatch, [GIT_INDEX_VARIABLE + '=' + IndexPath], Output) = 0;
  finally
    DeleteFile(IndexPath);
  end;
end;

function ApplyTest262Correction(const ASuiteDir: string;
  const ACorrection: TTest262Correction): TTest262CorrectionOutcome;
var
  Suite, Output, ReverseOutput: string;
  Patch: RawByteString;
  Paths: TStringArray;
begin
  { git finds the repository from the physical directory, so the ceiling
    above it comes from the physical path too: a suite reached through a
    symbolic link has its parent elsewhere }
  Suite := CanonicalHostPath(ASuiteDir);
  if Suite = '' then
    Suite := ExpandFileName(ASuiteDir);
  Patch := DecodeStringBase64(ACorrection.EncodedPatch);
  if not TryReadTest262CorrectionPaths(Patch, Paths) then
    raise ETest262Correction.CreateFmt(
      'cannot read which files the test262 correction %s changes: every ' +
      'file in it needs a "--- a/" or "+++ b/" header with an unquoted path',
      [ACorrection.Name]);
  if not SuiteHasCorrectionDirectory(Suite, Paths) then
    Exit(tcoNotInSuite);

  if CommitHasCorrection(Suite, ACorrection.Name, Patch) then
    raise ETest262Correction.CreateFmt(
      'the test262 suite at %s already has the correction %s in its own ' +
      'commit: the pin in scripts/test262-suite-sha.txt includes its pull ' +
      'request, so delete it from scripts/test262-patches',
      [Suite, ACorrection.Name]);
  if RunGitApply(Suite, ACorrection.Name, ['--check'], Patch, [], Output) = 0 then
  begin
    if RunGitApply(Suite, ACorrection.Name, [], Patch, [], Output) = 0 then
      Exit(tcoApplied);
    { another run on the same suite may have applied it in between }
    if RunGitApply(Suite, ACorrection.Name, ['--check', '--reverse'], Patch,
       [], ReverseOutput) <> 0 then
      raise ETest262Correction.CreateFmt(
        'the test262 correction %s did not apply to the suite at %s: %s',
        [ACorrection.Name, Suite, Trim(Output)]);
  end
  else if RunGitApply(Suite, ACorrection.Name, ['--check', '--reverse'],
    Patch, [], ReverseOutput) <> 0 then
    raise ETest262Correction.CreateFmt(
      'the test262 correction %s does not apply to the suite at %s, and it ' +
      'is not there already: the suite has changed what it corrects. If the ' +
      'pin in scripts/test262-suite-sha.txt now includes its pull request, ' +
      'delete it from scripts/test262-patches. git said: %s',
      [ACorrection.Name, Suite, Trim(Output)]);
  { the working tree has it and the commit does not: an earlier run's }
  Result := tcoAlreadyApplied;
end;

function Test262CorrectionOutcomeText(
  const AOutcome: TTest262CorrectionOutcome): string;
begin
  case AOutcome of
    tcoApplied:
      Result := 'applied';
    tcoAlreadyApplied:
      Result := 'already applied';
  else
    Result := 'not in this suite';
  end;
end;

end.
