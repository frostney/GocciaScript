unit Goccia.Test262.Corrections;

{$I Goccia.inc}

{ The corrections GocciaTest262Runner applies to its test262 checkout before
  it discovers a test. Each is an upstream tc39/test262 pull request's diff,
  a part of one, or the output of a generator test262 imports, kept in
  scripts/test262-patches and compiled into the runner by its build, that
  corrects a test the pinned suite still has wrong against the current
  specification or the Unicode version the engine implements. The runner
  applies them itself so that every run, in CI or on a contributor's machine,
  grades the same corrected tests.

  A correction goes through `git apply`, the tool that applies it in the
  suite's own checkout, so a test that imports another file of the suite sees
  that file corrected too. Applying is idempotent: a correction an earlier
  run applied is left as it is. One the checkout's own commit already has
  stops the run, because the pin has taken its change in, and so does one that
  neither applies nor is there in full, because the pinned test has changed
  under it: either way the patch is due to be deleted. The second also happens
  when only a part of an earlier run's correction is left in the checkout; the
  suite then has to be restored, and the patch stays. Runners started at once
  on one suite take turns, under a lock named after its physical path. }

interface

uses
  SysUtils;

type
  TTest262Correction = record
    { the patch's file name in scripts/test262-patches }
    Name: string;
    { its bytes, base64-encoded so that the include the build writes keeps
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
  there. Raises ETest262Correction naming the correction when its embedding is
  not valid base64 or its paths cannot be read, and naming the correction and
  the suite when the correction neither applies nor is already in the
  checkout, when the checkout's own commit has it, or when git cannot be
  started. }
function ApplyTest262Correction(const ASuiteDir: string;
  const ACorrection: TTest262Correction): TTest262CorrectionOutcome;

{ How a run's console summary names an outcome }
function Test262CorrectionOutcomeText(
  const AOutcome: TTest262CorrectionOutcome): string;

implementation

uses
  {$IFDEF UNIX}
  BaseUnix,
  Unix,
  {$ENDIF}
  Classes,
  Process,
  StrUtils,

  Goccia.ChildProcess,
  Goccia.FileUtils,
  Goccia.TimingUtils,

  Goccia.Base64;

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
  { the corrections are test262's committed bytes, so git must not convert
    line endings as it reads or writes the suite. Git for Windows sets
    core.autocrlf=true in its system configuration, which made git apply
    write a corrected test with CRLF endings; on the command line the
    setting overrides every configuration file. test262 sets no text
    attribute, so nothing else converts }
  GIT_NO_EOL_CONVERSION = 'core.autocrlf=false';
  { variables that point git at another repository than the suite's }
  GIT_INDEX_VARIABLE = 'GIT_INDEX_FILE';
  {$IFNDEF UNIX}
  { how long a run waits for another to finish with the suite's corrections }
  LOCK_TIMEOUT_MS = 120000;
  LOCK_RETRY_MS = 50;
  {$ENDIF}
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

{ Runs git with AArguments in ASuiteDir, AInput on its standard input and
  AEnvironment's NAME=path entries, each a variable that holds a path, added
  to its environment, and returns its exit status, or GIT_NOT_STARTED;
  AOutput is what it wrote to standard output and standard error, or why it
  could not be started. }
function RunGit(const ASuiteDir: string; const AArguments: array of string;
  const AInput: RawByteString; const AEnvironment: array of string;
  out AOutput: string): Integer;
var
  Git: TChildProcess;
  K, Separator: Integer;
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
    Git.Parameters.Add('-c');
    Git.Parameters.Add(GIT_NO_EOL_CONVERSION);
    for K := 0 to High(AArguments) do
      Git.Parameters.Add(AArguments[K]);
    Git.CurrentDirectory := ASuiteDir;
    { each entry as this process was given it, without the variables that
      would point git at another repository; the paths git is given go out as
      UTF-8, as git takes a path's bytes }
    Git.InheritEnvironment(GIT_REDIRECT_VARIABLES);
    Git.AddEnvironmentPath(GIT_CEILING_VARIABLE,
      ExtractFileDir(ExcludeTrailingPathDelimiter(ASuiteDir)));
    for K := 0 to High(AEnvironment) do
    begin
      Separator := Pos('=', AEnvironment[K]);
      Git.AddEnvironmentPath(Copy(AEnvironment[K], 1, Separator - 1),
        Copy(AEnvironment[K], Separator + 1, MaxInt));
    end;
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
  correction. It is checked against a private index read from HEAD, so
  neither the working tree nor what the suite's own index has staged can make
  it look so, and the suite's index is neither read nor locked. A suite that
  is not a checkout, or has no commit, gives False; one whose HEAD git cannot
  read into the private index raises. }
function CommitHasCorrection(const ASuiteDir, AName: string;
  const APatch: RawByteString): Boolean;
var
  IndexPath, IndexVariable, Output: string;
begin
  if RunGit(ASuiteDir, ['rev-parse', '--verify', '--quiet', 'HEAD^{commit}'],
     '', [], Output) <> 0 then
    Exit(False);
  IndexPath := IncludeTrailingPathDelimiter(HostTempDirectory) +
    Format('goccia-test262-index-%d', [GetProcessID]);
  IndexVariable := GIT_INDEX_VARIABLE + '=' + IndexPath;
  try
    if RunGit(ASuiteDir, ['read-tree', 'HEAD'], '', [IndexVariable],
       Output) <> 0 then
      raise ETest262Correction.CreateFmt(
        'cannot check whether the commit of the test262 suite at %s already ' +
        'has the correction %s: git read-tree HEAD failed: %s',
        [ASuiteDir, AName, Trim(Output)]);
    Result := RunGitApply(ASuiteDir, AName, ['--check', '--reverse',
      '--cached'], APatch, [IndexVariable], Output) = 0;
  finally
    DeleteFile(IndexPath);
  end;
end;

type
  TSuiteLock = record
    Handle: THandle;
    Path: string;
  end;

{ An exclusive lock on the suite at its physical path ASuite, held while a
  correction is checked and applied, so that runners started at once on one
  checkout do not apply it twice or read a file one of them is rewriting. Its
  file is in the temporary directory, named after the path, and goes when the
  lock is released; the lock goes with the handle, also when the runner
  dies. }
function LockSuite(const ASuite: string): TSuiteLock;
var
  Hash: UInt32;
  K: Integer;
  PathBytes: RawByteString;
  {$IFDEF UNIX}
  Held, Named: Stat;
  {$ELSE}
  Deadline: QWord;
  {$ENDIF}
begin
  { FNV-1a over the path's UTF-8 bytes }
  PathBytes := UTF8Encode(ASuite);
  Hash := $811C9DC5;
  for K := 1 to Length(PathBytes) do
    Hash := UInt32((QWord(Hash xor Ord(PathBytes[K])) * $01000193) and
      $FFFFFFFF);
  Result.Path := IncludeTrailingPathDelimiter(HostTempDirectory) +
    Format('goccia-test262-corrections-%s.lock', [IntToHex(Hash, 8)]);
  {$IFDEF UNIX}
  repeat
    Result.Handle := fpOpen(AnsiString(Result.Path), O_RDWR or O_CREAT, &600);
    if Result.Handle = THandle(-1) then
      raise ETest262Correction.CreateFmt('cannot open the lock file %s: %s',
        [Result.Path, SysErrorMessage(fpgeterrno)]);
    if fpFlock(Result.Handle, LOCK_EX) <> 0 then
    begin
      FileClose(Result.Handle);
      raise ETest262Correction.CreateFmt('cannot lock %s: %s',
        [Result.Path, SysErrorMessage(fpgeterrno)]);
    end;
    { the run that held it before may have removed the file on release, and
      another run may lock a new one at that path: hold the lock only on the
      file the path still names }
    if (fpFStat(Result.Handle, Held) = 0) and
       (fpStat(AnsiString(Result.Path), Named) = 0) and
       (Held.st_dev = Named.st_dev) and (Held.st_ino = Named.st_ino) then
      Exit;
    FileClose(Result.Handle);
  until False;
  {$ELSE}
  Deadline := GetTickMilliseconds + LOCK_TIMEOUT_MS;
  repeat
    Result.Handle := FileCreate(Result.Path, fmShareExclusive, 0);
    if Result.Handle <> THandle(-1) then
      Exit;
    Sleep(LOCK_RETRY_MS);
  until GetTickMilliseconds > Deadline;
  raise ETest262Correction.CreateFmt('cannot lock %s: another run holds it',
    [Result.Path]);
  {$ENDIF}
end;

procedure UnlockSuite(const ALock: TSuiteLock);
begin
  { removed while still held, so no run locks the file once it is gone from
    the path (Unix); on Windows no other run can open it until it is closed }
  {$IFDEF UNIX}
  DeleteFile(ALock.Path);
  {$ENDIF}
  FileClose(ALock.Handle);
  {$IFNDEF UNIX}
  DeleteFile(ALock.Path);
  {$ENDIF}
end;

{ Applies APatch to the suite ASuite, whose lock the caller holds }
function ApplyLocked(const ASuite, AName: string;
  const APatch: RawByteString): TTest262CorrectionOutcome;
var
  Output, ReverseOutput: string;
begin
  if CommitHasCorrection(ASuite, AName, APatch) then
    raise ETest262Correction.CreateFmt(
      'the test262 suite at %s already has the correction %s in its own ' +
      'commit: the pin in scripts/test262-suite-sha.txt includes the ' +
      'change it makes, so delete it from scripts/test262-patches',
      [ASuite, AName]);
  if RunGitApply(ASuite, AName, ['--check'], APatch, [], Output) = 0 then
  begin
    if RunGitApply(ASuite, AName, [], APatch, [], Output) = 0 then
      Exit(tcoApplied);
    raise ETest262Correction.CreateFmt(
      'the test262 correction %s did not apply to the suite at %s: %s',
      [AName, ASuite, Trim(Output)]);
  end;
  if RunGitApply(ASuite, AName, ['--check', '--reverse'], APatch, [],
     ReverseOutput) <> 0 then
  begin
    { one of the two names every file of the patch when a few files differ:
      the shorter one names those }
    if Length(ReverseOutput) < Length(Output) then
      Output := ReverseOutput;
    raise ETest262Correction.CreateFmt(
      'the test262 correction %s does not apply to the suite at %s, and it ' +
      'is not there in full: the suite has changed what it corrects, or ' +
      'holds a part of an earlier run''s correction. To clear such a part, ' +
      'run `git stash -u` in the suite when it is a git checkout of its own, ' +
      'and unpack the suite again when it is not. If the pin in ' +
      'scripts/test262-suite-sha.txt now includes the change it makes, ' +
      'delete it from scripts/test262-patches. git said: %s',
      [AName, ASuite, Trim(Output)]);
  end;
  { the working tree has it and the commit does not: an earlier run's }
  Result := tcoAlreadyApplied;
end;

function ApplyTest262Correction(const ASuiteDir: string;
  const ACorrection: TTest262Correction): TTest262CorrectionOutcome;
var
  Suite: string;
  Patch: RawByteString;
  Paths: TStringArray;
  Lock: TSuiteLock;
  Bytes: TBytes;
begin
  { git finds the repository from the physical directory, so the ceiling
    above it comes from the physical path too: a suite reached through a
    symbolic link has its parent elsewhere }
  Suite := CanonicalHostPath(ASuiteDir);
  if Suite = '' then
    Suite := ExpandFileName(ASuiteDir);
  if not TryDecodeBase64Standard(ACorrection.EncodedPatch, Bytes) then
    raise ETest262Correction.CreateFmt(
      'the test262 correction %s is not valid base64: rebuild the runner ' +
      'with lwpt, which embeds it', [ACorrection.Name]);
  SetString(Patch, PAnsiChar(Pointer(Bytes)), Length(Bytes));
  if not TryReadTest262CorrectionPaths(Patch, Paths) then
    raise ETest262Correction.CreateFmt(
      'cannot read which files the test262 correction %s changes: every ' +
      'file in it needs a "--- a/" or "+++ b/" header with an unquoted path',
      [ACorrection.Name]);
  if not SuiteHasCorrectionDirectory(Suite, Paths) then
    Exit(tcoNotInSuite);
  Lock := LockSuite(Suite);
  try
    Result := ApplyLocked(Suite, ACorrection.Name, Patch);
  finally
    UnlockSuite(Lock);
  end;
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
