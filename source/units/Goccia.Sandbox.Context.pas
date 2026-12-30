unit Goccia.Sandbox.Context;

{$I Goccia.inc}

interface

uses
  Classes,
  SysUtils,

  Goccia.HostEnvironment,
  Goccia.SandboxShell,
  Goccia.SandboxVirtualFileSystem,
  Goccia.UnicodeStringList;

const
  DEFAULT_SANDBOX_BYTE_QUOTA = 16 * 1024 * 1024;
  DEFAULT_SANDBOX_NODE_QUOTA = 4096;
  { The diff formats of runScript's `diff` option and `goccia --diff=`. A
    JSON diff always carries timestamp metadata; a unified one never does. }
  SANDBOX_DIFF_FORMAT_JSON = 'json';
  SANDBOX_DIFF_FORMAT_UNIFIED = 'unified';

type
  { DiffJson, DiffJson with each created or changed file's bytes, or
    DiffUnified. }
  TGocciaSandboxDiffFormat = (sdfJson, sdfJsonContents, sdfUnified);

  { What a run did to one path since the baseline. A file that took a
    directory's place, or the reverse, is replaced. }
  TGocciaSandboxChangeKind = (
    schCreate,
    schMakeDirectory,
    schModify,
    schReplace,
    schDelete
  );

  TGocciaSandboxChange = record
    Kind: TGocciaSandboxChangeKind;
    Path: string;
    { What the path is now; for a deleted one, what it was. }
    NodeKind: TSandboxFsNodeKind;
    { Sizes in bytes, 0 where there is no file; for a replaced or deleted
      directory, how many entries it has or had. }
    OldBytes: Int64;
    NewBytes: Int64;
  end;

  TGocciaSandboxChangeArray = array of TGocciaSandboxChange;

  TGocciaSandboxContext = class;

  { A sandbox filesystem clock that reads a host clock's epoch time, so file
    timestamps follow the same clock as the script's Date and Temporal.Now.
    Over TGocciaHostEnvironment.DeterministicClock every timestamp is the
    deterministic profile's epoch instant. Holds a reference to AClock,
    which must be assigned. }
  TGocciaSandboxFsHostClock = class(TSandboxFsClock)
  private
    FClock: IGocciaHostClock;
  public
    constructor Create(const AClock: IGocciaHostClock);
    function Now: TDateTime; override;
  end;

  { What a nested run copies into its isolated child filesystem: a path of
    the parent sandbox (runScript's `copy` / `goccia --copy`, the analogue
    of GocciaRunner's --copy), or inline text or bytes. }
  TGocciaSandboxCopyKind = (
    sckParentPath,
    sckText,
    sckBytes
  );

  TGocciaSandboxCopySpec = record
    Kind: TGocciaSandboxCopyKind;
    FromPath: string;
    ToPath: string;
    ToDirectory: Boolean;
    Path: string;
    Text: string;
    Bytes: TBytes;
  end;

  TGocciaSandboxCopySpecArray = array of TGocciaSandboxCopySpec;

  TGocciaSandboxRunOptions = record
    Isolated: Boolean;
    Copies: TGocciaSandboxCopySpecArray;
    IncludeDiff: Boolean;
    { SANDBOX_DIFF_FORMAT_JSON or SANDBOX_DIFF_FORMAT_UNIFIED. }
    DiffFormat: string;
  end;

  { Why a sandbox run ended, as a value the host can branch on.

    ErrorMessage stays the human-readable text it always was; this is
    additive and never replaces it.  The distinction that matters is
    "the guest program failed" versus "the guest hit a ceiling the host
    set" — those arrive through the same string today and a host cannot
    tell a runaway from a bug without parsing prose.

    The dividing line is who is at fault, so nothing the guest can
    trigger may classify as sfkHostError: a guest that can name its own
    failure kind has erased the distinction the type exists to draw.
    Anything the guest chose — a path it passed, a copy it asked for, a
    ceiling it ran into — is its own error or the ceiling it hit.

    sfkChildProcessCrash is reserved and never produced in-process: a
    crashed child is only observable once execution moves out of process
    (see ADR 0106), and naming it here keeps that outcome from being
    folded into sfkHostError when it lands. }
  TGocciaSandboxFailureKind = (
    { The run completed; Ok is True and no error was reported. }
    sfkNone,
    { The guest program failed: it threw, failed to parse or link, or
      named a path that the sandbox filesystem does not have — its own
      entry path, or a path it asked to copy into a child. }
    sfkScriptError,
    { A host-set resource ceiling refused the run: memory budget,
      instruction limit, sandbox filesystem quota, or nesting depth. }
    sfkResourceLimit,
    { The execution deadline elapsed. }
    sfkTimeout,
    { The runner itself could not carry the run out — a native error
      with no engine meaning and no guest-reachable cause. }
    sfkHostError,
    { Reserved: an out-of-process child died without reporting. }
    sfkChildProcessCrash
  );

  { Raised when the guest asks to nest runScript deeper than the runner
    permits.  Typed rather than a bare Exception so the ceiling
    classifies as the resource limit it is, instead of falling through
    to the host-error branch or being recognised by message text. }
  EGocciaSandboxNestingLimitExceeded = class(Exception);
  { Raised when the native stack has no room for a nested run's engine: the
    script gets a RangeError that it can catch, as for its own recursion. }
  EGocciaSandboxStackLow = class(Exception);
  { Raised when a host's callback raised an exception inside a nested run and
    the calling engine carries it (Goccia.VM CarryHostException), which ends
    the calling run too. }
  EGocciaSandboxHostException = class(Exception);

  TGocciaSandboxRunResult = record
    Ok: Boolean;
    ExitCode: Integer;
    Output: string;
    ErrorOutput: string;
    ErrorMessage: string;
    FailureKind: TGocciaSandboxFailureKind;
    Diff: string;
    DiffRequested: Boolean;
    { A nested run's completion value for the calling program's realm: the
      engine's values are its own, so the child encodes it
      (Goccia.Sandbox EncodeSandboxValue) and the caller decodes it in its
      realm. The root run's when the host was asked for it
      (TGocciaSandboxHost.CopyRootResult). }
    ResultEncoded: string;
    HasResultEncoded: Boolean;
    { The root run's completion value as --print shows it, when the host was
      asked for it (TGocciaSandboxHost.PrintRootResult). }
    ResultText: string;
    HasResultText: Boolean;
  end;

  TGocciaSandboxRunScriptCallback = function(
    const AContext: TGocciaSandboxContext; const AEntryPath: string;
    const AOptions: TGocciaSandboxRunOptions): TGocciaSandboxRunResult of object;

  TGocciaSandboxContext = class
  private
    FFs: TSandboxVirtualFileSystem;
    FBaseline: TSandboxVirtualFileSystem;
    FClock: TSandboxFsClock;
    FShell: TSandboxShell;
    FRunScriptCallback: TGocciaSandboxRunScriptCallback;

    function HandleShellExec(const ACommand: string;
      const AArgs: TStringArray; const AContext: TSandboxShellCommandContext;
      var AResult: TExecResult): Boolean;
    procedure HandleShellWork;
    procedure HandleShellMemory(const ABytes: Int64; const AReserve: Boolean);
    function HandleShellRegexCompile(const APattern: string;
      const ALiteral, AIgnoreCase: Boolean; out AHandle: Pointer;
      out AError: string): Boolean;
    function HandleShellRegexMatch(const AHandle: Pointer; const AText: string;
      const AStartIndex: Integer;
      out AMatch: TSandboxShellRegexMatchResult): Boolean;
    procedure HandleShellRegexFree(const AHandle: Pointer);
    procedure AddParentPathCopy(var AOptions: TGocciaSandboxRunOptions;
      const ASpec, AWorkingDirectory: string);
    function ParseShellRunOptions(const AArgs: TStringArray;
      const AWorkingDirectory: string; out AEntryPath: string;
      out AOptions: TGocciaSandboxRunOptions; out AError: string): Boolean;
    procedure CollectPaths(const AFs: TSandboxVirtualFileSystem;
      const APath: string; var APaths: TStringArray; var ACount: Integer);
    function SortedPaths(const AFs: TSandboxVirtualFileSystem): TStringArray;
    procedure AppendJsonChange(const ABuilder: TUnicodeStringList;
      var AFirst: Boolean; const AKind, APath: string;
      const AOldBytes, ANewBytes: Int64; const AMoreFields: string = '');
    procedure AppendJsonMetadataChange(const ABuilder: TUnicodeStringList;
      var AFirst: Boolean; const APath: string;
      const ABaselineStat, ACurrentStat: TSandboxFsStat);
    procedure AppendUnifiedMetadataChange(var AResult: string;
      const APath: string; const ABaselineStat,
      ACurrentStat: TSandboxFsStat;
  const ALineBreak: string);
  public
    { AClock stamps every file and directory the context's filesystem holds,
      from its root on, and the baseline CaptureBaseline forks keeps it; nil
      reads the wall clock. The context does not own AClock: the caller
      frees it after the context, and after any context that was given the
      same clock (an isolated nested run's, for one). }
    constructor Create(
      const AQuotaBytes: Int64 = DEFAULT_SANDBOX_BYTE_QUOTA;
      const ANodeQuota: Integer = DEFAULT_SANDBOX_NODE_QUOTA;
      const AClock: TSandboxFsClock = nil);
    destructor Destroy; override;

    { What Changes and the diffs compare with: a copy of the filesystem as it
      is now. Without one, everything counts as new. }
    procedure CaptureBaseline;
    { What changed since the baseline, by path: what there is now first, then
      what is gone. }
    function Changes: TGocciaSandboxChangeArray;
    { The paths of all files, in code point order. }
    function Files: TStringArray;
    { Writes a file with the directories it needs. }
    procedure StoreFile(const APath: string; const AData: TBytes);
    { AIncludeContents: each change that leaves a file carries its bytes, so
      a host can apply the diff without reading the sandbox. ALineBreak ends
      each line that the diff adds; the files' own text and names stay. }
    function DiffJson(const AIncludeMetadata: Boolean = False;
      const AIncludeContents: Boolean = False;
      const ALineBreak: string = sLineBreak): string;
    function DiffUnified(const AIncludeMetadata: Boolean = False;
      const ALineBreak: string = sLineBreak): string;

    property Fs: TSandboxVirtualFileSystem read FFs;
    property Baseline: TSandboxVirtualFileSystem read FBaseline;
    { The clock the context was created with; nil for the wall clock. }
    property Clock: TSandboxFsClock read FClock;
    property Shell: TSandboxShell read FShell;
    property RunScriptCallback: TGocciaSandboxRunScriptCallback
      read FRunScriptCallback write FRunScriptCallback;
  end;

function DefaultSandboxRunOptions: TGocciaSandboxRunOptions;
{ The wire name of a failure kind.  Hosts see these strings — runScript
  exposes them as its `failureKind` property — so they are a stable
  contract: rename a value here and every host branching on it breaks. }
function SandboxFailureKindName(
  const AKind: TGocciaSandboxFailureKind): string;

implementation

uses
  Goccia.Base64,
  Goccia.EngineFault,
  Goccia.JSON.Utils,
  Goccia.NativeLimits,
  Goccia.NumericText,
  Goccia.RegExp.VM,
  Goccia.Sandbox.Search,
  Goccia.TextSemantics;

const
  { Added to twice the count when the diff's path array grows. }
  PATH_CAPACITY_STEP = 16;
  SANDBOX_FAILURE_KIND_NAMES: array[TGocciaSandboxFailureKind] of string = (
    'none',
    'script-error',
    'resource-limit',
    'timeout',
    'host-error',
    'child-process-crash'
  );
  CHANGE_KIND_NAMES: array[TGocciaSandboxChangeKind] of string = (
    'create',
    'mkdir',
    'modify',
    'replace',
    'delete'
  );

function SandboxFailureKindName(
  const AKind: TGocciaSandboxFailureKind): string;
begin
  Result := SANDBOX_FAILURE_KIND_NAMES[AKind];
end;

function DefaultSandboxRunOptions: TGocciaSandboxRunOptions;
begin
  Result.Isolated := False;
  Result.Copies := nil;
  Result.IncludeDiff := False;
  Result.DiffFormat := SANDBOX_DIFF_FORMAT_JSON;
end;

procedure AppendCopySpec(var AOptions: TGocciaSandboxRunOptions;
  const ACopy: TGocciaSandboxCopySpec);
var
  Index: Integer;
begin
  Index := Length(AOptions.Copies);
  SetLength(AOptions.Copies, Index + 1);
  AOptions.Copies[Index] := ACopy;
end;

function HasPrefix(const AValue, APrefix: string): Boolean;
begin
  Result := Copy(AValue, 1, Length(APrefix)) = APrefix;
end;

function IsDirectoryTargetPath(const APath: string): Boolean;
var
  Path: string;
begin
  Path := NormalizeSandboxPathSeparators(APath);
  Result := (Path = '/') or ((Path <> '') and (Path[Length(Path)] = '/'));
end;

{ TGocciaSandboxFsHostClock }

constructor TGocciaSandboxFsHostClock.Create(const AClock: IGocciaHostClock);
begin
  if not Assigned(AClock) then
    raise EArgumentException.Create(
      'TGocciaSandboxFsHostClock needs a host clock');
  inherited Create;
  FClock := AClock;
end;

function TGocciaSandboxFsHostClock.Now: TDateTime;
begin
  Result := SandboxUnixNanosecondsToDateTime(FClock.EpochNanoseconds);
end;

{ TGocciaSandboxContext }

constructor TGocciaSandboxContext.Create(const AQuotaBytes: Int64;
  const ANodeQuota: Integer; const AClock: TSandboxFsClock);
begin
  inherited Create;
  FClock := AClock;
  FFs := TSandboxVirtualFileSystem.Create(AQuotaBytes, ANodeQuota, AClock);
  FShell := TSandboxShell.Create(FFs, False);
  FShell.ExecHandler := HandleShellExec;
  FShell.OnWork := HandleShellWork;
  FShell.OnMemory := HandleShellMemory;
  FShell.OnRegexCompile := HandleShellRegexCompile;
  FShell.OnRegexMatch := HandleShellRegexMatch;
  FShell.OnRegexFree := HandleShellRegexFree;
end;

destructor TGocciaSandboxContext.Destroy;
begin
  FBaseline.Free;
  FShell.Free;
  FFs.Free;
  inherited;
end;

procedure TGocciaSandboxContext.CaptureBaseline;
begin
  FBaseline.Free;
  FBaseline := FFs.Fork;
end;

procedure TGocciaSandboxContext.AddParentPathCopy(
  var AOptions: TGocciaSandboxRunOptions;
  const ASpec, AWorkingDirectory: string);
var
  SeparatorIndex: Integer;
  SourcePath: string;
  TargetPath: string;
  CopySpec: TGocciaSandboxCopySpec;
begin
  SeparatorIndex := Pos('=', ASpec);
  if SeparatorIndex > 0 then
  begin
    SourcePath := Copy(ASpec, 1, SeparatorIndex - 1);
    TargetPath := Copy(ASpec, SeparatorIndex + 1, MaxInt);
  end
  else
  begin
    SourcePath := ASpec;
    TargetPath := '';
  end;

  CopySpec.Kind := sckParentPath;
  CopySpec.FromPath := FFs.Normalize(SourcePath, AWorkingDirectory);
  if TargetPath = '' then
    CopySpec.ToPath := CopySpec.FromPath
  else
    CopySpec.ToPath := FFs.Normalize(TargetPath, '/');
  CopySpec.ToDirectory := IsDirectoryTargetPath(TargetPath);
  CopySpec.Path := '';
  CopySpec.Text := '';
  CopySpec.Bytes := nil;
  AppendCopySpec(AOptions, CopySpec);
  AOptions.Isolated := True;
end;

function TGocciaSandboxContext.ParseShellRunOptions(
  const AArgs: TStringArray; const AWorkingDirectory: string;
  out AEntryPath: string; out AOptions: TGocciaSandboxRunOptions;
  out AError: string): Boolean;
var
  Index: Integer;
  Arg: string;
begin
  Result := False;
  AEntryPath := '';
  AError := '';
  AOptions := DefaultSandboxRunOptions;

  Index := 0;
  while Index <= High(AArgs) do
  begin
    Arg := AArgs[Index];
    if Arg = '--sandbox' then
      AOptions.Isolated := True
    else if Arg = '--diff' then
    begin
      AOptions.IncludeDiff := True;
      AOptions.Isolated := True;
    end
    else if HasPrefix(Arg, '--diff=') then
    begin
      AOptions.DiffFormat := Copy(Arg, Length('--diff=') + 1, MaxInt);
      if (AOptions.DiffFormat <> SANDBOX_DIFF_FORMAT_JSON) and
         (AOptions.DiffFormat <> SANDBOX_DIFF_FORMAT_UNIFIED) then
      begin
        AError := '--diff must be json or unified';
        Exit;
      end;
      AOptions.IncludeDiff := True;
      AOptions.Isolated := True;
    end
    else if Arg = '--copy' then
    begin
      Inc(Index);
      if Index > High(AArgs) then
      begin
        AError := '--copy requires a value';
        Exit;
      end;
      AddParentPathCopy(AOptions, AArgs[Index], AWorkingDirectory);
    end
    else if HasPrefix(Arg, '--copy=') then
      AddParentPathCopy(AOptions, Copy(Arg, Length('--copy=') + 1, MaxInt),
        AWorkingDirectory)
    { The pre-0.14 names fail with their replacement rather than being read
      as an entry path. }
    else if (Arg = '--seed') or HasPrefix(Arg, '--seed=') then
    begin
      AError := '--seed was removed; use --copy <from>[=<to>]';
      Exit;
    end
    else if (Arg = '--diff-format') or HasPrefix(Arg, '--diff-format=') then
    begin
      AError := '--diff-format was removed; use --diff=json or --diff=unified';
      Exit;
    end
    else if Arg = '--diff-metadata' then
    begin
      AError := '--diff-metadata was removed; JSON diffs always include ' +
        'timestamp metadata (use --diff)';
      Exit;
    end
    else if HasPrefix(Arg, '--allow-') or HasPrefix(Arg, '--deny-') then
    begin
      AError := Arg + ': the nested goccia shell takes no capability flags; ' +
        'a child inherits its parent''s capabilities';
      Exit;
    end
    else if HasPrefix(Arg, '-') and (Arg <> '-') then
    begin
      AError := 'unknown option ' + Arg + ' (options: --sandbox, ' +
        '--copy <from[=to]>, --diff[=json|unified])';
      Exit;
    end
    else if AEntryPath = '' then
      AEntryPath := Arg
    else
    begin
      AError := 'unexpected argument: ' + Arg;
      Exit;
    end;
    Inc(Index);
  end;

  if AEntryPath = '' then
  begin
    AError := 'expected: goccia [--sandbox] [--copy <from[=to]>] ' +
      '[--diff[=json|unified]] <sandbox-entry.js>';
    Exit;
  end;

  AEntryPath := FFs.Normalize(AEntryPath, AWorkingDirectory);
  Result := True;
end;

function TGocciaSandboxContext.HandleShellExec(const ACommand: string;
  const AArgs: TStringArray; const AContext: TSandboxShellCommandContext;
  var AResult: TExecResult): Boolean;
var
  EntryPath: string;
  Options: TGocciaSandboxRunOptions;
  RunResult: TGocciaSandboxRunResult;
  Error: string;
begin
  Result := ACommand = 'goccia';
  if not Result then
    Exit;

  if not ParseShellRunOptions(AArgs, AContext.WorkingDirectory, EntryPath,
    Options, Error) then
  begin
    AResult.ErrorOutput := AResult.ErrorOutput +
      'goccia: ' + Error + #10;
    AResult.ExitCode := 2;
    Exit;
  end;

  if not Assigned(FRunScriptCallback) then
  begin
    AResult.ErrorOutput := AResult.ErrorOutput +
      'goccia: nested script execution is not configured' + #10;
    AResult.ExitCode := 127;
    Exit;
  end;

  RunResult := FRunScriptCallback(Self, EntryPath, Options);
  AResult.Output := AResult.Output + RunResult.Output;
  if RunResult.Diff <> '' then
    AResult.Output := AResult.Output + RunResult.Diff;
  AResult.ErrorOutput := AResult.ErrorOutput + RunResult.ErrorOutput;
  if not RunResult.Ok then
  begin
    if RunResult.ErrorMessage <> '' then
      AResult.ErrorOutput := AResult.ErrorOutput + 'goccia: ' +
        RunResult.ErrorMessage + #10;
    AResult.ExitCode := RunResult.ExitCode;
  end;
end;

procedure TGocciaSandboxContext.HandleShellWork;
begin
  CheckNativeWork;
end;

procedure TGocciaSandboxContext.HandleShellMemory(const ABytes: Int64;
  const AReserve: Boolean);
begin
  if AReserve then
    ReserveNativeBytes(ABytes)
  else
    ReleaseNativeBytes(ABytes);
end;

function TGocciaSandboxContext.HandleShellRegexCompile(const APattern: string;
  const ALiteral, AIgnoreCase: Boolean; out AHandle: Pointer;
  out AError: string): Boolean;
var
  Compiled: TSandboxSearchRegex;
begin
  AHandle := nil;
  AError := '';
  try
    Compiled := TSandboxSearchRegex.Create(APattern, ALiteral, AIgnoreCase);
    AHandle := Pointer(Compiled);
    Result := True;
  except
    on E: ESandboxGrepPatternError do
    begin
      AError := E.Message;
      Result := False;
    end;
  end;
end;

function TGocciaSandboxContext.HandleShellRegexMatch(const AHandle: Pointer;
  const AText: string; const AStartIndex: Integer;
  out AMatch: TSandboxShellRegexMatchResult): Boolean;
var
  Compiled: TSandboxSearchRegex;
  MatchStart, MatchLen: Integer;
  Groups: TStringArray;
begin
  AMatch := Default(TSandboxShellRegexMatchResult);
  Compiled := TSandboxSearchRegex(AHandle);
  try
    Result := Compiled.Match(AText, AStartIndex, MatchStart, MatchLen, Groups);
    if Result then
    begin
      AMatch.Matched := True;
      AMatch.StartIndex := MatchStart;
      AMatch.MatchLength := MatchLen;
      AMatch.Groups := Groups;
    end;
  except
    on E: ERegExpStackExhausted do
      raise ESandboxShellLimitError.Create(E.Message);
    on E: ERegExpRuntimeError do
      raise ESandboxShellLimitError.Create(E.Message);
    on E: Exception do
    begin
      if IsEngineFault(E) then
        raise;
      raise;
    end;
  end;
end;

procedure TGocciaSandboxContext.HandleShellRegexFree(const AHandle: Pointer);
begin
  TSandboxSearchRegex(AHandle).Free;
end;

procedure TGocciaSandboxContext.CollectPaths(
  const AFs: TSandboxVirtualFileSystem; const APath: string;
  var APaths: TStringArray; var ACount: Integer);
var
  Entries: TSandboxFsStatArray;
  I: Integer;
begin
  if ACount = Length(APaths) then
    SetLength(APaths, ACount * 2 + PATH_CAPACITY_STEP);
  APaths[ACount] := APath;
  Inc(ACount);
  if not AFs.IsDirectory(APath) then
    Exit;

  Entries := AFs.SnapshotList(APath);
  for I := 0 to High(Entries) do
    CollectPaths(AFs, Entries[I].Path, APaths, ACount);
end;

{ The diff's path lists: every path of AFs, the root included, in code
  point order (CompareSandboxNames), case-sensitive, so paths that differ
  only by case are kept apart and the order of the changes is never a
  locale's collation or a case fold. The paths stay UTF-16: a TStringList
  would hold each as an AnsiString, where two names that differ only in a
  lone surrogate are one path. }
function TGocciaSandboxContext.SortedPaths(
  const AFs: TSandboxVirtualFileSystem): TStringArray;
var
  Count: Integer;
begin
  Result := nil;
  Count := 0;
  CollectPaths(AFs, '/', Result, Count);
  SetLength(Result, Count);
  SortSandboxNames(Result);
end;

procedure TGocciaSandboxContext.AppendJsonChange(
  const ABuilder: TUnicodeStringList; var AFirst: Boolean;
  const AKind, APath: string; const AOldBytes, ANewBytes: Int64;
  const AMoreFields: string);
begin
  if not AFirst then
    ABuilder[ABuilder.Count - 1] := ABuilder[ABuilder.Count - 1] + ',';
  ABuilder.Add('    { "kind": "' + EscapeJSONString(AKind) + '", "path": "' +
    EscapeJSONString(APath) + '", "oldBytes": ' + IntToStr(AOldBytes) +
    ', "newBytes": ' + IntToStr(ANewBytes) + AMoreFields + ' }');
  AFirst := False;
end;

function TimestampMillisecondsText(const AValue: TDateTime): string;
var
  FormatSettings: TFormatSettings;
begin
  FormatSettings := CreateInvariantFormatSettings;
  Result := FloatToStr(SandboxDateTimeToUnixMilliseconds(AValue),
    FormatSettings);
end;

procedure TGocciaSandboxContext.AppendJsonMetadataChange(
  const ABuilder: TUnicodeStringList; var AFirst: Boolean; const APath: string;
  const ABaselineStat, ACurrentStat: TSandboxFsStat);
var
  Changes: string;
  FirstField: Boolean;

  procedure AppendTimestamp(const AName: string; const AOldValue,
    ANewValue: TDateTime);
  begin
    if AOldValue = ANewValue then
      Exit;
    if not FirstField then
      Changes := Changes + ', ';
    Changes := Changes + '"' + AName + '": { "old": ' +
      TimestampMillisecondsText(AOldValue) + ', "new": ' +
      TimestampMillisecondsText(ANewValue) + ' }';
    FirstField := False;
  end;

begin
  Changes := '';
  FirstField := True;
  AppendTimestamp('atimeMs', ABaselineStat.AccessedAt,
    ACurrentStat.AccessedAt);
  AppendTimestamp('mtimeMs', ABaselineStat.ModifiedAt,
    ACurrentStat.ModifiedAt);
  AppendTimestamp('ctimeMs', ABaselineStat.ChangedAt,
    ACurrentStat.ChangedAt);
  AppendTimestamp('birthtimeMs', ABaselineStat.BirthTime,
    ACurrentStat.BirthTime);
  if FirstField then
    Exit;

  if not AFirst then
    ABuilder[ABuilder.Count - 1] := ABuilder[ABuilder.Count - 1] + ',';
  ABuilder.Add('    { "path": "' + EscapeJSONString(APath) +
    '", "changes": { ' + Changes + ' } }');
  AFirst := False;
end;

procedure TGocciaSandboxContext.AppendUnifiedMetadataChange(
  var AResult: string; const APath: string; const ABaselineStat,
  ACurrentStat: TSandboxFsStat;
  const ALineBreak: string);
var
  Changes: string;

  procedure AppendTimestamp(const AName: string; const AOldValue,
    ANewValue: TDateTime);
  begin
    if AOldValue = ANewValue then
      Exit;
    Changes := Changes + '-' + AName + ': ' +
      TimestampMillisecondsText(AOldValue) + ALineBreak;
    Changes := Changes + '+' + AName + ': ' +
      TimestampMillisecondsText(ANewValue) + ALineBreak;
  end;

begin
  Changes := '';
  AppendTimestamp('atimeMs', ABaselineStat.AccessedAt,
    ACurrentStat.AccessedAt);
  AppendTimestamp('mtimeMs', ABaselineStat.ModifiedAt,
    ACurrentStat.ModifiedAt);
  AppendTimestamp('ctimeMs', ABaselineStat.ChangedAt,
    ACurrentStat.ChangedAt);
  AppendTimestamp('birthtimeMs', ABaselineStat.BirthTime,
    ACurrentStat.BirthTime);
  if Changes <> '' then
    AResult := AResult + '@@ sandbox metadata changed ' + APath + ' @@' +
      ALineBreak + Changes;
end;

{ The lines of ALines, each ended by ALineBreak. }
function JoinLines(const ALines: TUnicodeStringList;
  const ALineBreak: string): string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to ALines.Count - 1 do
    Result := Result + ALines[I] + ALineBreak;
end;

function TGocciaSandboxContext.Files: TStringArray;
var
  Paths: TStringArray;
  I, Count: Integer;
begin
  Paths := SortedPaths(FFs);
  Count := 0;
  for I := 0 to High(Paths) do
    if FFs.IsFile(Paths[I]) then
    begin
      Paths[Count] := Paths[I];
      Inc(Count);
    end;
  SetLength(Paths, Count);
  Result := Paths;
end;

procedure TGocciaSandboxContext.StoreFile(const APath: string;
  const AData: TBytes);
begin
  FFs.StoreAllBytes(APath, AData);
end;

function TGocciaSandboxContext.Changes: TGocciaSandboxChangeArray;
var
  CurrentPaths, BaselinePaths: TStringArray;
  Count, I: Integer;
  Path: string;
  CurrentStat, BaselineStat: TSandboxFsStat;

  procedure Add(const AKind: TGocciaSandboxChangeKind;
    const ANodeKind: TSandboxFsNodeKind; const AOldBytes, ANewBytes: Int64);
  begin
    if Count = Length(Result) then
      SetLength(Result, Count * 2 + PATH_CAPACITY_STEP);
    Result[Count].Kind := AKind;
    Result[Count].Path := Path;
    Result[Count].NodeKind := ANodeKind;
    Result[Count].OldBytes := AOldBytes;
    Result[Count].NewBytes := ANewBytes;
    Inc(Count);
  end;

begin
  Result := nil;
  Count := 0;
  BaselinePaths := nil;
  if Assigned(FBaseline) then
    BaselinePaths := SortedPaths(FBaseline);
  CurrentPaths := SortedPaths(FFs);
  for I := 0 to High(CurrentPaths) do
  begin
    Path := CurrentPaths[I];
    if Path = '/' then
      Continue;
    CurrentStat := FFs.Stat(Path);
    if (not Assigned(FBaseline)) or (not FBaseline.Exists(Path)) then
    begin
      if CurrentStat.Kind = nkFile then
        Add(schCreate, nkFile, 0, CurrentStat.Size)
      else
        Add(schMakeDirectory, nkDirectory, 0, 0);
      Continue;
    end;
    BaselineStat := FBaseline.Stat(Path);
    if CurrentStat.Kind <> BaselineStat.Kind then
      Add(schReplace, CurrentStat.Kind, BaselineStat.Size, CurrentStat.Size)
    else if (CurrentStat.Kind = nkFile) and
      not FFs.SnapshotSameBytes(Path, FBaseline, Path) then
      Add(schModify, nkFile, BaselineStat.Size, CurrentStat.Size);
  end;
  for I := 0 to High(BaselinePaths) do
  begin
    Path := BaselinePaths[I];
    if (Path = '/') or FFs.Exists(Path) then
      Continue;
    BaselineStat := FBaseline.Stat(Path);
    Add(schDelete, BaselineStat.Kind, BaselineStat.Size, 0);
  end;
  SetLength(Result, Count);
end;

function TGocciaSandboxContext.DiffJson(
  const AIncludeMetadata, AIncludeContents: Boolean;
  const ALineBreak: string): string;
var
  Builder: TUnicodeStringList;
  CurrentPaths: TStringArray;
  First: Boolean;
  I: Integer;
  Path, Contents: string;
  Change: TGocciaSandboxChange;
begin
  { Not a TStringList: its lines would hold each path in the process code
    page. }
  Builder := TUnicodeStringList.Create;
  try
    Builder.Add('{');
    Builder.Add('  "changes": [');
    First := True;
    for Change in Changes do
    begin
      Contents := '';
      if AIncludeContents and (Change.Kind <> schDelete) and
        (Change.NodeKind = nkFile) then
        Contents := ', "contents": "' +
          EncodeBase64Standard(FFs.SnapshotReadAllBytes(Change.Path)) + '"';
      AppendJsonChange(Builder, First, CHANGE_KIND_NAMES[Change.Kind],
        Change.Path, Change.OldBytes, Change.NewBytes, Contents);
    end;

    Builder.Add('  ]');
    if AIncludeMetadata then
    begin
      Builder[Builder.Count - 1] := Builder[Builder.Count - 1] + ',';
      Builder.Add('  "metadataChanges": [');
      First := True;
      if Assigned(FBaseline) then
      begin
        CurrentPaths := SortedPaths(FFs);
        for I := 0 to High(CurrentPaths) do
        begin
          Path := CurrentPaths[I];
          if (Path = '/') or (not FBaseline.Exists(Path)) then
            Continue;
          AppendJsonMetadataChange(Builder, First, Path,
            FBaseline.Stat(Path), FFs.Stat(Path));
        end;
      end;
      Builder.Add('  ]');
    end;
    Builder.Add('}');
    Result := JoinLines(Builder, ALineBreak);
  finally
    Builder.Free;
  end;
end;

{ Whether the text's last line has its line break; a text without lines misses
  none. }
function EndsLine(const AText: string): Boolean;
begin
  Result := (AText = '') or (AText[Length(AText)] = #10);
end;

{ Each line of AText after AMark, ended by ALineBreak. AShowMissingEnd says so
  where the last line has no line break. }
function MarkedLines(const AMark, AText: string;
  const AShowMissingEnd: Boolean; const ALineBreak: string): string;
var
  Lines: TUnicodeStringList;
  LineStart, LineEnd: Integer;
begin
  Lines := TUnicodeStringList.Create;
  try
    LineStart := 1;
    while LineStart <= Length(AText) do
    begin
      LineEnd := Pos(#10, AText, LineStart);
      if LineEnd = 0 then
        LineEnd := Length(AText) + 1;
      Lines.Add(AMark + Copy(AText, LineStart, LineEnd - LineStart));
      LineStart := LineEnd + 1;
    end;
    if AShowMissingEnd and not EndsLine(AText) then
      Lines.Add('\ No newline at end of file');
    Result := JoinLines(Lines, ALineBreak);
  finally
    Lines.Free;
  end;
end;

function TGocciaSandboxContext.DiffUnified(
  const AIncludeMetadata: Boolean; const ALineBreak: string): string;
var
  CurrentPaths: TStringArray;
  BaselinePaths: TStringArray;
  I: Integer;
  Path: string;
  Shown: string;
  OldText, NewText: string;
  EndsDiffer: Boolean;
  CurrentStat: TSandboxFsStat;
  BaselineStat: TSandboxFsStat;
begin
  { The unified format is text for a person and has no escape, so it spells an
    unpaired surrogate in a name as U+FFFD, as the console would; the name
    itself, and the JSON format's, keeps it. }
  CurrentPaths := SortedPaths(FFs);
  BaselinePaths := nil;
  if Assigned(FBaseline) then
    BaselinePaths := SortedPaths(FBaseline);
  Result := '';
  for I := 0 to High(CurrentPaths) do
  begin
    Path := CurrentPaths[I];
    if (Path = '/') or (not FFs.IsFile(Path)) then
      Continue;
    if Assigned(FBaseline) and FBaseline.IsFile(Path) and
       FBaseline.SnapshotSameBytes(Path, FFs, Path) then
      Continue;
    Shown := ToWellFormedUTF16(Path);
    Result := Result + '--- ' + Shown + ALineBreak;
    Result := Result + '+++ ' + Shown + ALineBreak;
    Result := Result + '@@ sandbox file changed @@' + ALineBreak;
    NewText := FFs.SnapshotReadAllText(Path);
    if Assigned(FBaseline) and FBaseline.IsFile(Path) then
    begin
      OldText := FBaseline.SnapshotReadAllText(Path);
      { Two texts that differ in their last line break only would look the
        same without the marker diff writes. }
      EndsDiffer := EndsLine(OldText) <> EndsLine(NewText);
      Result := Result + MarkedLines('-', OldText, EndsDiffer, ALineBreak) +
        MarkedLines('+', NewText, EndsDiffer, ALineBreak);
    end
    else
      Result := Result + MarkedLines('+', NewText, False, ALineBreak);
  end;

  for I := 0 to High(BaselinePaths) do
  begin
    Path := BaselinePaths[I];
    if (Path = '/') or (not FBaseline.IsFile(Path)) or FFs.Exists(Path) then
      Continue;
    Shown := ToWellFormedUTF16(Path);
    Result := Result + '--- ' + Shown + ALineBreak;
    Result := Result + '+++ ' + Shown + ALineBreak;
    Result := Result + '@@ sandbox file deleted @@' + ALineBreak;
    Result := Result +
      MarkedLines('-', FBaseline.SnapshotReadAllText(Path), False,
        ALineBreak);
  end;

  if AIncludeMetadata and Assigned(FBaseline) then
    for I := 0 to High(CurrentPaths) do
    begin
      Path := CurrentPaths[I];
      if (Path = '/') or (not FBaseline.Exists(Path)) then
        Continue;
      CurrentStat := FFs.Stat(Path);
      BaselineStat := FBaseline.Stat(Path);
      AppendUnifiedMetadataChange(Result, ToWellFormedUTF16(Path), BaselineStat,
        CurrentStat, ALineBreak);
    end;
end;

end.
