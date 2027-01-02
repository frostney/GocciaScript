{ Goccia.SandboxShell - isolated command execution over Goccia.SandboxVirtualFileSystem.

  A practical POSIX-flavoured command-line interpreter whose entire world is one
  TSandboxVirtualFileSystem instance. Every command is a builtin or host handler;
  there is no process spawning and no host filesystem access, so an unknown
  command is exit 127, not a security hole.

    Shell := TSandboxShell.Create(Fs);
    R := Shell.Exec('echo "hello" | tr a-z A-Z > /work/greeting.txt');
    // R.ExitCode = 0, captured Output / ErrorOutput, no host I/O

  Supported syntax: pipelines ('|'), chaining ('&&', '||', ';', newlines),
  comments ('#'), single/double quotes, backslash escapes, variable expansion
  ('$VAR', braced variable expansion with defaults, '$?', '$PWD'), scoped and
  shell-level 'VAR=VALUE' assignments, globbing (via Goccia.SandboxGlob), and
  redirections ('<', '>', '>>', '2>', '2>>', '2>&1', '1>&2', '/dev/null').

  Deliberately unsupported: bash control-flow scripting (if/for/while/until/
  case/function/eval), command/process substitution, heredocs, subshells, and
  background jobs. }

unit Goccia.SandboxShell;

{$I Goccia.inc}

interface

uses
  Classes,
  Math,
  SysUtils,

  Goccia.NumericText,
  Goccia.OrderedStringMap,
  Goccia.SandboxGlob,
  Goccia.SandboxVirtualFileSystem,
  Goccia.StringIndex;

const
  DEFAULT_SANDBOX_SHELL_MAX_OUTPUT_BYTES = Int64(16) * 1024 * 1024;
  DEFAULT_SANDBOX_SHELL_MAX_COMMAND_LENGTH = 256 * 1024;
  DEFAULT_SANDBOX_SHELL_MAX_TOKENS = 16384;
  DEFAULT_SANDBOX_SHELL_MAX_PIPELINE_STAGES = 64;
  DEFAULT_SANDBOX_SHELL_MAX_CHAIN_COMMANDS = 256;
  DEFAULT_SANDBOX_SHELL_MAX_TREE_DEPTH = 128;
  DEFAULT_SANDBOX_SHELL_MAX_EXPR_DEPTH = 64;
  DEFAULT_SANDBOX_SHELL_MAX_EXPR_NODES = 1024;
  DEFAULT_SANDBOX_SHELL_MAX_XARGS_INVOCATIONS = 4096;
  DEFAULT_SANDBOX_SHELL_MAX_ENV_ENTRIES = 1024;

  SANDBOX_SHELL_EXIT_OK = 0;
  SANDBOX_SHELL_EXIT_FAILURE = 1;
  SANDBOX_SHELL_EXIT_USAGE = 2;
  SANDBOX_SHELL_EXIT_UNKNOWN_COMMAND = 127;

type
  ESandboxShellLimitError = class(Exception);
  { too little of the native stack is left for the command }
  ESandboxShellStackLow = class(Exception);

  TSandboxShellEnvironment = TOrderedStringMap<string>;
  TSandboxShellBoolArray = array of Boolean;

  TExecResult = record
    ExitCode: Integer;
    Output: string;
    ErrorOutput: string;
  end;

  TSandboxShellCommandContext = record
    WorkingDirectory: string;
    Stdin: string;
    HasStdin: Boolean;
    Environment: TStringArray;
  end;

  TSandboxShellCommandHandler = function(const ACommand: string;
    const AArgs: TStringArray; var AResult: TExecResult): Boolean of object;

  TSandboxShellExecHandler = function(const ACommand: string;
    const AArgs: TStringArray; const AContext: TSandboxShellCommandContext;
    var AResult: TExecResult): Boolean of object;

  TSandboxShellWorkHook = procedure of object;

  TSandboxShellMemoryHook = procedure(const ABytes: Int64;
    const AReserve: Boolean) of object;

  TSandboxShellRegexMatchResult = record
    Matched: Boolean;
    StartIndex: Integer;
    MatchLength: Integer;
    Groups: TStringArray;
  end;

  TSandboxShellRegexCompile = function(const APattern: string;
    const ALiteral, AIgnoreCase: Boolean; out AHandle: Pointer;
    out AError: string): Boolean of object;

  TSandboxShellRegexMatch = function(const AHandle: Pointer;
    const AText: string; const AStartIndex: Integer;
    out AMatch: TSandboxShellRegexMatchResult): Boolean of object;

  TSandboxShellRegexFree = procedure(const AHandle: Pointer) of object;

  TSandboxShellExecOptions = record
    HasCwd: Boolean;
    Cwd: string;
    HasEnv: Boolean;
    Environment: TStringArray;
    MaxOutputBytes: Int64;
    HasStdin: Boolean;
    Stdin: string;
  end;

  { Growable UTF-16 output buffer with O(n) appends, hard output cap, host
    memory reservation accounting, and periodic work polling. Always call
    Release in a finally block. }
  TSandboxShellBuffer = record
  private
    FData: UnicodeString;
    FLength: Integer;
    FCapacity: Integer;
    FReservedBytes: Int64;
    FMaxBytes: Int64;
    FOnMemory: TSandboxShellMemoryHook;
    FOnWork: TSandboxShellWorkHook;
    FPollCounter: Integer;
    procedure GrowTo(const AMinimumLength: Integer);
  public
    procedure Init(const AMaxBytes: Int64;
      const AOnMemory: TSandboxShellMemoryHook;
      const AOnWork: TSandboxShellWorkHook);
    procedure Release;
    procedure Clear;
    procedure Append(const AText: string);
    procedure AppendChar(const AChar: Char);
    procedure AppendLine(const ALine: string);
    function ToString: string;
    property Length: Integer read FLength;
    property ReservedBytes: Int64 read FReservedBytes;
  end;

  TSandboxShell = class
  private
    FFs: TSandboxVirtualFileSystem;
    FOwnsFs: Boolean;
    FCwd: string;
    FOldCwd: string;
    FEnv: TSandboxShellEnvironment;
    FEnvBytes: Int64;
    FLastExitCode: Integer;
    FMaxOutputBytes: Int64;
    FActiveMaxOutputBytes: Int64;
    FCommandHandler: TSandboxShellCommandHandler;
    FExecHandler: TSandboxShellExecHandler;
    FOnWork: TSandboxShellWorkHook;
    FOnMemory: TSandboxShellMemoryHook;
    FOnRegexCompile: TSandboxShellRegexCompile;
    FOnRegexMatch: TSandboxShellRegexMatch;
    FOnRegexFree: TSandboxShellRegexFree;

    procedure SetOnMemory(const AValue: TSandboxShellMemoryHook);
    function CloneEnvironment(const ASource: TSandboxShellEnvironment;
      out AClonedBytes: Int64): TSandboxShellEnvironment;
    procedure RestoreEnvironment(var ASaved: TSandboxShellEnvironment;
      var ASavedBytes: Int64);
    function ExportEnvironmentPairs: TStringArray;
    procedure ApplyEnvironmentPairs(const APairs: TStringArray);
    function LookupVariable(const AName: string): string;
    function ExpandWordText(const ARaw: string; const AInDoubleQuote: Boolean;
      out AError: string): string;
    function ExpandGlobWord(const APattern: string;
      const AGlobMask: TSandboxShellBoolArray;
      out AMatches: TStringArray; out AError: string): Boolean;
    function FormatEntry(const AStat: TSandboxFsStat;
      const ALong: Boolean): string;
    procedure AppendTree(var AOutput: TSandboxShellBuffer;
      const APath, APrefix: string; const AShowHidden: Boolean;
      const ADepth, AMaxDepth: Integer);
    procedure ListDirectory(var AOutput, AError: TSandboxShellBuffer;
      const APath: string; const ALong, AShowAll, AShowAlmostAll,
      ARecursive, APrintHeader: Boolean; var AFirstBlock: Boolean;
      const ADepth: Integer; var AExitCode: Integer);
    function ExecuteSimpleCommand(const ACommand: string;
      const AArgs: TStringArray; const AStdin: string;
      const AHasStdin: Boolean; var AOutput, AError: TSandboxShellBuffer;
      out AExitCode: Integer): Boolean;

    procedure CmdPwd(const AArgs: TStringArray;
      var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
    { Whether APath is a directory. When it is not, AReason says why. }
    function IsWorkingDirectory(const APath: string;
      out AReason: string): Boolean;
    procedure CmdCd(const AArgs: TStringArray;
      var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
    procedure CmdLs(const AArgs: TStringArray;
      var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
    procedure CmdMkdir(const AArgs: TStringArray;
      var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
    procedure CmdTouch(const AArgs: TStringArray;
      var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
    procedure CmdCat(const AArgs: TStringArray; const AStdin: string;
      const AHasStdin: Boolean; var AOutput, AError: TSandboxShellBuffer;
      var AExitCode: Integer);
    procedure CmdEcho(const AArgs: TStringArray;
      var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
    procedure CmdPrintf(const AArgs: TStringArray;
      var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
    procedure CmdRm(const AArgs: TStringArray;
      var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
    { Refuses to copy or move a file or directory onto itself. }
    procedure EnsureOtherFile(const ASource, ATarget: string);
    { Copies ASource to ATarget. A directory that is there already gets what
      ASource holds, as with cp -r. What cannot be copied costs only itself: an
      error line, and the rest goes on. }
    procedure CopyOnto(const ASource, ATarget: string;
      const ARecursive: Boolean; var AError: TSandboxShellBuffer;
      var AExitCode: Integer);
    procedure CmdCp(const AArgs: TStringArray;
      var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
    procedure CmdMv(const AArgs: TStringArray;
      var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
    procedure CmdStat(const AArgs: TStringArray;
      var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
    procedure CmdTree(const AArgs: TStringArray;
      var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
    procedure CmdDf(const AArgs: TStringArray;
      var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
    procedure CmdHelp(const AArgs: TStringArray;
      var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
    procedure CmdExport(const AArgs: TStringArray;
      var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
    procedure CmdUnset(const AArgs: TStringArray;
      var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
    procedure CmdEnv(const AArgs: TStringArray;
      var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
    procedure CmdBasename(const AArgs: TStringArray;
      var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
    procedure CmdDirname(const AArgs: TStringArray;
      var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
    procedure CmdTee(const AArgs: TStringArray; const AStdin: string;
      const AHasStdin: Boolean; var AOutput, AError: TSandboxShellBuffer;
      var AExitCode: Integer);
    procedure CmdTest(const ACommand: string; const AArgs: TStringArray;
      var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
  public
    constructor Create(const AFs: TSandboxVirtualFileSystem;
      const AOwnsFs: Boolean = False);
    destructor Destroy; override;

    function Exec(const ACommandLine: string): TExecResult; overload;
    function Exec(const ACommandLine: string;
      const AOptions: TSandboxShellExecOptions): TExecResult; overload;

    { Helpers exposed for companion filter builtins (Goccia.SandboxShellFilters). }
    procedure PollWork;
    procedure ChargeMemory(const ABytes: Int64; const AReserve: Boolean);
    procedure InitBuffer(out ABuffer: TSandboxShellBuffer);
    procedure WriteErrLine(var AError: TSandboxShellBuffer;
      const ACommand, AMessage: string);
    procedure WriteUsageError(var AError: TSandboxShellBuffer;
      var AExitCode: Integer; const ACommand, AMessage: string);
    function SplitFlags(const ACommand: string; const AArgs: TStringArray;
      const AAllowedFlags: string; out AFlags: string;
      out APositional: TStringArray; var AError: TSandboxShellBuffer;
      var AExitCode: Integer): Boolean;
    function ReadFileTextBounded(const APath: string;
      out AText: string; out AIsBinary: Boolean;
      out AReservedBytes: Int64): Boolean;
    function CompileRegex(const APattern: string;
      const ALiteral, AIgnoreCase: Boolean; out AHandle: Pointer;
      out AIsHostHandle: Boolean; out AError: string): Boolean;
    function MatchRegex(const AHandle: Pointer; const AIsHostHandle: Boolean;
      const AText: string; const AStartIndex: Integer;
      out AMatch: TSandboxShellRegexMatchResult): Boolean;
    procedure FreeRegex(const AHandle: Pointer; const AIsHostHandle: Boolean);
    procedure InvokeSubcommand(const ACommand: string;
      const AArgs: TStringArray; const AStdin: string;
      const AHasStdin: Boolean; var AOutput, AError: TSandboxShellBuffer;
      var AExitCode: Integer);

    function GetEnvironmentVariable(const AName: string;
      out AValue: string): Boolean;
    procedure SetEnvironmentVariable(const AName, AValue: string);
    procedure UnsetEnvironmentVariable(const AName: string);

    property Fs: TSandboxVirtualFileSystem read FFs;
    { Where a relative path starts: `/`, or where the last `cd` led. A path
      set here is absolute and names a directory. }
    property WorkingDirectory: string read FCwd write FCwd;
    property LastExitCode: Integer read FLastExitCode;
    property MaxOutputBytes: Int64 read FMaxOutputBytes write FMaxOutputBytes;
    property ActiveMaxOutputBytes: Int64 read FActiveMaxOutputBytes;
    property EnvironmentReservedBytes: Int64 read FEnvBytes;
    property CommandHandler: TSandboxShellCommandHandler
      read FCommandHandler write FCommandHandler;
    property ExecHandler: TSandboxShellExecHandler
      read FExecHandler write FExecHandler;
    property OnWork: TSandboxShellWorkHook read FOnWork write FOnWork;
    property OnMemory: TSandboxShellMemoryHook read FOnMemory write SetOnMemory;
    property OnRegexCompile: TSandboxShellRegexCompile
      read FOnRegexCompile write FOnRegexCompile;
    property OnRegexMatch: TSandboxShellRegexMatch
      read FOnRegexMatch write FOnRegexMatch;
    property OnRegexFree: TSandboxShellRegexFree
      read FOnRegexFree write FOnRegexFree;
  end;

function DefaultSandboxShellExecOptions: TSandboxShellExecOptions;
function IsValidShellVariableName(const AName: string): Boolean;

implementation

uses
  Goccia.NativeStackBounds,
  Goccia.SandboxShellFilters,
  Goccia.TextSemantics;

const
  BUFFER_INITIAL_CAPACITY = 128;
  BUFFER_POLL_STRIDE = 4096;
  BYTES_PER_CHAR = SizeOf(WideChar);
  DEV_NULL_PATH = '/dev/null';
  CONTROL_FLOW_KEYWORDS: array[0..10] of string = (
    'if', 'then', 'elif', 'else', 'fi',
    'for', 'while', 'until', 'case', 'function', 'eval'
  );

type
  { Fallback matcher used when no host OnRegex* hook is installed. }
  TFallbackRegex = class
  public
    Pattern: string;
    Literal: Boolean;
    IgnoreCase: Boolean;
    AnchorStart: Boolean;
    AnchorEnd: Boolean;
    CorePattern: string;
    FoldedCore: string;
  end;

  TShellTokenKind = (
    stkWord,
    stkPipe,
    stkAndIf,
    stkOrIf,
    stkSemi,
    stkNewline,
    stkRedirIn,
    stkRedirOut,
    stkRedirAppend,
    stkRedirErrOut,
    stkRedirErrAppend,
    stkRedirErrToOut,
    stkRedirOutToErr
  );

  TShellWordPart = record
    Text: string;
    SingleQuoted: Boolean;
    DoubleQuoted: Boolean;
    Escaped: Boolean;
  end;

  TShellWordPartArray = array of TShellWordPart;

  TShellToken = record
    Kind: TShellTokenKind;
    Parts: TShellWordPartArray;
  end;

  TShellTokenArray = array of TShellToken;

  TShellRedirKind = (
    srkIn,
    srkOut,
    srkAppend,
    srkErrOut,
    srkErrAppend,
    srkErrToOut,
    srkOutToErr
  );

  TShellRedirection = record
    Kind: TShellRedirKind;
    Target: string;
  end;

  TShellRedirectionArray = array of TShellRedirection;

  TShellAssignment = record
    Name: string;
    Value: string;
  end;

  TShellAssignmentArray = array of TShellAssignment;

  TShellSimpleCommand = record
    Assignments: TShellAssignmentArray;
    Words: TStringArray;
    Redirections: TShellRedirectionArray;
  end;

  TShellPipeline = record
    Stages: array of TShellSimpleCommand;
  end;

  TShellChainOp = (
    scoAlways,
    scoAnd,
    scoOr
  );

  TShellChainEntry = record
    ChainOp: TShellChainOp;
    Pipeline: TShellPipeline;
  end;

  TShellChainEntryArray = array of TShellChainEntry;

function DefaultSandboxShellExecOptions: TSandboxShellExecOptions;
begin
  Result := Default(TSandboxShellExecOptions);
end;

function IsAsciiAlpha(const AChar: Char): Boolean;
begin
  Result := ((AChar >= 'a') and (AChar <= 'z')) or
    ((AChar >= 'A') and (AChar <= 'Z'));
end;

function IsAsciiDigit(const AChar: Char): Boolean;
begin
  Result := (AChar >= '0') and (AChar <= '9');
end;

function IsShellNameStart(const AChar: Char): Boolean;
begin
  Result := IsAsciiAlpha(AChar) or (AChar = '_');
end;

function IsShellNameChar(const AChar: Char): Boolean;
begin
  Result := IsAsciiAlpha(AChar) or IsAsciiDigit(AChar) or (AChar = '_');
end;

function IsValidShellVariableName(const AName: string): Boolean;
var
  Index: Integer;
begin
  if Length(AName) = 0 then
    Exit(False);
  if not IsShellNameStart(AName[1]) then
    Exit(False);
  for Index := 2 to Length(AName) do
    if not IsShellNameChar(AName[Index]) then
      Exit(False);
  Result := True;
end;

function IsControlFlowKeyword(const AWord: string): Boolean;
var
  Index: Integer;
begin
  for Index := Low(CONTROL_FLOW_KEYWORDS) to High(CONTROL_FLOW_KEYWORDS) do
    if AWord = CONTROL_FLOW_KEYWORDS[Index] then
      Exit(True);
  Result := False;
end;

function AsciiLowerChar(const AChar: Char): Char;
begin
  if (AChar >= 'A') and (AChar <= 'Z') then
    Result := Char(Ord(AChar) + 32)
  else
    Result := AChar;
end;

function AsciiLowerString(const AText: string): string;
var
  Index: Integer;
begin
  SetLength(Result, Length(AText));
  for Index := 1 to Length(AText) do
    Result[Index] := AsciiLowerChar(AText[Index]);
end;

function HasUnquotedGlobChar(const AText: string): Boolean;
var
  Index: Integer;
begin
  for Index := 1 to Length(AText) do
    case AText[Index] of
      '*', '?', '[':
        Exit(True);
    end;
  Result := False;
end;

function TryParseInt64Strict(const AText: string; out AValue: Int64): Boolean;
var
  Trimmed: string;
begin
  Trimmed := Trim(AText);
  Result := (Trimmed <> '') and TryStrToInt64(Trimmed, AValue);
end;

function SplitAssignmentWord(const AWord: string;
  out AName, AValue: string): Boolean;
var
  EqPos: Integer;
begin
  EqPos := Pos('=', AWord);
  if EqPos <= 1 then
    Exit(False);
  AName := Copy(AWord, 1, EqPos - 1);
  if not IsValidShellVariableName(AName) then
    Exit(False);
  AValue := Copy(AWord, EqPos + 1, MaxInt);
  Result := True;
end;

{ TSandboxShellBuffer }

procedure TSandboxShellBuffer.Init(const AMaxBytes: Int64;
  const AOnMemory: TSandboxShellMemoryHook;
  const AOnWork: TSandboxShellWorkHook);
begin
  FData := '';
  FLength := 0;
  FCapacity := 0;
  FReservedBytes := 0;
  if AMaxBytes > 0 then
    FMaxBytes := AMaxBytes
  else
    FMaxBytes := DEFAULT_SANDBOX_SHELL_MAX_OUTPUT_BYTES;
  FOnMemory := AOnMemory;
  FOnWork := AOnWork;
  FPollCounter := 0;
end;

procedure TSandboxShellBuffer.Release;
var
  HeldBytes: Int64;
begin
  HeldBytes := FReservedBytes;
  FReservedBytes := 0;
  FLength := 0;
  FCapacity := 0;
  FData := '';
  if (HeldBytes > 0) and Assigned(FOnMemory) then
    FOnMemory(HeldBytes, False);
end;

procedure TSandboxShellBuffer.Clear;
begin
  FLength := 0;
end;

procedure TSandboxShellBuffer.GrowTo(const AMinimumLength: Integer);
var
  MaxChars: Int64;
  NewCap: Int64;
  NewBytes: Int64;
  Delta: Int64;
begin
  if AMinimumLength <= FCapacity then
    Exit;
  MaxChars := FMaxBytes div BYTES_PER_CHAR;
  if Int64(AMinimumLength) > MaxChars then
    raise ESandboxShellLimitError.Create('shell output limit exceeded');
  if FCapacity <= 0 then
    NewCap := BUFFER_INITIAL_CAPACITY
  else
    NewCap := Int64(FCapacity) * 2;
  while NewCap < AMinimumLength do
    NewCap := NewCap * 2;
  if NewCap > MaxChars then
    NewCap := MaxChars;
  NewBytes := NewCap * BYTES_PER_CHAR;
  Delta := NewBytes - FReservedBytes;
  if (Delta > 0) and Assigned(FOnMemory) then
    FOnMemory(Delta, True);
  FReservedBytes := NewBytes;
  try
    SetLength(FData, Integer(NewCap));
    FCapacity := Integer(NewCap);
  except
    if (Delta > 0) and Assigned(FOnMemory) then
    begin
      FReservedBytes := FReservedBytes - Delta;
      FOnMemory(Delta, False);
    end;
    raise;
  end;
end;

procedure TSandboxShellBuffer.Append(const AText: string);
var
  TextLen: Integer;
begin
  TextLen := System.Length(AText);
  if TextLen = 0 then
    Exit;
  if Assigned(FOnWork) then
  begin
    Inc(FPollCounter, TextLen);
    if FPollCounter >= BUFFER_POLL_STRIDE then
    begin
      FPollCounter := 0;
      FOnWork;
    end;
  end;
  if Int64(FLength) + Int64(TextLen) > High(Integer) then
    raise ESandboxShellLimitError.Create('shell output limit exceeded');
  if FLength + TextLen > FCapacity then
    GrowTo(FLength + TextLen);
  Move(AText[1], FData[FLength + 1], TextLen * BYTES_PER_CHAR);
  Inc(FLength, TextLen);
end;

procedure TSandboxShellBuffer.AppendChar(const AChar: Char);
begin
  if Assigned(FOnWork) then
  begin
    Inc(FPollCounter);
    if FPollCounter >= BUFFER_POLL_STRIDE then
    begin
      FPollCounter := 0;
      FOnWork;
    end;
  end;
  if FLength >= High(Integer) then
    raise ESandboxShellLimitError.Create('shell output limit exceeded');
  if FLength + 1 > FCapacity then
    GrowTo(FLength + 1);
  Inc(FLength);
  FData[FLength] := AChar;
end;

procedure TSandboxShellBuffer.AppendLine(const ALine: string);
begin
  Append(ALine);
  AppendChar(#10);
end;

function TSandboxShellBuffer.ToString: string;
begin
  if FLength <= 0 then
    Exit('');
  Result := Copy(FData, 1, FLength);
end;

{ Lexer }

procedure AppendPart(var AParts: TShellWordPartArray; const AText: string;
  const ASingleQuoted, ADoubleQuoted, AEscaped: Boolean);
var
  Count: Integer;
begin
  Count := Length(AParts);
  SetLength(AParts, Count + 1);
  AParts[Count].Text := AText;
  AParts[Count].SingleQuoted := ASingleQuoted;
  AParts[Count].DoubleQuoted := ADoubleQuoted;
  AParts[Count].Escaped := AEscaped;
end;

function LexShellCommandLine(const ALine: string;
  const AOnWork: TSandboxShellWorkHook; out ATokens: TShellTokenArray;
  out AError: string): Boolean;
var
  Index: Integer;
  LineLen: Integer;
  TokenCount: Integer;
  CurrentParts: TShellWordPartArray;
  HasWord: Boolean;
  Ch: Char;
  Segment: TSandboxShellBuffer;

  procedure PushToken(const AKind: TShellTokenKind);
  begin
    if TokenCount >= DEFAULT_SANDBOX_SHELL_MAX_TOKENS then
      raise ESandboxShellLimitError.Create('shell token limit exceeded');
    if TokenCount >= Length(ATokens) then
      SetLength(ATokens, TokenCount * 2 + 16);
    ATokens[TokenCount].Kind := AKind;
    ATokens[TokenCount].Parts := nil;
    Inc(TokenCount);
  end;

  procedure FlushWord;
  begin
    if not HasWord then
      Exit;
    if TokenCount >= DEFAULT_SANDBOX_SHELL_MAX_TOKENS then
      raise ESandboxShellLimitError.Create('shell token limit exceeded');
    if TokenCount >= Length(ATokens) then
      SetLength(ATokens, TokenCount * 2 + 16);
    ATokens[TokenCount].Kind := stkWord;
    ATokens[TokenCount].Parts := CurrentParts;
    Inc(TokenCount);
    CurrentParts := nil;
    HasWord := False;
  end;

  procedure FlushUnquotedSegment;
  begin
    if Segment.Length > 0 then
    begin
      AppendPart(CurrentParts, Segment.ToString, False, False, False);
      Segment.Clear;
    end;
  end;

begin
  ATokens := nil;
  AError := '';
  TokenCount := 0;
  CurrentParts := nil;
  HasWord := False;
  LineLen := Length(ALine);
  if LineLen > DEFAULT_SANDBOX_SHELL_MAX_COMMAND_LENGTH then
    raise ESandboxShellLimitError.Create('shell command line limit exceeded');

  Segment.Init(DEFAULT_SANDBOX_SHELL_MAX_COMMAND_LENGTH * BYTES_PER_CHAR,
    nil, AOnWork);
  try
    Index := 1;
    while Index <= LineLen do
    begin
      if Assigned(AOnWork) and ((Index and 255) = 0) then
        AOnWork;
      Ch := ALine[Index];
      case Ch of
        ' ', #9, #13:
          begin
            FlushUnquotedSegment;
            FlushWord;
            Inc(Index);
          end;
        #10:
          begin
            FlushUnquotedSegment;
            FlushWord;
            PushToken(stkNewline);
            Inc(Index);
          end;
        '#':
          begin
            if not HasWord then
            begin
              while (Index <= LineLen) and (ALine[Index] <> #10) do
                Inc(Index);
            end
            else
            begin
              Segment.AppendChar(Ch);
              Inc(Index);
            end;
          end;
        ';':
          begin
            FlushUnquotedSegment;
            FlushWord;
            if (Index < LineLen) and (ALine[Index + 1] = ';') then
            begin
              AError := 'unsupported shell syntax: ;;';
              Exit(False);
            end;
            PushToken(stkSemi);
            Inc(Index);
          end;
        '|':
          begin
            FlushUnquotedSegment;
            FlushWord;
            if (Index < LineLen) and (ALine[Index + 1] = '|') then
            begin
              PushToken(stkOrIf);
              Inc(Index, 2);
            end
            else
            begin
              PushToken(stkPipe);
              Inc(Index);
            end;
          end;
        '&':
          begin
            FlushUnquotedSegment;
            FlushWord;
            if (Index < LineLen) and (ALine[Index + 1] = '&') then
            begin
              PushToken(stkAndIf);
              Inc(Index, 2);
            end
            else
            begin
              AError := 'unsupported shell syntax: background jobs (&)';
              Exit(False);
            end;
          end;
        '(', ')':
          begin
            AError := 'unsupported shell syntax: subshells and grouping (...)';
            Exit(False);
          end;
        '`':
          begin
            AError := 'unsupported shell syntax: command substitution (`...`)';
            Exit(False);
          end;
        '<':
          begin
            if (Index < LineLen) and (ALine[Index + 1] = '(') then
            begin
              AError := 'unsupported shell syntax: process substitution (<(...))';
              Exit(False);
            end;
            if (Index < LineLen) and (ALine[Index + 1] = '<') then
            begin
              AError := 'unsupported shell syntax: heredoc (<<)';
              Exit(False);
            end;
            FlushUnquotedSegment;
            FlushWord;
            PushToken(stkRedirIn);
            Inc(Index);
          end;
        '>':
          begin
            if (Index < LineLen) and (ALine[Index + 1] = '(') then
            begin
              AError := 'unsupported shell syntax: process substitution (>(...))';
              Exit(False);
            end;
            FlushUnquotedSegment;
            FlushWord;
            if (Index + 2 <= LineLen) and (ALine[Index + 1] = '&') and
              (ALine[Index + 2] = '2') then
            begin
              PushToken(stkRedirOutToErr);
              Inc(Index, 3);
            end
            else if (Index < LineLen) and (ALine[Index + 1] = '>') then
            begin
              PushToken(stkRedirAppend);
              Inc(Index, 2);
            end
            else
            begin
              PushToken(stkRedirOut);
              Inc(Index);
            end;
          end;
        '1':
          begin
            if (not HasWord) and (Index < LineLen) and (ALine[Index + 1] = '>') then
            begin
              if (Index + 3 <= LineLen) and (ALine[Index + 2] = '&') and
                (ALine[Index + 3] = '2') then
              begin
                PushToken(stkRedirOutToErr);
                Inc(Index, 4);
              end
              else if (Index + 2 <= LineLen) and (ALine[Index + 2] = '>') then
              begin
                PushToken(stkRedirAppend);
                Inc(Index, 3);
              end
              else
              begin
                PushToken(stkRedirOut);
                Inc(Index, 2);
              end;
            end
            else
            begin
              HasWord := True;
              Segment.AppendChar(Ch);
              Inc(Index);
            end;
          end;
        '2':
          begin
            if (not HasWord) and (Index < LineLen) and (ALine[Index + 1] = '>') then
            begin
              if (Index + 3 <= LineLen) and (ALine[Index + 2] = '&') and
                (ALine[Index + 3] = '1') then
              begin
                PushToken(stkRedirErrToOut);
                Inc(Index, 4);
              end
              else if (Index + 2 <= LineLen) and (ALine[Index + 2] = '>') then
              begin
                PushToken(stkRedirErrAppend);
                Inc(Index, 3);
              end
              else
              begin
                PushToken(stkRedirErrOut);
                Inc(Index, 2);
              end;
            end
            else
            begin
              HasWord := True;
              Segment.AppendChar(Ch);
              Inc(Index);
            end;
          end;
        '$':
          begin
            if (Index < LineLen) and (ALine[Index + 1] = '(') then
            begin
              AError := 'unsupported shell syntax: command substitution ($(...))';
              Exit(False);
            end;
            HasWord := True;
            Segment.AppendChar(Ch);
            Inc(Index);
          end;
        '''':
          begin
            FlushUnquotedSegment;
            HasWord := True;
            Inc(Index);
            while (Index <= LineLen) and (ALine[Index] <> '''') do
            begin
              Segment.AppendChar(ALine[Index]);
              Inc(Index);
            end;
            if Index > LineLen then
            begin
              AError := 'unterminated single quote';
              Exit(False);
            end;
            AppendPart(CurrentParts, Segment.ToString, True, False, False);
            Segment.Clear;
            Inc(Index);
          end;
        '"':
          begin
            FlushUnquotedSegment;
            HasWord := True;
            Inc(Index);
            while (Index <= LineLen) and (ALine[Index] <> '"') do
            begin
              if (ALine[Index] = '\') and (Index < LineLen) then
              begin
                { Preserve double-quote escape sequences verbatim so
                  ExpandWordText decodes them in a single pass. }
                Segment.AppendChar('\');
                Segment.AppendChar(ALine[Index + 1]);
                Inc(Index, 2);
              end
              else if (ALine[Index] = '$') and (Index < LineLen) and
                (ALine[Index + 1] = '(') then
              begin
                AError := 'unsupported shell syntax: command substitution ($(...))';
                Exit(False);
              end
              else if ALine[Index] = '`' then
              begin
                AError := 'unsupported shell syntax: command substitution (`...`)';
                Exit(False);
              end
              else
              begin
                Segment.AppendChar(ALine[Index]);
                Inc(Index);
              end;
            end;
            if Index > LineLen then
            begin
              AError := 'unterminated double quote';
              Exit(False);
            end;
            AppendPart(CurrentParts, Segment.ToString, False, True, False);
            Segment.Clear;
            Inc(Index);
          end;
        '\':
          begin
            if Index = LineLen then
            begin
              AError := 'trailing backslash';
              Exit(False);
            end;
            if ALine[Index + 1] = #10 then
            begin
              Inc(Index, 2);
            end
            else
            begin
              FlushUnquotedSegment;
              HasWord := True;
              AppendPart(CurrentParts, ALine[Index + 1], False, False, True);
              Inc(Index, 2);
            end;
          end;
      else
        HasWord := True;
        Segment.AppendChar(Ch);
        Inc(Index);
      end;
    end;
    FlushUnquotedSegment;
    FlushWord;
    SetLength(ATokens, TokenCount);
    Result := True;
  finally
    Segment.Release;
  end;
end;

{ TSandboxShell }

constructor TSandboxShell.Create(const AFs: TSandboxVirtualFileSystem;
  const AOwnsFs: Boolean);
begin
  inherited Create;
  FFs := AFs;
  FOwnsFs := AOwnsFs;
  FCwd := '/';
  FOldCwd := '/';
  FEnv := TSandboxShellEnvironment.Create;
  FEnvBytes := 0;
  FLastExitCode := SANDBOX_SHELL_EXIT_OK;
  FMaxOutputBytes := DEFAULT_SANDBOX_SHELL_MAX_OUTPUT_BYTES;
  FActiveMaxOutputBytes := DEFAULT_SANDBOX_SHELL_MAX_OUTPUT_BYTES;
end;

destructor TSandboxShell.Destroy;
begin
  FEnv.Free;
  FEnv := nil;
  if FEnvBytes > 0 then
  begin
    ChargeMemory(FEnvBytes, False);
    FEnvBytes := 0;
  end;
  if FOwnsFs then
    FFs.Free;
  inherited Destroy;
end;

procedure TSandboxShell.SetOnMemory(const AValue: TSandboxShellMemoryHook);
var
  OldHook: TSandboxShellMemoryHook;
begin
  if (FEnvBytes > 0) and Assigned(FOnMemory) then
    FOnMemory(FEnvBytes, False);
  OldHook := FOnMemory;
  FOnMemory := AValue;
  if (FEnvBytes > 0) and Assigned(FOnMemory) then
  begin
    try
      FOnMemory(FEnvBytes, True);
    except
      FOnMemory := OldHook;
      if Assigned(FOnMemory) then
        FOnMemory(FEnvBytes, True);
      raise;
    end;
  end;
end;

{ Raises before the native stack runs out. A command may use what the engine
  keeps for the deepest call of a script, since only `goccia` runs one and has
  a check of its own, but a small stack does not hold every walk and every
  nested expression from there. }
procedure CheckStack;
begin
  if NativeStackPosition < NativeStackWalkLimit then
    raise ESandboxShellStackLow.Create('Maximum call stack size exceeded');
end;

{ Every command calls it, and so does each step of one that calls itself. }
procedure TSandboxShell.PollWork;
begin
  CheckStack;
  if Assigned(FOnWork) then
    FOnWork;
end;

procedure TSandboxShell.ChargeMemory(const ABytes: Int64;
  const AReserve: Boolean);
begin
  if (ABytes > 0) and Assigned(FOnMemory) then
    FOnMemory(ABytes, AReserve);
end;

procedure TSandboxShell.InitBuffer(out ABuffer: TSandboxShellBuffer);
begin
  ABuffer.Init(FActiveMaxOutputBytes, FOnMemory, FOnWork);
end;

procedure TSandboxShell.WriteErrLine(var AError: TSandboxShellBuffer;
  const ACommand, AMessage: string);
begin
  AError.Append(ACommand);
  AError.Append(': ');
  AError.Append(AMessage);
  AError.AppendChar(#10);
end;

procedure TSandboxShell.WriteUsageError(var AError: TSandboxShellBuffer;
  var AExitCode: Integer; const ACommand, AMessage: string);
begin
  WriteErrLine(AError, ACommand, AMessage);
  AExitCode := SANDBOX_SHELL_EXIT_USAGE;
end;

function TSandboxShell.CloneEnvironment(
  const ASource: TSandboxShellEnvironment;
  out AClonedBytes: Int64): TSandboxShellEnvironment;
var
  Pair: TSandboxShellEnvironment.TKeyValuePair;
  EntryBytes: Int64;
begin
  AClonedBytes := 0;
  Result := TSandboxShellEnvironment.Create;
  try
    for Pair in ASource do
    begin
      PollWork;
      EntryBytes := (Int64(Length(Pair.Key)) + Int64(Length(Pair.Value))) *
        BYTES_PER_CHAR;
      ChargeMemory(EntryBytes, True);
      Inc(AClonedBytes, EntryBytes);
      Result.AddOrSetValue(Pair.Key, Pair.Value);
    end;
  except
    Result.Free;
    if AClonedBytes > 0 then
    begin
      ChargeMemory(AClonedBytes, False);
      AClonedBytes := 0;
    end;
    raise;
  end;
end;

procedure TSandboxShell.RestoreEnvironment(var ASaved: TSandboxShellEnvironment;
  var ASavedBytes: Int64);
var
  ReleasedBytes: Int64;
begin
  if not Assigned(ASaved) then
    Exit;
  ReleasedBytes := FEnvBytes;
  FEnv.Free;
  FEnv := ASaved;
  FEnvBytes := ASavedBytes;
  ASaved := nil;
  ASavedBytes := 0;
  if ReleasedBytes > 0 then
    ChargeMemory(ReleasedBytes, False);
end;

function TSandboxShell.ExportEnvironmentPairs: TStringArray;
var
  Pair: TSandboxShellEnvironment.TKeyValuePair;
  Count: Integer;
begin
  Result := nil;
  SetLength(Result, FEnv.Count * 2);
  Count := 0;
  for Pair in FEnv do
  begin
    PollWork;
    Result[Count] := Pair.Key;
    Result[Count + 1] := Pair.Value;
    Inc(Count, 2);
  end;
  SetLength(Result, Count);
end;

procedure TSandboxShell.ApplyEnvironmentPairs(const APairs: TStringArray);
var
  Index: Integer;
  KeyName: string;
begin
  Index := 0;
  while Index + 1 <= High(APairs) do
  begin
    PollWork;
    KeyName := APairs[Index];
    if IsValidShellVariableName(KeyName) then
      SetEnvironmentVariable(KeyName, APairs[Index + 1]);
    Inc(Index, 2);
  end;
end;

function TSandboxShell.GetEnvironmentVariable(const AName: string;
  out AValue: string): Boolean;
begin
  Result := FEnv.TryGetValue(AName, AValue);
end;

procedure TSandboxShell.SetEnvironmentVariable(const AName, AValue: string);
var
  Existing: string;
  HasExisting: Boolean;
  OldBytes, NewBytes, Delta: Int64;
begin
  HasExisting := FEnv.TryGetValue(AName, Existing);
  if (not HasExisting) and
     (FEnv.Count >= DEFAULT_SANDBOX_SHELL_MAX_ENV_ENTRIES) then
    raise ESandboxShellLimitError.Create('shell environment variable limit exceeded');
  NewBytes := (Int64(Length(AName)) + Int64(Length(AValue))) * BYTES_PER_CHAR;
  if HasExisting then
    OldBytes := (Int64(Length(AName)) + Int64(Length(Existing))) * BYTES_PER_CHAR
  else
    OldBytes := 0;
  Delta := NewBytes - OldBytes;
  if FEnvBytes + Delta > FActiveMaxOutputBytes then
    raise ESandboxShellLimitError.Create('shell environment size limit exceeded');
  if Delta > 0 then
  begin
    ChargeMemory(Delta, True);
    Inc(FEnvBytes, Delta);
  end;
  FEnv.AddOrSetValue(AName, AValue);
  if Delta < 0 then
  begin
    Inc(FEnvBytes, Delta);
    ChargeMemory(-Delta, False);
  end;
end;

procedure TSandboxShell.UnsetEnvironmentVariable(const AName: string);
var
  Existing: string;
  OldBytes: Int64;
begin
  if FEnv.TryGetValue(AName, Existing) then
  begin
    OldBytes := (Int64(Length(AName)) + Int64(Length(Existing))) * BYTES_PER_CHAR;
    FEnv.Remove(AName);
    Dec(FEnvBytes, OldBytes);
    ChargeMemory(OldBytes, False);
  end;
end;

function TSandboxShell.LookupVariable(const AName: string): string;
begin
  if AName = '?' then
    Exit(IntegerToString(FLastExitCode));
  if FEnv.TryGetValue(AName, Result) then
    Exit;
  if AName = 'PWD' then
    Exit(FCwd);
  if AName = 'OLDPWD' then
    Exit(FOldCwd);
  Result := '';
end;

function TSandboxShell.ExpandWordText(const ARaw: string;
  const AInDoubleQuote: Boolean; out AError: string): string;
var
  Buf: TSandboxShellBuffer;
  Index, RawLen, NameStart, ClosePos: Integer;
  VarName, DefaultVal, Resolved: string;
  HasVar, ColonDash, PlainDash: Boolean;
begin
  AError := '';
  RawLen := Length(ARaw);
  if (Pos('$', ARaw) = 0) and (not AInDoubleQuote or (Pos('\', ARaw) = 0)) then
    Exit(ARaw);

  InitBuffer(Buf);
  try
    Index := 1;
    while Index <= RawLen do
    begin
      PollWork;
      if AInDoubleQuote and (ARaw[Index] = '\') and (Index < RawLen) then
      begin
        case ARaw[Index + 1] of
          '"', '\', '$', '`':
            begin
              Buf.AppendChar(ARaw[Index + 1]);
              Inc(Index, 2);
              Continue;
            end;
          #10:
            begin
              Inc(Index, 2);
              Continue;
            end;
        end;
      end;
      if ARaw[Index] = '$' then
      begin
        if Index = RawLen then
        begin
          Buf.AppendChar('$');
          Inc(Index);
          Continue;
        end;
        if ARaw[Index + 1] = '?' then
        begin
          Buf.Append(IntegerToString(FLastExitCode));
          Inc(Index, 2);
          Continue;
        end;
        if ARaw[Index + 1] = '{' then
        begin
          ClosePos := Index + 2;
          while (ClosePos <= RawLen) and (ARaw[ClosePos] <> '}') do
            Inc(ClosePos);
          if ClosePos > RawLen then
          begin
            AError := 'unterminated variable expansion ${...}';
            Exit('');
          end;
          VarName := Copy(ARaw, Index + 2, ClosePos - (Index + 2));
          if VarName = '?' then
            Buf.Append(IntegerToString(FLastExitCode))
          else
          begin
            ColonDash := False;
            PlainDash := False;
            DefaultVal := '';
            NameStart := Pos(':-', VarName);
            if NameStart > 0 then
            begin
              ColonDash := True;
              DefaultVal := Copy(VarName, NameStart + 2, MaxInt);
              VarName := Copy(VarName, 1, NameStart - 1);
            end
            else
            begin
              NameStart := Pos('-', VarName);
              if NameStart > 0 then
              begin
                PlainDash := True;
                DefaultVal := Copy(VarName, NameStart + 1, MaxInt);
                VarName := Copy(VarName, 1, NameStart - 1);
              end;
            end;
            if not IsValidShellVariableName(VarName) then
            begin
              AError := 'bad substitution: ${' + VarName + '}';
              Exit('');
            end;
            HasVar := FEnv.TryGetValue(VarName, Resolved);
            if (not HasVar) and ((VarName = 'PWD') or (VarName = 'OLDPWD')) then
            begin
              HasVar := True;
              Resolved := LookupVariable(VarName);
            end;
            if ColonDash then
            begin
              if (not HasVar) or (Resolved = '') then
                Buf.Append(DefaultVal)
              else
                Buf.Append(Resolved);
            end
            else if PlainDash then
            begin
              if not HasVar then
                Buf.Append(DefaultVal)
              else
                Buf.Append(Resolved);
            end
            else
              Buf.Append(Resolved);
          end;
          Index := ClosePos + 1;
          Continue;
        end;
        if IsShellNameStart(ARaw[Index + 1]) then
        begin
          NameStart := Index + 1;
          Inc(Index, 2);
          while (Index <= RawLen) and IsShellNameChar(ARaw[Index]) do
            Inc(Index);
          VarName := Copy(ARaw, NameStart, Index - NameStart);
          Buf.Append(LookupVariable(VarName));
          Continue;
        end;
        Buf.AppendChar('$');
        Inc(Index);
        Continue;
      end;
      Buf.AppendChar(ARaw[Index]);
      Inc(Index);
    end;
    Result := Buf.ToString;
  finally
    Buf.Release;
  end;
end;

function TSandboxShell.ExpandGlobWord(const APattern: string;
  const AGlobMask: TSandboxShellBoolArray; out AMatches: TStringArray;
  out AError: string): Boolean;
type
  TGlobSegment = record
    Text: string;
    Mask: TSandboxShellBoolArray;
    HasWildcard: Boolean;
    IsGlobstar: Boolean;
  end;
var
  Segments: array of TGlobSegment;
  SegCount, SegIdx, FirstGlobSeg, CharIdx, SegStart: Integer;
  IsAbsolute, DirOnly: Boolean;
  PrefixBuf: TSandboxShellBuffer;
  PrefixRaw, BaseDir: string;
  MatchCount: Integer;
  MatchBytes: Int64;

  function MatchMaskedSegment(const ASeg: TGlobSegment;
    const AName: string): Boolean;
  var
    PatLen, NameLen, PatIdx, NameIdx, StarPat, StarName, NextPat, NameLength,
      SameLength: Integer;
    NameCode: Cardinal;
    ClassMatched, IsClass: Boolean;

    // ACodePoint is the name's character; a class item and a range's ends
    // are whole characters of the pattern, compared by code point.
    function MatchMaskedClass(const APos: Integer; const ACodePoint: Cardinal;
      out ANext: Integer; out AIsClass: Boolean): Boolean;
    var
      Cursor, LowLength, HighLength: Integer;
      Negated, FirstItem, Hit: Boolean;
      LowCode, HighCode: Cardinal;
    begin
      Cursor := APos + 1;
      Negated := False;
      if (Cursor <= PatLen) and ASeg.Mask[Cursor - 1] and
         ((ASeg.Text[Cursor] = '!') or (ASeg.Text[Cursor] = '^')) then
      begin
        Negated := True;
        Inc(Cursor);
      end;
      FirstItem := True;
      Hit := False;
      while Cursor <= PatLen do
      begin
        if (ASeg.Text[Cursor] = ']') and ASeg.Mask[Cursor - 1] and
           (not FirstItem) then
        begin
          AIsClass := True;
          ANext := Cursor + 1;
          if Negated then
            Exit(not Hit)
          else
            Exit(Hit);
        end;
        FirstItem := False;
        TryReadCodePointAtAllowSurrogates(ASeg.Text, Cursor, LowCode,
          LowLength);
        if (Cursor + LowLength + 1 <= PatLen) and
           (ASeg.Text[Cursor + LowLength] = '-') and
           ASeg.Mask[Cursor + LowLength - 1] and
           (not ((ASeg.Text[Cursor + LowLength + 1] = ']') and
           ASeg.Mask[Cursor + LowLength])) then
        begin
          TryReadCodePointAtAllowSurrogates(ASeg.Text, Cursor + LowLength + 1,
            HighCode, HighLength);
          if (ACodePoint >= LowCode) and (ACodePoint <= HighCode) then
            Hit := True;
          Inc(Cursor, LowLength + 1 + HighLength);
        end
        else
        begin
          if ACodePoint = LowCode then
            Hit := True;
          Inc(Cursor, LowLength);
        end;
      end;
      AIsClass := False;
      ANext := APos + 1;
      Result := False;
    end;

  begin
    PollWork;
    PatLen := Length(ASeg.Text);
    NameLen := Length(AName);
    { Dotfiles only match when the pattern explicitly starts with a literal '.'. }
    if (NameLen > 0) and (AName[1] = '.') then
    begin
      if (PatLen = 0) or (ASeg.Text[1] <> '.') then
        Exit(False);
    end;
    PatIdx := 1;
    NameIdx := 1;
    StarPat := 0;
    StarName := 0;
    while NameIdx <= NameLen do
    begin
      if (PatIdx <= PatLen) and ASeg.Mask[PatIdx - 1] and
         (ASeg.Text[PatIdx] = '*') then
      begin
        StarPat := PatIdx;
        StarName := NameIdx;
        Inc(PatIdx);
      end
      else if (PatIdx <= PatLen) and ASeg.Mask[PatIdx - 1] and
         (ASeg.Text[PatIdx] = '?') then
      begin
        Inc(PatIdx);
        Inc(NameIdx, CodePointSequenceLengthAt(AName, NameIdx));
      end
      else if (PatIdx <= PatLen) and ASeg.Mask[PatIdx - 1] and
         (ASeg.Text[PatIdx] = '[') then
      begin
        TryReadCodePointAtAllowSurrogates(AName, NameIdx, NameCode,
          NameLength);
        ClassMatched := MatchMaskedClass(PatIdx, NameCode, NextPat, IsClass);
        if ClassMatched then
        begin
          PatIdx := NextPat;
          Inc(NameIdx, NameLength);
        end
        else if (not IsClass) and (AName[NameIdx] = '[') then
        begin
          Inc(PatIdx);
          Inc(NameIdx);
        end
        else if StarPat > 0 then
        begin
          PatIdx := StarPat + 1;
          Inc(StarName, CodePointSequenceLengthAt(AName, StarName));
          NameIdx := StarName;
        end
        else
          Exit(False);
      end
      else if (PatIdx <= PatLen) and
        SameCharacterAt(ASeg.Text, PatIdx, AName, NameIdx, SameLength) then
      begin
        Inc(PatIdx, SameLength);
        Inc(NameIdx, SameLength);
      end
      else if StarPat > 0 then
      begin
        PatIdx := StarPat + 1;
        Inc(StarName, CodePointSequenceLengthAt(AName, StarName));
        NameIdx := StarName;
      end
      else
        Exit(False);
    end;
    while (PatIdx <= PatLen) and ASeg.Mask[PatIdx - 1] and
          (ASeg.Text[PatIdx] = '*') do
      Inc(PatIdx);
    Result := PatIdx > PatLen;
  end;

  procedure AddMatch(const APath: string);
  var
    Added: Int64;
  begin
    Added := Int64(Length(APath)) * BYTES_PER_CHAR;
    if MatchBytes + Added > FActiveMaxOutputBytes then
      raise ESandboxShellLimitError.Create('glob expansion limit exceeded');
    Inc(MatchBytes, Added);
    if MatchCount >= Length(AMatches) then
      SetLength(AMatches, MatchCount * 2 + 16);
    AMatches[MatchCount] := APath;
    Inc(MatchCount);
  end;

  procedure WalkSegments(const ADirCanonical, ADisplayPrefix: string;
    const ASegIndex, ADepth: Integer);
  var
    Entries: TSandboxFsStatArray;
    Idx, Inner: Integer;
    SwapStat: TSandboxFsStat;
    ChildDisplay: string;
    IsLastSeg: Boolean;
  begin
    PollWork;
    if ADepth > DEFAULT_SANDBOX_SHELL_MAX_TREE_DEPTH then
      raise ESandboxShellLimitError.Create('glob recursion limit exceeded');
    if ASegIndex >= SegCount then
      Exit;

    if Segments[ASegIndex].IsGlobstar then
    begin
      if ASegIndex = SegCount - 1 then
      begin
        Entries := FFs.List(ADirCanonical);
        for Idx := 1 to High(Entries) do
        begin
          SwapStat := Entries[Idx];
          Inner := Idx - 1;
          while (Inner >= 0) and
            (CompareSandboxPaths(Entries[Inner].Name, SwapStat.Name) > 0) do
          begin
            Entries[Inner + 1] := Entries[Inner];
            Dec(Inner);
          end;
          Entries[Inner + 1] := SwapStat;
        end;
        for Idx := 0 to High(Entries) do
        begin
          PollWork;
          if (Length(Entries[Idx].Name) > 0) and (Entries[Idx].Name[1] = '.') then
            Continue;
          ChildDisplay := ADisplayPrefix + Entries[Idx].Name;
          if (not DirOnly) or (Entries[Idx].Kind = nkDirectory) then
          begin
            if DirOnly then
              AddMatch(ChildDisplay + '/')
            else
              AddMatch(ChildDisplay);
          end;
          if Entries[Idx].Kind = nkDirectory then
            WalkSegments(Entries[Idx].Path, ChildDisplay + '/', ASegIndex,
              ADepth + 1);
        end;
        Exit;
      end;

      { Zero-directory match for '**' }
      WalkSegments(ADirCanonical, ADisplayPrefix, ASegIndex + 1, ADepth);
      { One-or-more-directory match for '**' }
      Entries := FFs.List(ADirCanonical);
      for Idx := 0 to High(Entries) do
      begin
        PollWork;
        if (Entries[Idx].Kind = nkDirectory) and
           ((Length(Entries[Idx].Name) = 0) or (Entries[Idx].Name[1] <> '.')) then
          WalkSegments(Entries[Idx].Path, ADisplayPrefix + Entries[Idx].Name + '/',
            ASegIndex, ADepth + 1);
      end;
      Exit;
    end;

    IsLastSeg := ASegIndex = SegCount - 1;
    Entries := FFs.List(ADirCanonical);
    for Idx := 0 to High(Entries) do
    begin
      PollWork;
      if not MatchMaskedSegment(Segments[ASegIndex], Entries[Idx].Name) then
        Continue;
      ChildDisplay := ADisplayPrefix + Entries[Idx].Name;
      if IsLastSeg then
      begin
        if DirOnly then
        begin
          if Entries[Idx].Kind = nkDirectory then
            AddMatch(ChildDisplay + '/');
        end
        else
          AddMatch(ChildDisplay);
      end
      else if Entries[Idx].Kind = nkDirectory then
        WalkSegments(Entries[Idx].Path, ChildDisplay + '/', ASegIndex + 1,
          ADepth + 1);
    end;
  end;

var
  OutIdx, DedupCount: Integer;
begin
  AMatches := nil;
  AError := '';
  if Length(APattern) = 0 then
    Exit(True);

  IsAbsolute := APattern[1] = '/';
  DirOnly := (Length(APattern) > 1) and (APattern[Length(APattern)] = '/');

  Segments := nil;
  SegCount := 0;
  SegStart := 1;
  for CharIdx := 1 to Length(APattern) + 1 do
  begin
    if (CharIdx > Length(APattern)) or (APattern[CharIdx] = '/') then
    begin
      if CharIdx > SegStart then
      begin
        if SegCount >= Length(Segments) then
          SetLength(Segments, SegCount * 2 + 8);
        Segments[SegCount].Text := Copy(APattern, SegStart, CharIdx - SegStart);
        SetLength(Segments[SegCount].Mask, CharIdx - SegStart);
        Segments[SegCount].HasWildcard := False;
        for SegIdx := 0 to CharIdx - SegStart - 1 do
        begin
          Segments[SegCount].Mask[SegIdx] := AGlobMask[SegStart + SegIdx - 1];
          if Segments[SegCount].Mask[SegIdx] then
            case Segments[SegCount].Text[SegIdx + 1] of
              '*', '?', '[':
                Segments[SegCount].HasWildcard := True;
            end;
        end;
        Segments[SegCount].IsGlobstar := (Segments[SegCount].Text = '**') and
          (Length(Segments[SegCount].Mask) = 2) and
          Segments[SegCount].Mask[0] and Segments[SegCount].Mask[1];
        Inc(SegCount);
      end;
      SegStart := CharIdx + 1;
    end;
  end;
  SetLength(Segments, SegCount);

  FirstGlobSeg := -1;
  for SegIdx := 0 to SegCount - 1 do
    if Segments[SegIdx].HasWildcard then
    begin
      FirstGlobSeg := SegIdx;
      Break;
    end;
  if FirstGlobSeg < 0 then
    Exit(True);

  InitBuffer(PrefixBuf);
  try
    if IsAbsolute then
      PrefixBuf.AppendChar('/');
    for SegIdx := 0 to FirstGlobSeg - 1 do
    begin
      PrefixBuf.Append(Segments[SegIdx].Text);
      PrefixBuf.AppendChar('/');
    end;
    PrefixRaw := PrefixBuf.ToString;
  finally
    PrefixBuf.Release;
  end;

  if PrefixRaw = '' then
    BaseDir := FCwd
  else if PrefixRaw = '/' then
    BaseDir := '/'
  else
    BaseDir := FFs.Normalize(Copy(PrefixRaw, 1, Length(PrefixRaw) - 1), FCwd);

  if not FFs.IsDirectory(BaseDir) then
    Exit(True);

  MatchCount := 0;
  MatchBytes := 0;
  try
    WalkSegments(BaseDir, PrefixRaw, FirstGlobSeg, 0);
  except
    on E: ESandboxFsError do
      Exit(True);
  end;

  SetLength(AMatches, MatchCount);
  if MatchCount <= 1 then
    Exit(True);

  SortSandboxPaths(AMatches);
  DedupCount := 0;
  for OutIdx := 0 to High(AMatches) do
  begin
    if (DedupCount = 0) or (AMatches[OutIdx] <> AMatches[DedupCount - 1]) then
    begin
      AMatches[DedupCount] := AMatches[OutIdx];
      Inc(DedupCount);
    end;
  end;
  SetLength(AMatches, DedupCount);
  Result := True;
end;

function TSandboxShell.SplitFlags(const ACommand: string;
  const AArgs: TStringArray; const AAllowedFlags: string;
  out AFlags: string; out APositional: TStringArray;
  var AError: TSandboxShellBuffer; var AExitCode: Integer): Boolean;
var
  Index, CharIndex, Count: Integer;
  FlagsDone: Boolean;
  Arg: string;
begin
  AFlags := '';
  APositional := nil;
  Count := 0;
  FlagsDone := False;
  for Index := 0 to High(AArgs) do
  begin
    PollWork;
    Arg := AArgs[Index];
    if (not FlagsDone) and (Arg = '--') then
    begin
      FlagsDone := True;
      Continue;
    end;
    if (not FlagsDone) and (Length(Arg) > 1) and (Arg[1] = '-') then
    begin
      for CharIndex := 2 to Length(Arg) do
      begin
        if Pos(Arg[CharIndex], AAllowedFlags) = 0 then
        begin
          WriteUsageError(AError, AExitCode, ACommand,
            'unknown option -' + DescribeCharacterAt(Arg, CharIndex));
          Exit(False);
        end;
        if Pos(Arg[CharIndex], AFlags) = 0 then
          AFlags := AFlags + Arg[CharIndex];
      end;
      Continue;
    end;
    SetLength(APositional, Count + 1);
    APositional[Count] := Arg;
    Inc(Count);
  end;
  Result := True;
end;

function TSandboxShell.ReadFileTextBounded(const APath: string;
  out AText: string; out AIsBinary: Boolean;
  out AReservedBytes: Int64): Boolean;
var
  Canonical: string;
  Info: TSandboxFsStat;
  RawBytes: TBytes;
  Index: Integer;
  RawReserved, TextReserved: Int64;
begin
  AText := '';
  AIsBinary := False;
  AReservedBytes := 0;
  Canonical := FFs.Normalize(APath, FCwd);
  Info := FFs.Stat(Canonical);
  if Info.Kind = nkDirectory then
    raise ESandboxFsIsADirectory.Create(Canonical + ': is a directory');
  if Info.Size > FActiveMaxOutputBytes then
    raise ESandboxShellLimitError.Create('shell input exceeds output limit');
  RawReserved := 0;
  TextReserved := 0;
  try
    if Info.Size > 0 then
    begin
      ChargeMemory(Info.Size, True);
      RawReserved := Info.Size;
      PollWork;
      RawBytes := FFs.ReadAllBytes(Canonical);
      for Index := 0 to High(RawBytes) do
      begin
        if (Index and 4095) = 0 then
          PollWork;
        if RawBytes[Index] = 0 then
        begin
          AIsBinary := True;
          Break;
        end;
      end;
      RawBytes := nil;
      ChargeMemory(RawReserved, False);
      RawReserved := 0;

      ChargeMemory(Info.Size * BYTES_PER_CHAR, True);
      TextReserved := Info.Size * BYTES_PER_CHAR;
    end;
    AText := FFs.SnapshotReadAllText(Canonical);
    AReservedBytes := TextReserved;
    TextReserved := 0;
    Result := True;
  finally
    RawBytes := nil;
    if RawReserved > 0 then
      ChargeMemory(RawReserved, False);
    if TextReserved > 0 then
      ChargeMemory(TextReserved, False);
  end;
end;

{ Built-in fallback regex matcher for standalone TSandboxShell use }

const
  MAX_FALLBACK_REGEX_DEPTH = 256;

function FallbackMatchHere(const APattern, AText: string;
  const APatIndex, ATextIndex: Integer; const AAnchorEnd: Boolean;
  const AOnWork: TSandboxShellWorkHook; var ASteps: Integer;
  const ADepth: Integer; out AEndIndex: Integer): Boolean;
var
  PatLen, TextLen, PatCursor, TextCursor, NextPat, ClassEnd, ScanPos: Integer;
  Negated, MatchedChar: Boolean;
  TargetChar, LowChar, HighChar: Char;

  function MatchAtom(const APos, ASubjectPos: Integer;
    out AAtomEnd: Integer): Boolean;
  var
    Cursor: Integer;
    FirstItem: Boolean;
  begin
    AAtomEnd := APos + 1;
    if ASubjectPos > TextLen then
      Exit(False);
    TargetChar := AText[ASubjectPos];
    if APattern[APos] = '.' then
      Exit(True);
    if (APattern[APos] = '\') and (APos < PatLen) then
    begin
      AAtomEnd := APos + 2;
      case APattern[APos + 1] of
        'd': Exit(IsAsciiDigit(TargetChar));
        'w': Exit(IsShellNameChar(TargetChar));
        's': Exit((TargetChar = ' ') or (TargetChar = #9) or (TargetChar = #13));
      else
        Exit(TargetChar = APattern[APos + 1]);
      end;
    end;
    if APattern[APos] = '[' then
    begin
      Cursor := APos + 1;
      Negated := False;
      if (Cursor <= PatLen) and ((APattern[Cursor] = '^') or
        (APattern[Cursor] = '!')) then
      begin
        Negated := True;
        Inc(Cursor);
      end;
      FirstItem := True;
      MatchedChar := False;
      ClassEnd := 0;
      while Cursor <= PatLen do
      begin
        if (APattern[Cursor] = ']') and (not FirstItem) then
        begin
          ClassEnd := Cursor;
          Break;
        end;
        FirstItem := False;
        LowChar := APattern[Cursor];
        if (Cursor + 2 <= PatLen) and (APattern[Cursor + 1] = '-') and
          (APattern[Cursor + 2] <> ']') then
        begin
          HighChar := APattern[Cursor + 2];
          if (TargetChar >= LowChar) and (TargetChar <= HighChar) then
            MatchedChar := True;
          Inc(Cursor, 3);
        end
        else
        begin
          if TargetChar = LowChar then
            MatchedChar := True;
          Inc(Cursor);
        end;
      end;
      if ClassEnd > 0 then
      begin
        AAtomEnd := ClassEnd + 1;
        if Negated then
          Exit(not MatchedChar)
        else
          Exit(MatchedChar);
      end;
    end;
    Result := TargetChar = APattern[APos];
  end;

  function AtomSpan(const APos: Integer): Integer;
  var
    Cursor: Integer;
    FirstItem: Boolean;
  begin
    if (APattern[APos] = '\') and (APos < PatLen) then
      Exit(APos + 2);
    if APattern[APos] = '[' then
    begin
      Cursor := APos + 1;
      if (Cursor <= PatLen) and ((APattern[Cursor] = '^') or
        (APattern[Cursor] = '!')) then
        Inc(Cursor);
      FirstItem := True;
      while Cursor <= PatLen do
      begin
        if (APattern[Cursor] = ']') and (not FirstItem) then
          Exit(Cursor + 1);
        FirstItem := False;
        Inc(Cursor);
      end;
    end;
    Result := APos + 1;
  end;

begin
  CheckStack;
  if ADepth > MAX_FALLBACK_REGEX_DEPTH then
    raise ESandboxShellLimitError.Create('regex recursion limit exceeded');

  PatLen := Length(APattern);
  TextLen := Length(AText);
  PatCursor := APatIndex;
  TextCursor := ATextIndex;

  while True do
  begin
    Inc(ASteps);
    if ASteps > 100000 then
      raise ESandboxShellLimitError.Create('regex step limit exceeded');
    if Assigned(AOnWork) and ((ASteps and 1023) = 0) then
      AOnWork;

    if PatCursor > PatLen then
    begin
      if AAnchorEnd and (TextCursor <= TextLen) then
        Exit(False);
      AEndIndex := TextCursor;
      Exit(True);
    end;

    NextPat := AtomSpan(PatCursor);
    if (NextPat <= PatLen) and ((APattern[NextPat] = '*') or
      (APattern[NextPat] = '+') or (APattern[NextPat] = '?')) then
    begin
      if APattern[NextPat] = '?' then
      begin
        if MatchAtom(PatCursor, TextCursor, ClassEnd) and
          FallbackMatchHere(APattern, AText, NextPat + 1, TextCursor + 1,
            AAnchorEnd, AOnWork, ASteps, ADepth + 1, AEndIndex) then
          Exit(True);
        Exit(FallbackMatchHere(APattern, AText, NextPat + 1, TextCursor,
          AAnchorEnd, AOnWork, ASteps, ADepth + 1, AEndIndex));
      end;
      ScanPos := TextCursor;
      while (ScanPos <= TextLen) and MatchAtom(PatCursor, ScanPos, ClassEnd) do
        Inc(ScanPos);
      if (APattern[NextPat] = '+') and (ScanPos = TextCursor) then
        Exit(False);
      while ScanPos >= TextCursor do
      begin
        if (APattern[NextPat] = '+') and (ScanPos = TextCursor) then
          Break;
        if FallbackMatchHere(APattern, AText, NextPat + 1, ScanPos,
          AAnchorEnd, AOnWork, ASteps, ADepth + 1, AEndIndex) then
          Exit(True);
        Dec(ScanPos);
      end;
      Exit(False);
    end;

    if not MatchAtom(PatCursor, TextCursor, ClassEnd) then
      Exit(False);
    PatCursor := ClassEnd;
    Inc(TextCursor);
  end;
end;

function TSandboxShell.CompileRegex(const APattern: string;
  const ALiteral, AIgnoreCase: Boolean; out AHandle: Pointer;
  out AIsHostHandle: Boolean; out AError: string): Boolean;
var
  Fallback: TFallbackRegex;
  Core: string;
begin
  AHandle := nil;
  AIsHostHandle := False;
  AError := '';
  if Assigned(FOnRegexCompile) and Assigned(FOnRegexMatch) and
    Assigned(FOnRegexFree) then
  begin
    AIsHostHandle := True;
    Exit(FOnRegexCompile(APattern, ALiteral, AIgnoreCase, AHandle, AError));
  end;

  Fallback := TFallbackRegex.Create;
  Fallback.Pattern := APattern;
  Fallback.Literal := ALiteral;
  Fallback.IgnoreCase := AIgnoreCase;
  Core := APattern;
  if not ALiteral then
  begin
    if (Length(Core) > 0) and (Core[1] = '^') then
    begin
      Fallback.AnchorStart := True;
      Delete(Core, 1, 1);
    end;
    if (Length(Core) > 0) and (Core[Length(Core)] = '$') and
      ((Length(Core) = 1) or (Core[Length(Core) - 1] <> '\')) then
    begin
      Fallback.AnchorEnd := True;
      Delete(Core, Length(Core), 1);
    end;
  end;
  Fallback.CorePattern := Core;
  if AIgnoreCase then
    Fallback.FoldedCore := AsciiLowerString(Core)
  else
    Fallback.FoldedCore := Core;
  AHandle := Pointer(Fallback);
  Result := True;
end;

function TSandboxShell.MatchRegex(const AHandle: Pointer;
  const AIsHostHandle: Boolean; const AText: string;
  const AStartIndex: Integer; out AMatch: TSandboxShellRegexMatchResult): Boolean;
var
  Fallback: TFallbackRegex;
  SearchText, Needle: string;
  StartPos, FoundPos, PosIndex, EndIndex, Steps: Integer;
begin
  AMatch := Default(TSandboxShellRegexMatchResult);
  PollWork;
  if AIsHostHandle then
    Exit(FOnRegexMatch(AHandle, AText, AStartIndex, AMatch));

  Fallback := TFallbackRegex(AHandle);
  StartPos := AStartIndex;
  if StartPos < 1 then
    StartPos := 1;
  if StartPos > Length(AText) + 1 then
    Exit(False);

  if Fallback.IgnoreCase then
    SearchText := AsciiLowerString(AText)
  else
    SearchText := AText;
  Needle := Fallback.FoldedCore;

  if Fallback.Literal then
  begin
    if Needle = '' then
    begin
      AMatch.Matched := True;
      AMatch.StartIndex := StartPos;
      AMatch.MatchLength := 0;
      SetLength(AMatch.Groups, 1);
      AMatch.Groups[0] := '';
      Exit(True);
    end;
    FoundPos := Pos(Needle, Copy(SearchText, StartPos, MaxInt));
    if FoundPos = 0 then
      Exit(False);
    AMatch.Matched := True;
    AMatch.StartIndex := StartPos + FoundPos - 1;
    AMatch.MatchLength := Length(Needle);
    SetLength(AMatch.Groups, 1);
    AMatch.Groups[0] := Copy(AText, AMatch.StartIndex, AMatch.MatchLength);
    Exit(True);
  end;

  Steps := 0;
  if Fallback.AnchorStart then
  begin
    if StartPos > 1 then
      Exit(False);
    if FallbackMatchHere(Needle, SearchText, 1, 1, Fallback.AnchorEnd,
      FOnWork, Steps, 0, EndIndex) then
    begin
      AMatch.Matched := True;
      AMatch.StartIndex := 1;
      AMatch.MatchLength := EndIndex - 1;
      SetLength(AMatch.Groups, 1);
      AMatch.Groups[0] := Copy(AText, 1, AMatch.MatchLength);
      Exit(True);
    end;
    Exit(False);
  end;

  for PosIndex := StartPos to Length(SearchText) + 1 do
  begin
    if FallbackMatchHere(Needle, SearchText, 1, PosIndex, Fallback.AnchorEnd,
      FOnWork, Steps, 0, EndIndex) then
    begin
      AMatch.Matched := True;
      AMatch.StartIndex := PosIndex;
      AMatch.MatchLength := EndIndex - PosIndex;
      SetLength(AMatch.Groups, 1);
      AMatch.Groups[0] := Copy(AText, AMatch.StartIndex, AMatch.MatchLength);
      Exit(True);
    end;
  end;
  Result := False;
end;

procedure TSandboxShell.FreeRegex(const AHandle: Pointer;
  const AIsHostHandle: Boolean);
begin
  if AHandle = nil then
    Exit;
  if AIsHostHandle then
    FOnRegexFree(AHandle)
  else
    TFallbackRegex(AHandle).Free;
end;

{ Command execution }

function TSandboxShell.Exec(const ACommandLine: string): TExecResult;
begin
  Result := Exec(ACommandLine, DefaultSandboxShellExecOptions);
end;

function TSandboxShell.Exec(const ACommandLine: string;
  const AOptions: TSandboxShellExecOptions): TExecResult;
var
  Tokens: TShellTokenArray;
  TokenError: string;
  SavedCwd, SavedOldCwd: string;
  SavedEnv: TSandboxShellEnvironment;
  SavedEnvBytes: Int64;
  SavedMaxOutputBytes: Int64;
  RestoreCwd, RestoreEnv: Boolean;
  Reason: string;
  OutputBuf, ErrorBuf: TSandboxShellBuffer;
  TokenIndex: Integer;
  ChainCount: Integer;
  StageCount: Integer;
  ChainOp: TShellChainOp;
  ShouldRun: Boolean;
  StageExitCode: Integer;
  PipeInput: string;
  PipeHasStdin: Boolean;
  StageOut, StageErr: TSandboxShellBuffer;
  PipelineTokensStart, PipelineTokensEnd: Integer;

  procedure ReserveRetainedWord(var AReservedBytes: Int64; const AWord: string);
  var
    WordBytes: Int64;
  begin
    WordBytes := Int64(Length(AWord)) * BYTES_PER_CHAR;
    if WordBytes <= 0 then
      Exit;
    if AReservedBytes + WordBytes > FActiveMaxOutputBytes then
      raise ESandboxShellLimitError.Create('shell argument size limit exceeded');
    ChargeMemory(WordBytes, True);
    Inc(AReservedBytes, WordBytes);
  end;

  procedure ExpandTokenWord(const AToken: TShellToken;
    const AAllowGlob: Boolean; var AOutWords: TStringArray;
    var AReservedBytes: Int64; out AWordError: string);
  var
    PartIndex, CharIdx, OldLen, PartLen: Integer;
    WordBuf: TSandboxShellBuffer;
    ExpandedPart, Combined: string;
    GlobMask: TSandboxShellBoolArray;
    HasAnyQuoted, CanGlob: Boolean;
    GlobMatches: TStringArray;
    MatchIndex, OutLen: Integer;
  begin
    AWordError := '';
    GlobMask := nil;
    InitBuffer(WordBuf);
    try
      HasAnyQuoted := False;
      CanGlob := False;
      for PartIndex := 0 to High(AToken.Parts) do
      begin
        PollWork;
        if AToken.Parts[PartIndex].SingleQuoted or
           AToken.Parts[PartIndex].Escaped then
        begin
          HasAnyQuoted := True;
          ExpandedPart := AToken.Parts[PartIndex].Text;
          OldLen := Length(GlobMask);
          PartLen := Length(ExpandedPart);
          WordBuf.Append(ExpandedPart);
          SetLength(GlobMask, OldLen + PartLen);
          for CharIdx := 0 to PartLen - 1 do
            GlobMask[OldLen + CharIdx] := False;
        end
        else if AToken.Parts[PartIndex].DoubleQuoted then
        begin
          HasAnyQuoted := True;
          ExpandedPart := ExpandWordText(AToken.Parts[PartIndex].Text, True,
            AWordError);
          if AWordError <> '' then
            Exit;
          OldLen := Length(GlobMask);
          PartLen := Length(ExpandedPart);
          WordBuf.Append(ExpandedPart);
          SetLength(GlobMask, OldLen + PartLen);
          for CharIdx := 0 to PartLen - 1 do
            GlobMask[OldLen + CharIdx] := False;
        end
        else
        begin
          ExpandedPart := ExpandWordText(AToken.Parts[PartIndex].Text, False,
            AWordError);
          if AWordError <> '' then
            Exit;
          if AAllowGlob and HasUnquotedGlobChar(ExpandedPart) then
            CanGlob := True;
          OldLen := Length(GlobMask);
          PartLen := Length(ExpandedPart);
          WordBuf.Append(ExpandedPart);
          SetLength(GlobMask, OldLen + PartLen);
          for CharIdx := 0 to PartLen - 1 do
            GlobMask[OldLen + CharIdx] := True;
        end;
      end;
      Combined := WordBuf.ToString;
    finally
      WordBuf.Release;
    end;

    { Unquoted pure empty variable expansion drops the empty argument. }
    if (Combined = '') and (not HasAnyQuoted) then
      Exit;

    if CanGlob then
    begin
      if not ExpandGlobWord(Combined, GlobMask, GlobMatches, AWordError) then
        Exit;
      if Length(GlobMatches) > 0 then
      begin
        OutLen := Length(AOutWords);
        SetLength(AOutWords, OutLen + Length(GlobMatches));
        for MatchIndex := 0 to High(GlobMatches) do
        begin
          ReserveRetainedWord(AReservedBytes, GlobMatches[MatchIndex]);
          AOutWords[OutLen + MatchIndex] := GlobMatches[MatchIndex];
        end;
        Exit;
      end;
    end;

    ReserveRetainedWord(AReservedBytes, Combined);
    OutLen := Length(AOutWords);
    SetLength(AOutWords, OutLen + 1);
    AOutWords[OutLen] := Combined;
  end;

  function ExpandSingleTarget(const AToken: TShellToken;
    out ATarget, ATargetError: string): Boolean;
  var
    Expanded: TStringArray;
    TargetReserved: Int64;
  begin
    Expanded := nil;
    TargetReserved := 0;
    try
      ExpandTokenWord(AToken, False, Expanded, TargetReserved, ATargetError);
      if ATargetError <> '' then
        Exit(False);
      if Length(Expanded) = 0 then
      begin
        ATargetError := 'redirect target is empty';
        Exit(False);
      end;
      ATarget := Expanded[0];
      Result := True;
    finally
      Expanded := nil;
      ChargeMemory(TargetReserved, False);
    end;
  end;

  function RunStage(const AStart, AEnd: Integer; const AStdin: string;
    const AHasStdin: Boolean; var AStageOut, AStageErr: TSandboxShellBuffer;
    out AExit: Integer): Boolean;
  type
    TSinkKind = (skStageOut, skStageErr, skDevNull, skFile);
    TStreamSink = record
      Kind: TSinkKind;
      HandleIndex: Integer;
    end;
  var
    PosIndex: Integer;
    Assignments: TShellAssignmentArray;
    Words: TStringArray;
    Redirs: TShellRedirectionArray;
    WordError, AssignName, AssignVal, TargetPath: string;
    ReadingAssignments: Boolean;
    EffectiveStdin: string;
    EffectiveHasStdin: Boolean;
    HasDevNullIn: Boolean;
    InHandleIdx: Integer;
    EffectiveStdinBytes, InSize, TempInBytes, RetainedInBytes: Int64;
    CmdName: string;
    CmdArgs: TStringArray;
    LocalEnvSaved: TSandboxShellEnvironment;
    LocalEnvSavedBytes: Int64;
    CmdOut, CmdErr: TSandboxShellBuffer;
    OpenedHandles: array of TSandboxFsFile;
    OutSink, ErrSink: TStreamSink;
    HandleIdx, ArgIndex: Integer;
    RedirKind: TShellRedirKind;
    StageArgsBytes: Int64;
    OpenMode: TSandboxFsOpenMode;

    procedure WriteToSink(const ASink: TStreamSink; const AText: string);
    begin
      if AText = '' then
        Exit;
      case ASink.Kind of
        skStageOut: AStageOut.Append(AText);
        skStageErr: AStageErr.Append(AText);
        skDevNull:;
        skFile:
          try
            OpenedHandles[ASink.HandleIndex].WriteText(AText);
          except
            on E: ESandboxFsError do
            begin
              WriteErrLine(AStageErr, 'shell', E.Message);
              AExit := SANDBOX_SHELL_EXIT_FAILURE;
            end;
          end;
      end;
    end;

    procedure WriteRedirError(const AMessage: string);
    var
      Line: string;
    begin
      Line := 'shell: ' + AMessage + #10;
      case ErrSink.Kind of
        skStageOut: AStageOut.Append(Line);
        skStageErr: AStageErr.Append(Line);
        skDevNull:;
        skFile:
          try
            OpenedHandles[ErrSink.HandleIndex].WriteText(Line);
          except
            on E: ESandboxFsError do
              AStageErr.Append(Line);
          end;
      end;
    end;

  begin
    Result := True;
    AExit := SANDBOX_SHELL_EXIT_OK;
    Assignments := nil;
    Words := nil;
    Redirs := nil;
    OpenedHandles := nil;
    ReadingAssignments := True;
    StageArgsBytes := 0;
    EffectiveStdinBytes := 0;

    try
      PosIndex := AStart;
      while PosIndex <= AEnd do
      begin
        PollWork;
        case Tokens[PosIndex].Kind of
          stkWord:
            begin
              if ReadingAssignments and (Length(Tokens[PosIndex].Parts) > 0) and
                (not Tokens[PosIndex].Parts[0].SingleQuoted) and
                (not Tokens[PosIndex].Parts[0].DoubleQuoted) and
                (Pos('=', Tokens[PosIndex].Parts[0].Text) > 1) then
              begin
                if ExpandSingleTarget(Tokens[PosIndex], TargetPath, WordError) and
                  SplitAssignmentWord(TargetPath, AssignName, AssignVal) then
                begin
                  ReserveRetainedWord(StageArgsBytes, AssignName);
                  ReserveRetainedWord(StageArgsBytes, AssignVal);
                  SetLength(Assignments, Length(Assignments) + 1);
                  Assignments[High(Assignments)].Name := AssignName;
                  Assignments[High(Assignments)].Value := AssignVal;
                  Inc(PosIndex);
                  Continue;
                end;
                if WordError <> '' then
                begin
                  WriteUsageError(AStageErr, AExit, 'shell',
                    'syntax error: ' + WordError);
                  Exit(False);
                end;
              end;
              ReadingAssignments := False;
              ExpandTokenWord(Tokens[PosIndex], True, Words, StageArgsBytes,
                WordError);
              if WordError <> '' then
              begin
                WriteUsageError(AStageErr, AExit, 'shell',
                  'syntax error: ' + WordError);
                Exit(False);
              end;
              Inc(PosIndex);
            end;
          stkRedirIn, stkRedirOut, stkRedirAppend, stkRedirErrOut,
          stkRedirErrAppend:
            begin
              case Tokens[PosIndex].Kind of
                stkRedirIn: RedirKind := srkIn;
                stkRedirOut: RedirKind := srkOut;
                stkRedirAppend: RedirKind := srkAppend;
                stkRedirErrOut: RedirKind := srkErrOut;
              else
                RedirKind := srkErrAppend;
              end;
              if (PosIndex = AEnd) or (Tokens[PosIndex + 1].Kind <> stkWord) then
              begin
                WriteUsageError(AStageErr, AExit, 'shell',
                  'syntax error: redirect is missing a target path');
                Exit(False);
              end;
              if not ExpandSingleTarget(Tokens[PosIndex + 1], TargetPath,
                WordError) then
              begin
                WriteUsageError(AStageErr, AExit, 'shell',
                  'syntax error: ' + WordError);
                Exit(False);
              end;
              ReserveRetainedWord(StageArgsBytes, TargetPath);
              SetLength(Redirs, Length(Redirs) + 1);
              Redirs[High(Redirs)].Kind := RedirKind;
              Redirs[High(Redirs)].Target := TargetPath;
              Inc(PosIndex, 2);
            end;
          stkRedirErrToOut:
            begin
              SetLength(Redirs, Length(Redirs) + 1);
              Redirs[High(Redirs)].Kind := srkErrToOut;
              Redirs[High(Redirs)].Target := '';
              Inc(PosIndex);
            end;
          stkRedirOutToErr:
            begin
              SetLength(Redirs, Length(Redirs) + 1);
              Redirs[High(Redirs)].Kind := srkOutToErr;
              Redirs[High(Redirs)].Target := '';
              Inc(PosIndex);
            end;
        else
          WriteUsageError(AStageErr, AExit, 'shell',
            'syntax error: unexpected operator');
          Exit(False);
        end;
      end;

      { Establish every redirection in strict left-to-right POSIX order before
        executing the command, snapshotting descriptor destinations for 2>&1
        and 1>&2 so failed redirects never execute destructive commands, and
        reading input only after every output truncation has taken effect. }
      EffectiveStdin := AStdin;
      EffectiveHasStdin := AHasStdin;
      HasDevNullIn := False;
      InHandleIdx := -1;
      OutSink.Kind := skStageOut;
      OutSink.HandleIndex := -1;
      ErrSink.Kind := skStageErr;
      ErrSink.HandleIndex := -1;

      for PosIndex := 0 to High(Redirs) do
      begin
        PollWork;
        case Redirs[PosIndex].Kind of
          srkIn:
            begin
              if Redirs[PosIndex].Target = DEV_NULL_PATH then
              begin
                InHandleIdx := -1;
                HasDevNullIn := True;
                EffectiveHasStdin := True;
              end
              else
              begin
                try
                  HandleIdx := Length(OpenedHandles);
                  SetLength(OpenedHandles, HandleIdx + 1);
                  OpenedHandles[HandleIdx] := FFs.Open(
                    FFs.Normalize(Redirs[PosIndex].Target, FCwd), omRead);
                  InHandleIdx := HandleIdx;
                  HasDevNullIn := False;
                  EffectiveHasStdin := True;
                except
                  on E: ESandboxFsError do
                  begin
                    WriteRedirError(E.Message);
                    AExit := SANDBOX_SHELL_EXIT_FAILURE;
                    Exit(True);
                  end;
                end;
              end;
            end;
          srkOut, srkAppend:
            begin
              if Redirs[PosIndex].Target = DEV_NULL_PATH then
              begin
                OutSink.Kind := skDevNull;
                OutSink.HandleIndex := -1;
              end
              else
              begin
                if Redirs[PosIndex].Kind = srkAppend then
                  OpenMode := omAppend
                else
                  OpenMode := omWrite;
                try
                  HandleIdx := Length(OpenedHandles);
                  SetLength(OpenedHandles, HandleIdx + 1);
                  OpenedHandles[HandleIdx] := FFs.Open(
                    FFs.Normalize(Redirs[PosIndex].Target, FCwd), OpenMode);
                  OutSink.Kind := skFile;
                  OutSink.HandleIndex := HandleIdx;
                except
                  on E: ESandboxFsError do
                  begin
                    WriteRedirError(E.Message);
                    AExit := SANDBOX_SHELL_EXIT_FAILURE;
                    Exit(True);
                  end;
                end;
              end;
            end;
          srkErrOut, srkErrAppend:
            begin
              if Redirs[PosIndex].Target = DEV_NULL_PATH then
              begin
                ErrSink.Kind := skDevNull;
                ErrSink.HandleIndex := -1;
              end
              else
              begin
                if Redirs[PosIndex].Kind = srkErrAppend then
                  OpenMode := omAppend
                else
                  OpenMode := omWrite;
                try
                  HandleIdx := Length(OpenedHandles);
                  SetLength(OpenedHandles, HandleIdx + 1);
                  OpenedHandles[HandleIdx] := FFs.Open(
                    FFs.Normalize(Redirs[PosIndex].Target, FCwd), OpenMode);
                  ErrSink.Kind := skFile;
                  ErrSink.HandleIndex := HandleIdx;
                except
                  on E: ESandboxFsError do
                  begin
                    WriteRedirError(E.Message);
                    AExit := SANDBOX_SHELL_EXIT_FAILURE;
                    Exit(True);
                  end;
                end;
              end;
            end;
          srkErrToOut:
            ErrSink := OutSink;
          srkOutToErr:
            OutSink := ErrSink;
        end;
      end;

      if HasDevNullIn then
        EffectiveStdin := ''
      else if InHandleIdx >= 0 then
      begin
        InSize := OpenedHandles[InHandleIdx].Size;
        if InSize > FActiveMaxOutputBytes then
          raise ESandboxShellLimitError.Create('shell input exceeds output limit');
        if InSize = 0 then
          EffectiveStdin := ''
        else
        begin
          TempInBytes := InSize * 3;
          ChargeMemory(TempInBytes, True);
          try
            PollWork;
            EffectiveStdin := OpenedHandles[InHandleIdx].ReadText(
              Integer(InSize));
          finally
            ChargeMemory(TempInBytes, False);
          end;
          RetainedInBytes := Int64(Length(EffectiveStdin)) * BYTES_PER_CHAR;
          ChargeMemory(RetainedInBytes, True);
          EffectiveStdinBytes := RetainedInBytes;
        end;
        OpenedHandles[InHandleIdx].Close;
      end;

      { Pure variable assignments with no command persist into shell env. }
      if Length(Words) = 0 then
      begin
        for PosIndex := 0 to High(Assignments) do
          SetEnvironmentVariable(Assignments[PosIndex].Name,
            Assignments[PosIndex].Value);
        Exit(True);
      end;

      InitBuffer(CmdOut);
      InitBuffer(CmdErr);
      LocalEnvSaved := nil;
      LocalEnvSavedBytes := 0;
      try
        if Length(Assignments) > 0 then
        begin
          LocalEnvSaved := CloneEnvironment(FEnv, LocalEnvSavedBytes);
          for PosIndex := 0 to High(Assignments) do
            SetEnvironmentVariable(Assignments[PosIndex].Name,
              Assignments[PosIndex].Value);
        end;

        CmdName := Words[0];
        SetLength(CmdArgs, Length(Words) - 1);
        for ArgIndex := 1 to High(Words) do
          CmdArgs[ArgIndex - 1] := Words[ArgIndex];

        ExecuteSimpleCommand(CmdName, CmdArgs, EffectiveStdin, EffectiveHasStdin,
          CmdOut, CmdErr, AExit);

        WriteToSink(OutSink, CmdOut.ToString);
        WriteToSink(ErrSink, CmdErr.ToString);
      finally
        RestoreEnvironment(LocalEnvSaved, LocalEnvSavedBytes);
        CmdErr.Release;
        CmdOut.Release;
      end;
    finally
      for HandleIdx := High(OpenedHandles) downto 0 do
        OpenedHandles[HandleIdx].Free;
      OpenedHandles := nil;
      EffectiveStdin := '';
      ChargeMemory(EffectiveStdinBytes, False);
      Redirs := nil;
      Words := nil;
      CmdArgs := nil;
      Assignments := nil;
      ChargeMemory(StageArgsBytes, False);
    end;
  end;

  function RunPipeline(const AStart, AEnd: Integer; const AInitialStdin: string;
    const AInitialHasStdin: Boolean): Boolean;
  var
    Cursor, StageStart, StageEnd: Integer;
    IsLastStage: Boolean;
    PipeInputBytes, NextPipeBytes: Int64;
    NextPipeText: string;
  begin
    Result := True;
    StageCount := 0;
    PipeInput := AInitialStdin;
    PipeHasStdin := AInitialHasStdin;
    PipeInputBytes := 0;
    Cursor := AStart;
    try
      while Cursor <= AEnd do
      begin
        PollWork;
        Inc(StageCount);
        if StageCount > DEFAULT_SANDBOX_SHELL_MAX_PIPELINE_STAGES then
          raise ESandboxShellLimitError.Create('shell pipeline stage limit exceeded');
        StageStart := Cursor;
        while (Cursor <= AEnd) and (Tokens[Cursor].Kind <> stkPipe) do
          Inc(Cursor);
        StageEnd := Cursor - 1;
        if StageStart > StageEnd then
        begin
          WriteUsageError(ErrorBuf, FLastExitCode, 'shell',
            'syntax error: unexpected ''|''');
          Exit(False);
        end;
        IsLastStage := Cursor > AEnd;
        if (not IsLastStage) and (Cursor = AEnd) then
        begin
          WriteUsageError(ErrorBuf, FLastExitCode, 'shell',
            'syntax error: trailing ''|''');
          Exit(False);
        end;
        InitBuffer(StageOut);
        InitBuffer(StageErr);
        try
          if not RunStage(StageStart, StageEnd, PipeInput, PipeHasStdin,
            StageOut, StageErr, StageExitCode) then
          begin
            ErrorBuf.Append(StageErr.ToString);
            FLastExitCode := StageExitCode;
            Exit(False);
          end;
          ErrorBuf.Append(StageErr.ToString);
          FLastExitCode := StageExitCode;
          if IsLastStage then
            OutputBuf.Append(StageOut.ToString)
          else
          begin
            NextPipeText := StageOut.ToString;
            NextPipeBytes := Int64(Length(NextPipeText)) * BYTES_PER_CHAR;
            ChargeMemory(NextPipeBytes, True);
            PipeInput := NextPipeText;
            if PipeInputBytes > 0 then
              ChargeMemory(PipeInputBytes, False);
            PipeInputBytes := NextPipeBytes;
            PipeHasStdin := True;
          end;
        finally
          StageErr.Release;
          StageOut.Release;
        end;
        Inc(Cursor);
      end;
    finally
      PipeInput := '';
      if PipeInputBytes > 0 then
        ChargeMemory(PipeInputBytes, False);
    end;
  end;

begin
  Result.ExitCode := SANDBOX_SHELL_EXIT_OK;
  Result.Output := '';
  Result.ErrorOutput := '';

  SavedMaxOutputBytes := FActiveMaxOutputBytes;
  if AOptions.MaxOutputBytes > 0 then
    FActiveMaxOutputBytes := AOptions.MaxOutputBytes
  else if FMaxOutputBytes > 0 then
    FActiveMaxOutputBytes := FMaxOutputBytes
  else
    FActiveMaxOutputBytes := DEFAULT_SANDBOX_SHELL_MAX_OUTPUT_BYTES;

  RestoreCwd := False;
  RestoreEnv := False;
  SavedCwd := FCwd;
  SavedOldCwd := FOldCwd;
  SavedEnv := nil;
  SavedEnvBytes := 0;

  InitBuffer(OutputBuf);
  InitBuffer(ErrorBuf);
  try
    try
      if AOptions.HasCwd then
      begin
        RestoreCwd := True;
        SavedCwd := FCwd;
        SavedOldCwd := FOldCwd;
        if not IsWorkingDirectory(FFs.Normalize(AOptions.Cwd, FCwd),
          Reason) then
        begin
          WriteErrLine(ErrorBuf, 'cd', AOptions.Cwd + ': ' + Reason);
          Result.ExitCode := SANDBOX_SHELL_EXIT_FAILURE;
          Result.ErrorOutput := ErrorBuf.ToString;
          Exit;
        end;
        FCwd := FFs.Normalize(AOptions.Cwd, FCwd);
        FOldCwd := FCwd;
      end;

      if AOptions.HasEnv or (Length(AOptions.Environment) > 0) then
      begin
        SavedEnv := CloneEnvironment(FEnv, SavedEnvBytes);
        RestoreEnv := True;
        ApplyEnvironmentPairs(AOptions.Environment);
      end;

      if not LexShellCommandLine(ACommandLine, FOnWork, Tokens, TokenError) then
      begin
        WriteUsageError(ErrorBuf, FLastExitCode, 'shell',
          'syntax error: ' + TokenError);
        Result.ExitCode := FLastExitCode;
        Result.ErrorOutput := ErrorBuf.ToString;
        Exit;
      end;

      { Reject control-flow keywords before running any stage in the chain so
        multi-line bash scripts never partially execute. }
      TokenIndex := 0;
      ShouldRun := True; { True when next word is a command name position }
      while TokenIndex <= High(Tokens) do
      begin
        PollWork;
        case Tokens[TokenIndex].Kind of
          stkSemi, stkNewline, stkAndIf, stkOrIf, stkPipe:
            ShouldRun := True;
          stkRedirIn, stkRedirOut, stkRedirAppend, stkRedirErrOut,
          stkRedirErrAppend:
            Inc(TokenIndex);
          stkRedirErrToOut, stkRedirOutToErr:;
          stkWord:
            if ShouldRun then
            begin
              if (Length(Tokens[TokenIndex].Parts) = 1) and
                 (not Tokens[TokenIndex].Parts[0].SingleQuoted) and
                 (not Tokens[TokenIndex].Parts[0].DoubleQuoted) and
                 (not Tokens[TokenIndex].Parts[0].Escaped) and
                 IsControlFlowKeyword(Tokens[TokenIndex].Parts[0].Text) then
              begin
                WriteUsageError(ErrorBuf, FLastExitCode, 'shell',
                  Tokens[TokenIndex].Parts[0].Text +
                  ': control-flow scripting is not supported in the sandbox shell');
                Result.ExitCode := FLastExitCode;
                Result.ErrorOutput := ErrorBuf.ToString;
                Exit;
              end;
              if (Length(Tokens[TokenIndex].Parts) = 0) or
                 Tokens[TokenIndex].Parts[0].SingleQuoted or
                 Tokens[TokenIndex].Parts[0].DoubleQuoted or
                 (Pos('=', Tokens[TokenIndex].Parts[0].Text) <= 1) then
                ShouldRun := False;
            end;
        end;
        Inc(TokenIndex);
      end;

      TokenIndex := 0;
      ChainCount := 0;
      ChainOp := scoAlways;
      while TokenIndex <= High(Tokens) do
      begin
        PollWork;
        while (TokenIndex <= High(Tokens)) and
          ((Tokens[TokenIndex].Kind = stkSemi) or
           (Tokens[TokenIndex].Kind = stkNewline)) do
        begin
          if ChainOp <> scoAlways then
          begin
            WriteUsageError(ErrorBuf, FLastExitCode, 'shell',
              'syntax error: unexpected separator after && or ||');
            Result.ExitCode := FLastExitCode;
            Result.Output := OutputBuf.ToString;
            Result.ErrorOutput := ErrorBuf.ToString;
            Exit;
          end;
          Inc(TokenIndex);
        end;
        if TokenIndex > High(Tokens) then
          Break;

        if (Tokens[TokenIndex].Kind = stkAndIf) or
           (Tokens[TokenIndex].Kind = stkOrIf) or
           (Tokens[TokenIndex].Kind = stkPipe) then
        begin
          WriteUsageError(ErrorBuf, FLastExitCode, 'shell',
            'syntax error: unexpected operator');
          Result.ExitCode := FLastExitCode;
          Result.Output := OutputBuf.ToString;
          Result.ErrorOutput := ErrorBuf.ToString;
          Exit;
        end;

        Inc(ChainCount);
        if ChainCount > DEFAULT_SANDBOX_SHELL_MAX_CHAIN_COMMANDS then
          raise ESandboxShellLimitError.Create('shell command chain limit exceeded');

        PipelineTokensStart := TokenIndex;
        while (TokenIndex <= High(Tokens)) and
          (Tokens[TokenIndex].Kind <> stkSemi) and
          (Tokens[TokenIndex].Kind <> stkNewline) and
          (Tokens[TokenIndex].Kind <> stkAndIf) and
          (Tokens[TokenIndex].Kind <> stkOrIf) do
          Inc(TokenIndex);
        PipelineTokensEnd := TokenIndex - 1;

        case ChainOp of
          scoAlways: ShouldRun := True;
          scoAnd: ShouldRun := FLastExitCode = SANDBOX_SHELL_EXIT_OK;
          scoOr: ShouldRun := FLastExitCode <> SANDBOX_SHELL_EXIT_OK;
        else
          ShouldRun := True;
        end;

        if ShouldRun then
        begin
          if not RunPipeline(PipelineTokensStart, PipelineTokensEnd,
            AOptions.Stdin, AOptions.HasStdin) then
          begin
            Result.ExitCode := FLastExitCode;
            Result.Output := OutputBuf.ToString;
            Result.ErrorOutput := ErrorBuf.ToString;
            Exit;
          end;
        end;

        if TokenIndex > High(Tokens) then
          Break;

        case Tokens[TokenIndex].Kind of
          stkAndIf:
            begin
              ChainOp := scoAnd;
              Inc(TokenIndex);
              while (TokenIndex <= High(Tokens)) and
                (Tokens[TokenIndex].Kind = stkNewline) do
                Inc(TokenIndex);
              if TokenIndex > High(Tokens) then
              begin
                WriteUsageError(ErrorBuf, FLastExitCode, 'shell',
                  'syntax error: trailing &&');
                Result.ExitCode := FLastExitCode;
                Result.Output := OutputBuf.ToString;
                Result.ErrorOutput := ErrorBuf.ToString;
                Exit;
              end;
            end;
          stkOrIf:
            begin
              ChainOp := scoOr;
              Inc(TokenIndex);
              while (TokenIndex <= High(Tokens)) and
                (Tokens[TokenIndex].Kind = stkNewline) do
                Inc(TokenIndex);
              if TokenIndex > High(Tokens) then
              begin
                WriteUsageError(ErrorBuf, FLastExitCode, 'shell',
                  'syntax error: trailing ||');
                Result.ExitCode := FLastExitCode;
                Result.Output := OutputBuf.ToString;
                Result.ErrorOutput := ErrorBuf.ToString;
                Exit;
              end;
            end;
          stkSemi, stkNewline:
            begin
              ChainOp := scoAlways;
              Inc(TokenIndex);
            end;
        end;
      end;

      Result.ExitCode := FLastExitCode;
      Result.Output := OutputBuf.ToString;
      Result.ErrorOutput := ErrorBuf.ToString;
    finally
      if RestoreCwd then
      begin
        FCwd := SavedCwd;
        FOldCwd := SavedOldCwd;
      end;
      if RestoreEnv then
        RestoreEnvironment(SavedEnv, SavedEnvBytes);
      FActiveMaxOutputBytes := SavedMaxOutputBytes;
    end;
  finally
    ErrorBuf.Release;
    OutputBuf.Release;
  end;
end;

procedure TSandboxShell.InvokeSubcommand(const ACommand: string;
  const AArgs: TStringArray; const AStdin: string; const AHasStdin: Boolean;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
begin
  ExecuteSimpleCommand(ACommand, AArgs, AStdin, AHasStdin, AOutput, AError,
    AExitCode);
end;

function TSandboxShell.ExecuteSimpleCommand(const ACommand: string;
  const AArgs: TStringArray; const AStdin: string; const AHasStdin: Boolean;
  var AOutput, AError: TSandboxShellBuffer; out AExitCode: Integer): Boolean;
var
  HandlerResult: TExecResult;
  Context: TSandboxShellCommandContext;
begin
  Result := True;
  AExitCode := SANDBOX_SHELL_EXIT_OK;
  PollWork;
  try
    if Assigned(FExecHandler) then
    begin
      HandlerResult := Default(TExecResult);
      Context.WorkingDirectory := FCwd;
      Context.Stdin := AStdin;
      Context.HasStdin := AHasStdin;
      Context.Environment := ExportEnvironmentPairs;
      if FExecHandler(ACommand, AArgs, Context, HandlerResult) then
      begin
        AOutput.Append(HandlerResult.Output);
        AError.Append(HandlerResult.ErrorOutput);
        AExitCode := HandlerResult.ExitCode;
        Exit;
      end;
    end;

    if Assigned(FCommandHandler) then
    begin
      HandlerResult := Default(TExecResult);
      if FCommandHandler(ACommand, AArgs, HandlerResult) then
      begin
        AOutput.Append(HandlerResult.Output);
        AError.Append(HandlerResult.ErrorOutput);
        AExitCode := HandlerResult.ExitCode;
        Exit;
      end;
    end;

    if IsControlFlowKeyword(ACommand) then
    begin
      WriteUsageError(AError, AExitCode, 'shell',
        ACommand + ': control-flow scripting is not supported in the sandbox shell');
      Exit;
    end;

    if ACommand = 'pwd' then
      CmdPwd(AArgs, AOutput, AError, AExitCode)
    else if ACommand = 'cd' then
      CmdCd(AArgs, AOutput, AError, AExitCode)
    else if ACommand = 'ls' then
      CmdLs(AArgs, AOutput, AError, AExitCode)
    else if ACommand = 'mkdir' then
      CmdMkdir(AArgs, AOutput, AError, AExitCode)
    else if ACommand = 'touch' then
      CmdTouch(AArgs, AOutput, AError, AExitCode)
    else if ACommand = 'cat' then
      CmdCat(AArgs, AStdin, AHasStdin, AOutput, AError, AExitCode)
    else if ACommand = 'echo' then
      CmdEcho(AArgs, AOutput, AError, AExitCode)
    else if ACommand = 'printf' then
      CmdPrintf(AArgs, AOutput, AError, AExitCode)
    else if ACommand = 'rm' then
      CmdRm(AArgs, AOutput, AError, AExitCode)
    else if ACommand = 'cp' then
      CmdCp(AArgs, AOutput, AError, AExitCode)
    else if ACommand = 'mv' then
      CmdMv(AArgs, AOutput, AError, AExitCode)
    else if ACommand = 'stat' then
      CmdStat(AArgs, AOutput, AError, AExitCode)
    else if ACommand = 'tree' then
      CmdTree(AArgs, AOutput, AError, AExitCode)
    else if ACommand = 'df' then
      CmdDf(AArgs, AOutput, AError, AExitCode)
    else if ACommand = 'help' then
      CmdHelp(AArgs, AOutput, AError, AExitCode)
    else if (ACommand = 'true') or (ACommand = ':') then
      AExitCode := SANDBOX_SHELL_EXIT_OK
    else if ACommand = 'false' then
      AExitCode := SANDBOX_SHELL_EXIT_FAILURE
    else if ACommand = 'export' then
      CmdExport(AArgs, AOutput, AError, AExitCode)
    else if ACommand = 'unset' then
      CmdUnset(AArgs, AOutput, AError, AExitCode)
    else if (ACommand = 'env') or (ACommand = 'printenv') then
      CmdEnv(AArgs, AOutput, AError, AExitCode)
    else if ACommand = 'basename' then
      CmdBasename(AArgs, AOutput, AError, AExitCode)
    else if ACommand = 'dirname' then
      CmdDirname(AArgs, AOutput, AError, AExitCode)
    else if ACommand = 'tee' then
      CmdTee(AArgs, AStdin, AHasStdin, AOutput, AError, AExitCode)
    else if (ACommand = 'test') or (ACommand = '[') then
      CmdTest(ACommand, AArgs, AOutput, AError, AExitCode)
    else if ACommand = 'head' then
      ExecHeadCommand(Self, AArgs, AStdin, AHasStdin, AOutput, AError, AExitCode)
    else if ACommand = 'tail' then
      ExecTailCommand(Self, AArgs, AStdin, AHasStdin, AOutput, AError, AExitCode)
    else if ACommand = 'wc' then
      ExecWcCommand(Self, AArgs, AStdin, AHasStdin, AOutput, AError, AExitCode)
    else if ACommand = 'sort' then
      ExecSortCommand(Self, AArgs, AStdin, AHasStdin, AOutput, AError, AExitCode)
    else if ACommand = 'uniq' then
      ExecUniqCommand(Self, AArgs, AStdin, AHasStdin, AOutput, AError, AExitCode)
    else if ACommand = 'cut' then
      ExecCutCommand(Self, AArgs, AStdin, AHasStdin, AOutput, AError, AExitCode)
    else if ACommand = 'tr' then
      ExecTrCommand(Self, AArgs, AStdin, AHasStdin, AOutput, AError, AExitCode)
    else if ACommand = 'xargs' then
      ExecXargsCommand(Self, AArgs, AStdin, AHasStdin, AOutput, AError, AExitCode)
    else if ACommand = 'find' then
      ExecFindCommand(Self, AArgs, AOutput, AError, AExitCode)
    else if ACommand = 'sed' then
      ExecSedCommand(Self, AArgs, AStdin, AHasStdin, AOutput, AError, AExitCode)
    else if ACommand = 'grep' then
      ExecGrepCommand(Self, AArgs, AStdin, AHasStdin, AOutput, AError, AExitCode)
    else
    begin
      WriteErrLine(AError, ACommand,
        'command not found (sandboxed shell - host commands are unreachable)');
      AExitCode := SANDBOX_SHELL_EXIT_UNKNOWN_COMMAND;
    end;
  except
    on E: ESandboxFsError do
    begin
      WriteErrLine(AError, ACommand, E.Message);
      AExitCode := SANDBOX_SHELL_EXIT_FAILURE;
    end;
  end;
end;

{ Builtins }

procedure TSandboxShell.CmdPwd(const AArgs: TStringArray;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  Flags: string;
  Positional: TStringArray;
begin
  if not SplitFlags('pwd', AArgs, 'LP', Flags, Positional, AError, AExitCode) then
    Exit;
  if Length(Positional) > 0 then
  begin
    WriteUsageError(AError, AExitCode, 'pwd', 'takes no arguments');
    Exit;
  end;
  AOutput.AppendLine(FCwd);
end;

function TSandboxShell.IsWorkingDirectory(const APath: string;
  out AReason: string): Boolean;
begin
  AReason := 'not a directory';
  try
    Result := FFs.Stat(APath).Kind = nkDirectory;
  except
    on E: ESandboxFsNotFound do
    begin
      AReason := 'no such file or directory';
      Result := False;
    end;
    on E: ESandboxFsNotADirectory do
      Result := False;
  end;
end;

procedure TSandboxShell.CmdCd(const AArgs: TStringArray;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  Reason, Target: string;
begin
  if Length(AArgs) > 1 then
  begin
    WriteUsageError(AError, AExitCode, 'cd', 'too many arguments');
    Exit;
  end;
  if Length(AArgs) = 0 then
    Target := '/'
  else if AArgs[0] = '-' then
  begin
    Target := FOldCwd;
    AOutput.AppendLine(Target);
  end
  else
    Target := FFs.Normalize(AArgs[0], FCwd);
  if not IsWorkingDirectory(Target, Reason) then
  begin
    WriteErrLine(AError, 'cd', Target + ': ' + Reason);
    AExitCode := SANDBOX_SHELL_EXIT_FAILURE;
    Exit;
  end;
  FOldCwd := FCwd;
  FCwd := Target;
end;

function TSandboxShell.FormatEntry(const AStat: TSandboxFsStat;
  const ALong: Boolean): string;
var
  DisplayName, KindChar: string;
  Fmt: TFormatSettings;
begin
  DisplayName := AStat.Name;
  if AStat.Kind = nkDirectory then
    DisplayName := DisplayName + '/';
  if not ALong then
    Exit(DisplayName);
  if AStat.Kind = nkDirectory then
    KindChar := 'd'
  else
    KindChar := '-';
  Fmt := CreateInvariantFormatSettings;
  Result := Format('%s %10d  %s  %s', [KindChar, AStat.Size,
    FormatDateTime('yyyy-mm-dd hh:nn', AStat.ModifiedAt, Fmt),
    DisplayName], Fmt);
end;

procedure TSandboxShell.ListDirectory(var AOutput, AError: TSandboxShellBuffer;
  const APath: string; const ALong, AShowAll, AShowAlmostAll, ARecursive,
  APrintHeader: Boolean; var AFirstBlock: Boolean; const ADepth: Integer;
  var AExitCode: Integer);
var
  Entries: TSandboxFsStatArray;
  SortedIndices: array of Integer;
  Index, Inner, SwapTmp: Integer;
  Entry: TSandboxFsStat;
  DotStat: TSandboxFsStat;
  ShowHidden: Boolean;
begin
  PollWork;
  if ADepth > DEFAULT_SANDBOX_SHELL_MAX_TREE_DEPTH then
    raise ESandboxShellLimitError.Create('directory recursion limit exceeded');

  ShowHidden := AShowAll or AShowAlmostAll;
  if APrintHeader then
  begin
    if not AFirstBlock then
      AOutput.AppendLine('');
    AOutput.AppendLine(APath + ':');
  end;
  AFirstBlock := False;

  if AShowAll then
  begin
    DotStat := FFs.Stat(APath);
    DotStat.Name := '.';
    AOutput.AppendLine(FormatEntry(DotStat, ALong));
    DotStat := FFs.Stat(FFs.Normalize('..', APath));
    DotStat.Name := '..';
    AOutput.AppendLine(FormatEntry(DotStat, ALong));
  end;

  Entries := FFs.List(APath);
  SetLength(SortedIndices, Length(Entries));
  for Index := 0 to High(Entries) do
    SortedIndices[Index] := Index;
  { Insertion sort in deterministic UTF-16 code-unit order. }
  for Index := 1 to High(SortedIndices) do
  begin
    PollWork;
    SwapTmp := SortedIndices[Index];
    Inner := Index - 1;
    while (Inner >= 0) and
      (CompareSandboxPaths(Entries[SortedIndices[Inner]].Name,
        Entries[SwapTmp].Name) > 0) do
    begin
      SortedIndices[Inner + 1] := SortedIndices[Inner];
      Dec(Inner);
    end;
    SortedIndices[Inner + 1] := SwapTmp;
  end;

  for Index := 0 to High(SortedIndices) do
  begin
    PollWork;
    Entry := Entries[SortedIndices[Index]];
    if (not ShowHidden) and (Length(Entry.Name) > 0) and (Entry.Name[1] = '.') then
      Continue;
    AOutput.AppendLine(FormatEntry(Entry, ALong));
  end;

  if ARecursive then
  begin
    for Index := 0 to High(SortedIndices) do
    begin
      PollWork;
      Entry := Entries[SortedIndices[Index]];
      if (not ShowHidden) and (Length(Entry.Name) > 0) and (Entry.Name[1] = '.') then
        Continue;
      if Entry.Kind = nkDirectory then
        ListDirectory(AOutput, AError, Entry.Path, ALong, AShowAll,
          AShowAlmostAll, True, True, AFirstBlock, ADepth + 1, AExitCode);
    end;
  end;
end;

procedure TSandboxShell.CmdLs(const AArgs: TStringArray;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  Flags: string;
  Paths: TStringArray;
  LongMode, ShowAll, ShowAlmostAll, Recursive, Header, FirstBlock: Boolean;
  Index: Integer;
  Target: string;
  Info: TSandboxFsStat;
begin
  if not SplitFlags('ls', AArgs, 'laA1R', Flags, Paths, AError, AExitCode) then
    Exit;
  LongMode := Pos('l', Flags) > 0;
  ShowAll := Pos('a', Flags) > 0;
  ShowAlmostAll := Pos('A', Flags) > 0;
  Recursive := Pos('R', Flags) > 0;
  if Length(Paths) = 0 then
  begin
    SetLength(Paths, 1);
    Paths[0] := FCwd;
  end;
  Header := (Length(Paths) > 1) or Recursive;
  FirstBlock := True;
  for Index := 0 to High(Paths) do
  begin
    PollWork;
    Target := FFs.Normalize(Paths[Index], FCwd);
    try
      Info := FFs.Stat(Target);
    except
      on E: ESandboxFsError do
      begin
        WriteErrLine(AError, 'ls', E.Message);
        AExitCode := SANDBOX_SHELL_EXIT_FAILURE;
        Continue;
      end;
    end;
    if Info.Kind = nkFile then
    begin
      Info.Name := Paths[Index];
      AOutput.AppendLine(FormatEntry(Info, LongMode));
      FirstBlock := False;
      Continue;
    end;
    ListDirectory(AOutput, AError, Target, LongMode, ShowAll, ShowAlmostAll,
      Recursive, Header, FirstBlock, 0, AExitCode);
  end;
end;

procedure TSandboxShell.CmdMkdir(const AArgs: TStringArray;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  Flags: string;
  Paths: TStringArray;
  Index: Integer;
begin
  if not SplitFlags('mkdir', AArgs, 'p', Flags, Paths, AError, AExitCode) then
    Exit;
  if Length(Paths) = 0 then
  begin
    WriteUsageError(AError, AExitCode, 'mkdir', 'missing operand');
    Exit;
  end;
  for Index := 0 to High(Paths) do
  begin
    PollWork;
    try
      FFs.MakeDirectory(FFs.Normalize(Paths[Index], FCwd),
        Pos('p', Flags) > 0);
    except
      on E: ESandboxFsError do
      begin
        WriteErrLine(AError, 'mkdir', E.Message);
        AExitCode := SANDBOX_SHELL_EXIT_FAILURE;
      end;
    end;
  end;
end;

procedure TSandboxShell.CmdTouch(const AArgs: TStringArray;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  Index: Integer;
begin
  if Length(AArgs) = 0 then
  begin
    WriteUsageError(AError, AExitCode, 'touch', 'missing operand');
    Exit;
  end;
  for Index := 0 to High(AArgs) do
  begin
    PollWork;
    try
      FFs.Touch(FFs.Normalize(AArgs[Index], FCwd));
    except
      on E: ESandboxFsError do
      begin
        WriteErrLine(AError, 'touch', E.Message);
        AExitCode := SANDBOX_SHELL_EXIT_FAILURE;
      end;
    end;
  end;
end;

procedure TSandboxShell.CmdCat(const AArgs: TStringArray; const AStdin: string;
  const AHasStdin: Boolean; var AOutput, AError: TSandboxShellBuffer;
  var AExitCode: Integer);
var
  Flags: string;
  Files: TStringArray;
  NumberLines: Boolean;
  LineNum: Integer;
  Index: Integer;
  Content: string;
  IsBinary: Boolean;
  ContentBytes: Int64;

  procedure EmitContent(const AText: string);
  var
    CharIndex, StartPos: Integer;
    Fmt: TFormatSettings;
  begin
    if not NumberLines then
    begin
      AOutput.Append(AText);
      Exit;
    end;
    Fmt := CreateInvariantFormatSettings;
    StartPos := 1;
    CharIndex := 1;
    while CharIndex <= Length(AText) do
    begin
      if (CharIndex and 4095) = 0 then
        PollWork;
      if AText[CharIndex] = #10 then
      begin
        Inc(LineNum);
        AOutput.Append(Format('%6d'#9, [LineNum], Fmt));
        AOutput.Append(Copy(AText, StartPos, CharIndex - StartPos + 1));
        StartPos := CharIndex + 1;
      end;
      Inc(CharIndex);
    end;
    if StartPos <= Length(AText) then
    begin
      Inc(LineNum);
      AOutput.Append(Format('%6d'#9, [LineNum], Fmt));
      AOutput.Append(Copy(AText, StartPos, Length(AText) - StartPos + 1));
    end;
  end;

begin
  if not SplitFlags('cat', AArgs, 'n', Flags, Files, AError, AExitCode) then
    Exit;
  NumberLines := Pos('n', Flags) > 0;
  LineNum := 0;
  if Length(Files) = 0 then
  begin
    if AHasStdin then
      EmitContent(AStdin)
    else
      WriteUsageError(AError, AExitCode, 'cat', 'missing operand');
    Exit;
  end;
  for Index := 0 to High(Files) do
  begin
    PollWork;
    if Files[Index] = '-' then
    begin
      if AHasStdin then
        EmitContent(AStdin);
      Continue;
    end;
    if Files[Index] = DEV_NULL_PATH then
      Continue;
    try
      ContentBytes := 0;
      ReadFileTextBounded(Files[Index], Content, IsBinary, ContentBytes);
      try
        EmitContent(Content);
      finally
        Content := '';
        ChargeMemory(ContentBytes, False);
      end;
    except
      on E: ESandboxFsError do
      begin
        WriteErrLine(AError, 'cat', E.Message);
        AExitCode := SANDBOX_SHELL_EXIT_FAILURE;
      end;
    end;
  end;
end;

procedure TSandboxShell.CmdEcho(const AArgs: TStringArray;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  NoNewline, InterpretEscapes: Boolean;
  Index, CharIndex, WordStart: Integer;
  Arg, WordText: string;
  FlagIndex: Integer;
  ValidFlagArg: Boolean;
begin
  NoNewline := False;
  InterpretEscapes := False;
  WordStart := 0;
  while WordStart <= High(AArgs) do
  begin
    Arg := AArgs[WordStart];
    if (Length(Arg) >= 2) and (Arg[1] = '-') then
    begin
      ValidFlagArg := True;
      for FlagIndex := 2 to Length(Arg) do
        case Arg[FlagIndex] of
          'n', 'e', 'E':;
        else
          ValidFlagArg := False;
          Break;
        end;
      if not ValidFlagArg then
        Break;
      for FlagIndex := 2 to Length(Arg) do
        case Arg[FlagIndex] of
          'n': NoNewline := True;
          'e': InterpretEscapes := True;
          'E': InterpretEscapes := False;
        end;
      Inc(WordStart);
    end
    else
      Break;
  end;

  for Index := WordStart to High(AArgs) do
  begin
    PollWork;
    if Index > WordStart then
      AOutput.AppendChar(' ');
    WordText := AArgs[Index];
    if not InterpretEscapes then
      AOutput.Append(WordText)
    else
    begin
      CharIndex := 1;
      while CharIndex <= Length(WordText) do
      begin
        if (WordText[CharIndex] = '\') and (CharIndex < Length(WordText)) then
        begin
          Inc(CharIndex);
          case WordText[CharIndex] of
            'n': AOutput.AppendChar(#10);
            't': AOutput.AppendChar(#9);
            'r': AOutput.AppendChar(#13);
            '\': AOutput.AppendChar('\');
            'c': Exit;
          else
            AOutput.AppendChar('\');
            AOutput.AppendChar(WordText[CharIndex]);
          end;
        end
        else
          AOutput.AppendChar(WordText[CharIndex]);
        Inc(CharIndex);
      end;
    end;
  end;
  if not NoNewline then
    AOutput.AppendChar(#10);
end;

procedure TSandboxShell.CmdPrintf(const AArgs: TStringArray;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  FormatStr, Spec, ArgStr, Formatted: string;
  ArgCursor, FmtIndex, FmtLen, Width, Prec: Integer;
  LeftAlign, ZeroPad, HasPrec, ConsumedArg: Boolean;
  IntVal: Int64;
  FloatVal: Double;
  InvFmt: TFormatSettings;

  function NextArg: string;
  begin
    if ArgCursor <= High(AArgs) then
    begin
      Result := AArgs[ArgCursor];
      Inc(ArgCursor);
      ConsumedArg := True;
    end
    else
      Result := '';
  end;

  function PadString(const AText: string; const AWidth: Integer;
    const ALeft, AZero: Boolean): string;
  var
    PadLen: Integer;
    PadChar: Char;
  begin
    if AWidth <= Length(AText) then
      Exit(AText);
    PadLen := AWidth - Length(AText);
    if AZero and (not ALeft) then
      PadChar := '0'
    else
      PadChar := ' ';
    if ALeft then
      Result := AText + StringOfChar(PadChar, PadLen)
    else
      Result := StringOfChar(PadChar, PadLen) + AText;
  end;

begin
  if Length(AArgs) = 0 then
  begin
    WriteUsageError(AError, AExitCode, 'printf', 'missing format operand');
    Exit;
  end;
  FormatStr := AArgs[0];
  FmtLen := Length(FormatStr);
  ArgCursor := 1;
  InvFmt := CreateInvariantFormatSettings;

  repeat
    ConsumedArg := False;
    FmtIndex := 1;
    while FmtIndex <= FmtLen do
    begin
      PollWork;
      if FormatStr[FmtIndex] = '\' then
      begin
        if FmtIndex < FmtLen then
        begin
          Inc(FmtIndex);
          case FormatStr[FmtIndex] of
            'n': AOutput.AppendChar(#10);
            't': AOutput.AppendChar(#9);
            'r': AOutput.AppendChar(#13);
            '\': AOutput.AppendChar('\');
            '"': AOutput.AppendChar('"');
            '''': AOutput.AppendChar('''');
          else
            AOutput.AppendChar('\');
            AOutput.AppendChar(FormatStr[FmtIndex]);
          end;
        end
        else
          AOutput.AppendChar('\');
        Inc(FmtIndex);
        Continue;
      end;

      if FormatStr[FmtIndex] = '%' then
      begin
        if (FmtIndex < FmtLen) and (FormatStr[FmtIndex + 1] = '%') then
        begin
          AOutput.AppendChar('%');
          Inc(FmtIndex, 2);
          Continue;
        end;
        Inc(FmtIndex);
        LeftAlign := False;
        ZeroPad := False;
        Width := 0;
        Prec := -1;
        HasPrec := False;
        while (FmtIndex <= FmtLen) and
          ((FormatStr[FmtIndex] = '-') or (FormatStr[FmtIndex] = '0') or
           (FormatStr[FmtIndex] = '+') or (FormatStr[FmtIndex] = ' ')) do
        begin
          if FormatStr[FmtIndex] = '-' then
            LeftAlign := True
          else if FormatStr[FmtIndex] = '0' then
            ZeroPad := True;
          Inc(FmtIndex);
        end;
        while (FmtIndex <= FmtLen) and IsAsciiDigit(FormatStr[FmtIndex]) do
        begin
          Width := Width * 10 + (Ord(FormatStr[FmtIndex]) - Ord('0'));
          if Width > 65536 then
            raise ESandboxShellLimitError.Create('printf field width too large');
          Inc(FmtIndex);
        end;
        if (FmtIndex <= FmtLen) and (FormatStr[FmtIndex] = '.') then
        begin
          HasPrec := True;
          Prec := 0;
          Inc(FmtIndex);
          while (FmtIndex <= FmtLen) and IsAsciiDigit(FormatStr[FmtIndex]) do
          begin
            Prec := Prec * 10 + (Ord(FormatStr[FmtIndex]) - Ord('0'));
            if Prec > 65536 then
              raise ESandboxShellLimitError.Create('printf precision too large');
            Inc(FmtIndex);
          end;
        end;
        if FmtIndex > FmtLen then
          Break;
        Spec := FormatStr[FmtIndex];
        Inc(FmtIndex);
        case Spec[1] of
          's':
            begin
              ArgStr := NextArg;
              if HasPrec and (Prec < Length(ArgStr)) then
                ArgStr := Copy(ArgStr, 1, Prec);
              AOutput.Append(PadString(ArgStr, Width, LeftAlign, False));
            end;
          'c':
            begin
              ArgStr := NextArg;
              ArgStr := Copy(ArgStr, 1, CodePointSequenceLengthAt(ArgStr, 1));
              AOutput.Append(PadString(ArgStr, Width, LeftAlign, False));
            end;
          'd', 'i', 'u':
            begin
              ArgStr := NextArg;
              if not TryParseInt64Strict(ArgStr, IntVal) then
                IntVal := 0;
              Formatted := IntegerToString(IntVal);
              AOutput.Append(PadString(Formatted, Width, LeftAlign, ZeroPad));
            end;
          'x', 'X':
            begin
              ArgStr := NextArg;
              if not TryParseInt64Strict(ArgStr, IntVal) then
                IntVal := 0;
              Formatted := IntToHex(IntVal, 1);
              if Spec[1] = 'x' then
                Formatted := AsciiLowerString(Formatted);
              AOutput.Append(PadString(Formatted, Width, LeftAlign, ZeroPad));
            end;
          'f':
            begin
              ArgStr := NextArg;
              if not TryStrToFloat(Trim(ArgStr), FloatVal, InvFmt) then
                FloatVal := 0.0;
              if not HasPrec then
                Prec := 6;
              Formatted := Format('%.' + IntegerToString(Prec) + 'f',
                [FloatVal], InvFmt);
              AOutput.Append(PadString(Formatted, Width, LeftAlign, ZeroPad));
            end;
        else
          AOutput.Append('%' + Spec);
        end;
        Continue;
      end;

      AOutput.AppendChar(FormatStr[FmtIndex]);
      Inc(FmtIndex);
    end;
  until (ArgCursor > High(AArgs)) or (not ConsumedArg);
end;

procedure TSandboxShell.CmdRm(const AArgs: TStringArray;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  Flags: string;
  Paths: TStringArray;
  Recursive, Force: Boolean;
  Index: Integer;
  Path: string;
begin
  if not SplitFlags('rm', AArgs, 'rRf', Flags, Paths, AError, AExitCode) then
    Exit;
  Recursive := (Pos('r', Flags) > 0) or (Pos('R', Flags) > 0);
  Force := Pos('f', Flags) > 0;
  if Length(Paths) = 0 then
  begin
    if not Force then
      WriteUsageError(AError, AExitCode, 'rm', 'missing operand');
    Exit;
  end;
  for Index := 0 to High(Paths) do
  begin
    PollWork;
    try
      Path := FFs.Normalize(Paths[Index], FCwd);
      if not Recursive and FFs.IsDirectory(Path) then
        raise ESandboxFsIsADirectory.CreateFmt('%s: is a directory',
          [Path]);
      FFs.DeletePath(Path, Recursive);
    except
      on E: ESandboxFsError do
        { -f passes over what is not there, a path below a file included, as
          GNU rm does. }
        if not (Force and ((E is ESandboxFsNotFound) or
          (E is ESandboxFsNotADirectory))) then
        begin
          WriteErrLine(AError, 'rm', E.Message);
          AExitCode := SANDBOX_SHELL_EXIT_FAILURE;
        end;
    end;
  end;
end;

procedure TSandboxShell.EnsureOtherFile(const ASource, ATarget: string);
begin
  if (ASource = ATarget) and FFs.Exists(ASource) then
    raise ESandboxFsExists.CreateFmt('%s and %s are the same file',
      [ASource, ATarget]);
end;

procedure TSandboxShell.CopyOnto(const ASource, ATarget: string;
  const ARecursive: Boolean; var AError: TSandboxShellBuffer;
  var AExitCode: Integer);
var
  { The copies left to do, the next one last, rather than a call for each: a
    deep tree would run out of the native stack. }
  Sources, Targets: TStringArray;
  Source, Target: string;
  Entries: TSandboxFsStatArray;
  Count, Index: Integer;
begin
  Sources := [ASource];
  Targets := [ATarget];
  Count := 1;
  while Count > 0 do
  begin
    PollWork;
    Dec(Count);
    Source := Sources[Count];
    Target := Targets[Count];
    try
      EnsureOtherFile(Source, Target);
      if not FFs.IsDirectory(Target) or
        (FFs.IsDirectory(Source) and not ARecursive) then
      begin
        FFs.CopyPath(Source, Target, ARecursive);
        Continue;
      end;
      if FFs.Stat(Source).Kind = nkFile then
        raise ESandboxFsIsADirectory.CreateFmt('%s: is a directory',
          [Target]);
      if Pos(SandboxJoinPath(Source, ''), Target + '/') = 1 then
        raise ESandboxFsInvalidPath.CreateFmt(
          '%s: cannot copy a directory into itself', [Source]);
      Entries := FFs.List(Source);
    except
      on E: ESandboxFsError do
      begin
        WriteErrLine(AError, 'cp', E.Message);
        AExitCode := SANDBOX_SHELL_EXIT_FAILURE;
        Continue;
      end;
    end;
    if Count + Length(Entries) > Length(Sources) then
    begin
      SetLength(Sources, 2 * (Count + Length(Entries)));
      SetLength(Targets, Length(Sources));
    end;
    for Index := High(Entries) downto 0 do
    begin
      Sources[Count] := Entries[Index].Path;
      Targets[Count] := SandboxJoinPath(Target, Entries[Index].Name);
      Inc(Count);
    end;
  end;
end;

procedure TSandboxShell.CmdCp(const AArgs: TStringArray;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  Flags: string;
  Paths: TStringArray;
  Recursive: Boolean;
  Index: Integer;
  DestNorm, SrcNorm, LeafName, TargetPath: string;
  DestIsDir: Boolean;
begin
  if not SplitFlags('cp', AArgs, 'rRf', Flags, Paths, AError, AExitCode) then
    Exit;
  Recursive := (Pos('r', Flags) > 0) or (Pos('R', Flags) > 0);
  if Length(Paths) < 2 then
  begin
    WriteUsageError(AError, AExitCode, 'cp',
      'expected: cp [-r] [-f] <source>... <dest>');
    Exit;
  end;
  DestNorm := FFs.Normalize(Paths[High(Paths)], FCwd);
  DestIsDir := FFs.IsDirectory(DestNorm);
  if (Length(Paths) > 2) and (not DestIsDir) then
  begin
    WriteErrLine(AError, 'cp', DestNorm + ': target is not a directory');
    AExitCode := SANDBOX_SHELL_EXIT_FAILURE;
    Exit;
  end;
  for Index := 0 to High(Paths) - 1 do
  begin
    PollWork;
    SrcNorm := FFs.Normalize(Paths[Index], FCwd);
    if DestIsDir then
    begin
      LeafName := Copy(SrcNorm, LastCharIndex('/', SrcNorm) + 1, MaxInt);
      TargetPath := FFs.Normalize(LeafName, DestNorm);
    end
    else
      TargetPath := DestNorm;
    CopyOnto(SrcNorm, TargetPath, Recursive, AError, AExitCode);
  end;
end;

procedure TSandboxShell.CmdMv(const AArgs: TStringArray;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  Flags: string;
  Paths: TStringArray;
  Index: Integer;
  DestNorm, SrcNorm, LeafName, TargetPath: string;
  DestIsDir: Boolean;
begin
  if not SplitFlags('mv', AArgs, 'f', Flags, Paths, AError, AExitCode) then
    Exit;
  if Length(Paths) < 2 then
  begin
    WriteUsageError(AError, AExitCode, 'mv',
      'expected: mv [-f] <source>... <dest>');
    Exit;
  end;
  DestNorm := FFs.Normalize(Paths[High(Paths)], FCwd);
  DestIsDir := FFs.IsDirectory(DestNorm);
  if (Length(Paths) > 2) and (not DestIsDir) then
  begin
    WriteErrLine(AError, 'mv', DestNorm + ': target is not a directory');
    AExitCode := SANDBOX_SHELL_EXIT_FAILURE;
    Exit;
  end;
  for Index := 0 to High(Paths) - 1 do
  begin
    PollWork;
    SrcNorm := FFs.Normalize(Paths[Index], FCwd);
    if DestIsDir then
    begin
      LeafName := Copy(SrcNorm, LastCharIndex('/', SrcNorm) + 1, MaxInt);
      TargetPath := FFs.Normalize(LeafName, DestNorm);
    end
    else
      TargetPath := DestNorm;
    try
      EnsureOtherFile(SrcNorm, TargetPath);
      FFs.RenamePath(SrcNorm, TargetPath);
    except
      on E: ESandboxFsError do
      begin
        WriteErrLine(AError, 'mv', E.Message);
        AExitCode := SANDBOX_SHELL_EXIT_FAILURE;
      end;
    end;
  end;
end;

procedure TSandboxShell.CmdStat(const AArgs: TStringArray;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  Info: TSandboxFsStat;
  SizeText: string;
  Index: Integer;
  Fmt: TFormatSettings;
begin
  if Length(AArgs) = 0 then
  begin
    WriteUsageError(AError, AExitCode, 'stat', 'expected: stat <path>...');
    Exit;
  end;
  Fmt := CreateInvariantFormatSettings;
  for Index := 0 to High(AArgs) do
  begin
    PollWork;
    try
      Info := FFs.Stat(FFs.Normalize(AArgs[Index], FCwd));
    except
      on E: ESandboxFsError do
      begin
        WriteErrLine(AError, 'stat', E.Message);
        AExitCode := SANDBOX_SHELL_EXIT_FAILURE;
        Continue;
      end;
    end;
    if Info.Kind = nkDirectory then
      SizeText := Format('%d entries', [Info.Size], Fmt)
    else
      SizeText := SandboxHumanBytes(Info.Size);
    AOutput.AppendLine('path:     ' + Info.Path);
    AOutput.AppendLine('kind:     ' + SandboxFsKindName(Info.Kind));
    AOutput.AppendLine('size:     ' + SizeText);
    AOutput.AppendLine('modified: ' +
      FormatDateTime('yyyy-mm-dd hh:nn:ss', Info.ModifiedAt, Fmt));
  end;
end;

procedure TSandboxShell.AppendTree(var AOutput: TSandboxShellBuffer;
  const APath, APrefix: string; const AShowHidden: Boolean;
  const ADepth, AMaxDepth: Integer);
var
  Entries: TSandboxFsStatArray;
  Filtered: TSandboxFsStatArray;
  FilteredCount, Index, Inner: Integer;
  SwapStat: TSandboxFsStat;
  IsLast: Boolean;
  Connector, ChildPrefix, DisplayName: string;
begin
  PollWork;
  if (ADepth >= AMaxDepth) or (ADepth >= DEFAULT_SANDBOX_SHELL_MAX_TREE_DEPTH) then
    Exit;
  Entries := FFs.List(APath);
  SetLength(Filtered, Length(Entries));
  FilteredCount := 0;
  for Index := 0 to High(Entries) do
  begin
    if (not AShowHidden) and (Length(Entries[Index].Name) > 0) and
      (Entries[Index].Name[1] = '.') then
      Continue;
    Filtered[FilteredCount] := Entries[Index];
    Inc(FilteredCount);
  end;
  SetLength(Filtered, FilteredCount);
  for Index := 1 to High(Filtered) do
  begin
    PollWork;
    SwapStat := Filtered[Index];
    Inner := Index - 1;
    while (Inner >= 0) and
      (CompareSandboxPaths(Filtered[Inner].Name, SwapStat.Name) > 0) do
    begin
      Filtered[Inner + 1] := Filtered[Inner];
      Dec(Inner);
    end;
    Filtered[Inner + 1] := SwapStat;
  end;

  for Index := 0 to High(Filtered) do
  begin
    PollWork;
    IsLast := Index = High(Filtered);
    if IsLast then
    begin
      Connector := '`-- ';
      ChildPrefix := APrefix + '    ';
    end
    else
    begin
      Connector := '|-- ';
      ChildPrefix := APrefix + '|   ';
    end;
    DisplayName := Filtered[Index].Name;
    if Filtered[Index].Kind = nkDirectory then
      DisplayName := DisplayName + '/';
    AOutput.AppendLine(APrefix + Connector + DisplayName);
    if Filtered[Index].Kind = nkDirectory then
      AppendTree(AOutput, Filtered[Index].Path, ChildPrefix, AShowHidden,
        ADepth + 1, AMaxDepth);
  end;
end;

procedure TSandboxShell.CmdTree(const AArgs: TStringArray;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  Index: Integer;
  ShowHidden: Boolean;
  MaxDepth: Integer;
  ParsedDepth: Int64;
  Target: string;
  HasTarget: Boolean;
begin
  ShowHidden := False;
  MaxDepth := DEFAULT_SANDBOX_SHELL_MAX_TREE_DEPTH;
  HasTarget := False;
  Target := FCwd;
  Index := 0;
  while Index <= High(AArgs) do
  begin
    if AArgs[Index] = '-a' then
      ShowHidden := True
    else if AArgs[Index] = '-L' then
    begin
      Inc(Index);
      if (Index > High(AArgs)) or
         (not TryParseInt64Strict(AArgs[Index], ParsedDepth)) or
         (ParsedDepth < 1) then
      begin
        WriteUsageError(AError, AExitCode, 'tree',
          '-L requires a positive integer depth');
        Exit;
      end;
      if ParsedDepth < MaxDepth then
        MaxDepth := Integer(ParsedDepth);
    end
    else if (Length(AArgs[Index]) > 1) and (AArgs[Index][1] = '-') then
    begin
      WriteUsageError(AError, AExitCode, 'tree',
        'unknown option ' + AArgs[Index]);
      Exit;
    end
    else if not HasTarget then
    begin
      Target := FFs.Normalize(AArgs[Index], FCwd);
      HasTarget := True;
    end
    else
    begin
      WriteUsageError(AError, AExitCode, 'tree',
        'expected: tree [-a] [-L depth] [path]');
      Exit;
    end;
    Inc(Index);
  end;
  if not FFs.IsDirectory(Target) then
  begin
    WriteErrLine(AError, 'tree', Target + ': not a directory');
    AExitCode := SANDBOX_SHELL_EXIT_FAILURE;
    Exit;
  end;
  AOutput.AppendLine(Target);
  AppendTree(AOutput, Target, '', ShowHidden, 0, MaxDepth);
end;

procedure TSandboxShell.CmdDf(const AArgs: TStringArray;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  Fmt: TFormatSettings;
begin
  if Length(AArgs) > 0 then
  begin
    WriteUsageError(AError, AExitCode, 'df', 'takes no arguments');
    Exit;
  end;
  Fmt := CreateInvariantFormatSettings;
  AOutput.AppendLine('used:  ' + SandboxHumanBytes(FFs.UsedBytes));
  if FFs.QuotaBytes > 0 then
    AOutput.AppendLine(Format('quota: %s (%.1f%% used)',
      [SandboxHumanBytes(FFs.QuotaBytes),
      FFs.UsedBytes * 100.0 / FFs.QuotaBytes], Fmt))
  else
    AOutput.AppendLine('quota: unlimited');
  AOutput.AppendLine(Format('nodes: %d', [FFs.NodeCount], Fmt));
end;

procedure TSandboxShell.CmdHelp(const AArgs: TStringArray;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
begin
  AOutput.AppendLine('Sandboxed shell builtins:');
  AOutput.AppendLine('  pwd, cd, ls [-laA1R], mkdir [-p], touch, cat [-n]');
  AOutput.AppendLine('  echo [-ne], printf, rm [-rf], cp [-rf], mv [-f]');
  AOutput.AppendLine('  stat, tree [-a -L N], df, true, false, test / [');
  AOutput.AppendLine('  export, unset, env, basename, dirname, tee [-a]');
  AOutput.AppendLine('  head, tail, wc, sort, uniq, cut, tr, xargs');
  AOutput.AppendLine('  find, sed, grep, help');
  AOutput.AppendLine('Syntax: | && || ; > >> 2> 2>> 2>&1 < /dev/null $VAR $? globs');
end;

procedure TSandboxShell.CmdExport(const AArgs: TStringArray;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  Index: Integer;
  VarName, VarVal: string;
begin
  if Length(AArgs) = 0 then
  begin
    CmdEnv(AArgs, AOutput, AError, AExitCode);
    Exit;
  end;
  for Index := 0 to High(AArgs) do
  begin
    if SplitAssignmentWord(AArgs[Index], VarName, VarVal) then
      SetEnvironmentVariable(VarName, VarVal)
    else if IsValidShellVariableName(AArgs[Index]) then
    begin
      if not FEnv.ContainsKey(AArgs[Index]) then
        SetEnvironmentVariable(AArgs[Index], '');
    end
    else
    begin
      WriteUsageError(AError, AExitCode, 'export',
        'not a valid identifier: ' + AArgs[Index]);
      Exit;
    end;
  end;
end;

procedure TSandboxShell.CmdUnset(const AArgs: TStringArray;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  Index: Integer;
begin
  for Index := 0 to High(AArgs) do
  begin
    if not IsValidShellVariableName(AArgs[Index]) then
    begin
      WriteUsageError(AError, AExitCode, 'unset',
        'not a valid identifier: ' + AArgs[Index]);
      Exit;
    end;
    UnsetEnvironmentVariable(AArgs[Index]);
  end;
end;

procedure TSandboxShell.CmdEnv(const AArgs: TStringArray;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  Keys: TStringArray;
  Pair: TSandboxShellEnvironment.TKeyValuePair;
  Count, Index: Integer;
  Val: string;
begin
  if Length(AArgs) > 0 then
  begin
    for Index := 0 to High(AArgs) do
    begin
      if FEnv.TryGetValue(AArgs[Index], Val) then
        AOutput.AppendLine(Val)
      else
        AExitCode := SANDBOX_SHELL_EXIT_FAILURE;
    end;
    Exit;
  end;
  SetLength(Keys, FEnv.Count);
  Count := 0;
  for Pair in FEnv do
  begin
    Keys[Count] := Pair.Key;
    Inc(Count);
  end;
  SetLength(Keys, Count);
  SortSandboxPaths(Keys);
  for Index := 0 to High(Keys) do
  begin
    PollWork;
    if FEnv.TryGetValue(Keys[Index], Val) then
      AOutput.AppendLine(Keys[Index] + '=' + Val);
  end;
end;

procedure TSandboxShell.CmdBasename(const AArgs: TStringArray;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  PathText, Suffix, Base: string;
  TrimEnd, SlashPos: Integer;
begin
  if (Length(AArgs) < 1) or (Length(AArgs) > 2) then
  begin
    WriteUsageError(AError, AExitCode, 'basename',
      'expected: basename <path> [suffix]');
    Exit;
  end;
  PathText := AArgs[0];
  if PathText = '' then
  begin
    AOutput.AppendLine('');
    Exit;
  end;
  TrimEnd := Length(PathText);
  while (TrimEnd > 1) and (PathText[TrimEnd] = '/') do
    Dec(TrimEnd);
  PathText := Copy(PathText, 1, TrimEnd);
  if PathText = '/' then
  begin
    AOutput.AppendLine('/');
    Exit;
  end;
  SlashPos := LastCharIndex('/', PathText);
  if SlashPos > 0 then
    Base := Copy(PathText, SlashPos + 1, MaxInt)
  else
    Base := PathText;
  if Length(AArgs) = 2 then
  begin
    Suffix := AArgs[1];
    if (Suffix <> '') and (Length(Base) > Length(Suffix)) and
      (Copy(Base, Length(Base) - Length(Suffix) + 1, Length(Suffix)) = Suffix) then
      Base := Copy(Base, 1, Length(Base) - Length(Suffix));
  end;
  AOutput.AppendLine(Base);
end;

procedure TSandboxShell.CmdDirname(const AArgs: TStringArray;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  Index, TrimEnd, SlashPos: Integer;
  PathText: string;
begin
  if Length(AArgs) = 0 then
  begin
    WriteUsageError(AError, AExitCode, 'dirname', 'missing operand');
    Exit;
  end;
  for Index := 0 to High(AArgs) do
  begin
    PathText := AArgs[Index];
    if PathText = '' then
    begin
      AOutput.AppendLine('.');
      Continue;
    end;
    TrimEnd := Length(PathText);
    while (TrimEnd > 1) and (PathText[TrimEnd] = '/') do
      Dec(TrimEnd);
    PathText := Copy(PathText, 1, TrimEnd);
    if PathText = '/' then
    begin
      AOutput.AppendLine('/');
      Continue;
    end;
    SlashPos := LastCharIndex('/', PathText);
    if SlashPos = 0 then
      AOutput.AppendLine('.')
    else if SlashPos = 1 then
      AOutput.AppendLine('/')
    else
    begin
      while (SlashPos > 1) and (PathText[SlashPos] = '/') do
        Dec(SlashPos);
      AOutput.AppendLine(Copy(PathText, 1, SlashPos));
    end;
  end;
end;

procedure TSandboxShell.CmdTee(const AArgs: TStringArray; const AStdin: string;
  const AHasStdin: Boolean; var AOutput, AError: TSandboxShellBuffer;
  var AExitCode: Integer);
var
  Flags: string;
  Files: TStringArray;
  AppendMode: Boolean;
  Index: Integer;
  InputText: string;
begin
  if not SplitFlags('tee', AArgs, 'a', Flags, Files, AError, AExitCode) then
    Exit;
  AppendMode := Pos('a', Flags) > 0;
  if AHasStdin then
    InputText := AStdin
  else
    InputText := '';
  AOutput.Append(InputText);
  for Index := 0 to High(Files) do
  begin
    PollWork;
    if Files[Index] = DEV_NULL_PATH then
      Continue;
    try
      if AppendMode then
        FFs.AppendAllText(FFs.Normalize(Files[Index], FCwd), InputText)
      else
        FFs.WriteAllText(FFs.Normalize(Files[Index], FCwd), InputText);
    except
      on E: ESandboxFsError do
      begin
        WriteErrLine(AError, 'tee', E.Message);
        AExitCode := SANDBOX_SHELL_EXIT_FAILURE;
      end;
    end;
  end;
end;

procedure TSandboxShell.CmdTest(const ACommand: string;
  const AArgs: TStringArray; var AOutput, AError: TSandboxShellBuffer;
  var AExitCode: Integer);
var
  Tokens: TStringArray;
  Cursor, Limit: Integer;
  SyntaxErr: string;
  ResultBool: Boolean;

  function EvalOr(const ADepth: Integer): Boolean; forward;

  function EvalPrimary(const ADepth: Integer): Boolean;
  var
    Tok, Op, RightVal, NormPath: string;
    LeftInt, RightInt: Int64;
  begin
    PollWork;
    Result := False;
    if ADepth > DEFAULT_SANDBOX_SHELL_MAX_EXPR_DEPTH then
    begin
      SyntaxErr := 'expression nesting limit exceeded';
      Exit(False);
    end;
    if Cursor >= Limit then
      Exit(False);
    Tok := Tokens[Cursor];
    if Tok = '!' then
    begin
      Inc(Cursor);
      Result := not EvalPrimary(ADepth + 1);
      if SyntaxErr <> '' then
        Exit(False);
      Exit;
    end;
    if Tok = '(' then
    begin
      Inc(Cursor);
      Result := EvalOr(ADepth + 1);
      if SyntaxErr <> '' then
        Exit(False);
      if (Cursor >= Limit) or (Tokens[Cursor] <> ')') then
      begin
        SyntaxErr := 'missing '')''';
        Exit(False);
      end;
      Inc(Cursor);
      Exit;
    end;

    { Unary operators }
    if (Cursor + 1 < Limit) and (Length(Tok) = 2) and (Tok[1] = '-') then
    begin
      RightVal := Tokens[Cursor + 1];
      case Tok[2] of
        'z':
          begin
            Inc(Cursor, 2);
            Exit(Length(RightVal) = 0);
          end;
        'n':
          begin
            Inc(Cursor, 2);
            Exit(Length(RightVal) > 0);
          end;
        'e', 'r':
          begin
            Inc(Cursor, 2);
            Exit(FFs.Exists(FFs.Normalize(RightVal, FCwd)));
          end;
        'w':
          begin
            Inc(Cursor, 2);
            NormPath := FFs.Normalize(RightVal, FCwd);
            Exit(FFs.Exists(NormPath) and (not FFs.IsReadOnly(NormPath)));
          end;
        'f':
          begin
            Inc(Cursor, 2);
            Exit(FFs.IsFile(FFs.Normalize(RightVal, FCwd)));
          end;
        'd':
          begin
            Inc(Cursor, 2);
            Exit(FFs.IsDirectory(FFs.Normalize(RightVal, FCwd)));
          end;
        's':
          begin
            Inc(Cursor, 2);
            NormPath := FFs.Normalize(RightVal, FCwd);
            Exit(FFs.IsFile(NormPath) and (FFs.Stat(NormPath).Size > 0));
          end;
      end;
    end;

    { Binary operators }
    if Cursor + 2 < Limit then
    begin
      Op := Tokens[Cursor + 1];
      RightVal := Tokens[Cursor + 2];
      if (Op = '=') or (Op = '==') then
      begin
        Inc(Cursor, 3);
        Exit(Tok = RightVal);
      end;
      if Op = '!=' then
      begin
        Inc(Cursor, 3);
        Exit(Tok <> RightVal);
      end;
      if (Op = '-eq') or (Op = '-ne') or (Op = '-lt') or (Op = '-le') or
         (Op = '-gt') or (Op = '-ge') then
      begin
        if (not TryParseInt64Strict(Tok, LeftInt)) or
           (not TryParseInt64Strict(RightVal, RightInt)) then
        begin
          SyntaxErr := 'integer expression expected';
          Exit(False);
        end;
        Inc(Cursor, 3);
        if Op = '-eq' then Exit(LeftInt = RightInt);
        if Op = '-ne' then Exit(LeftInt <> RightInt);
        if Op = '-lt' then Exit(LeftInt < RightInt);
        if Op = '-le' then Exit(LeftInt <= RightInt);
        if Op = '-gt' then Exit(LeftInt > RightInt);
        Exit(LeftInt >= RightInt);
      end;
    end;

    Inc(Cursor);
    Result := Length(Tok) > 0;
  end;

  function EvalAnd(const ADepth: Integer): Boolean;
  var
    RightBool: Boolean;
  begin
    PollWork;
    Result := EvalPrimary(ADepth);
    while (SyntaxErr = '') and (Cursor < Limit) and (Tokens[Cursor] = '-a') do
    begin
      PollWork;
      Inc(Cursor);
      RightBool := EvalPrimary(ADepth);
      Result := Result and RightBool;
    end;
  end;

  function EvalOr(const ADepth: Integer): Boolean;
  var
    RightBool: Boolean;
  begin
    PollWork;
    Result := EvalAnd(ADepth);
    while (SyntaxErr = '') and (Cursor < Limit) and (Tokens[Cursor] = '-o') do
    begin
      PollWork;
      Inc(Cursor);
      RightBool := EvalAnd(ADepth);
      Result := Result or RightBool;
    end;
  end;

begin
  Tokens := AArgs;
  Limit := Length(Tokens);
  if ACommand = '[' then
  begin
    if (Limit = 0) or (Tokens[Limit - 1] <> ']') then
    begin
      WriteUsageError(AError, AExitCode, '[', 'missing '']''');
      Exit;
    end;
    Dec(Limit);
  end;
  if Limit = 0 then
  begin
    AExitCode := SANDBOX_SHELL_EXIT_FAILURE;
    Exit;
  end;
  Cursor := 0;
  SyntaxErr := '';
  ResultBool := EvalOr(0);
  if (SyntaxErr = '') and (Cursor < Limit) then
    SyntaxErr := 'unexpected argument: ' + Tokens[Cursor];
  if SyntaxErr <> '' then
  begin
    WriteUsageError(AError, AExitCode, ACommand, SyntaxErr);
    Exit;
  end;
  if ResultBool then
    AExitCode := SANDBOX_SHELL_EXIT_OK
  else
    AExitCode := SANDBOX_SHELL_EXIT_FAILURE;
end;

end.
