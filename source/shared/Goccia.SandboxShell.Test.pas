program SandboxShellTest;

{$I Goccia.inc}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  Math,
  SysUtils,

  TestingPascalLibrary,

  Goccia.NativeStackBounds,
  Goccia.SandboxShell,
  Goccia.SandboxVirtualFileSystem,
  Goccia.TestSetup,
  Goccia.ThreadLaunch,
  Goccia.TimingUtils;

type
  TShellTestClock = class(TSandboxFsClock)
  private
    FValue: TDateTime;
  public
    function Now: TDateTime; override;
    property Value: TDateTime read FValue write FValue;
  end;

  EShellTestWorkAbort = class(Exception);
  EShellTestMemoryAbort = class(Exception);

  { runs commands from every depth of a small stack that a script can reach }
  TDeepShellThread = class(TThread)
  private
    FShell: TSandboxShell;
    FCommands: array of string;
    FFailure: string;
    FRefusals: array of Integer;
    FScriptsEnd: NativeUInt;
    procedure RunFromHere;
    procedure GoDown;
  protected
    procedure Execute; override;
  end;

  TTestSandboxShell = class(TTestSuite)
  private
    FClock: TShellTestClock;
    FFs: TSandboxVirtualFileSystem;
    FShell: TSandboxShell;
    FReservedBytes: Int64;
    FPeakReservedBytes: Int64;
    FMemoryBudget: Int64;
    FMemoryReserveCount: Integer;
    FMemoryFailAfterReserves: Integer;
    FWorkCalls: Integer;
    FWorkLimit: Integer;
    FRegexCompileCount: Integer;
    FRegexFreeCount: Integer;
    FRegexFailOnCompile: Integer;
    FLastHandlerStdin: string;
    FLastHandlerHasStdin: Boolean;
    FLastHandlerCwd: string;
    procedure TrackMemory(const ABytes: Int64; const AReserve: Boolean);
    procedure TrackWork;
    function MockRegexCompile(const APattern: string;
      const ALiteral, AIgnoreCase: Boolean; out AHandle: Pointer;
      out AError: string): Boolean;
    function MockRegexMatch(const AHandle: Pointer; const AText: string;
      const AStartIndex: Integer;
      out AMatch: TSandboxShellRegexMatchResult): Boolean;
    procedure MockRegexFree(const AHandle: Pointer);
    function HandleCustomExec(const ACommand: string;
      const AArgs: TStringArray; const AContext: TSandboxShellCommandContext;
      var AResult: TExecResult): Boolean;
    procedure ExpectUsageError(const ACommand, AExpected: string);
    procedure ExpectOutput(const ACommand, AExpected: string);
    procedure ExpectNoMatch(const ACommand: string);
  public
    procedure SetupTests; override;
    procedure BeforeEach; override;
    procedure AfterEach; override;

    procedure TestCoreBuiltinsAndFlags;
    procedure TestPipesAndCommandChaining;
    procedure TestRedirectionsAndDevNull;
    procedure TestQuotingVariablesAndEnv;
    procedure TestGlobExpansionAndOrder;
    procedure TestRejectsUnsupportedControlFlow;
    procedure TestScopedExecDoesNotMutateState;
    procedure TestExecCallbackReceivesStdinAndCwd;
    procedure TestHeadTailWcCutTrTee;
    procedure TestSortAndUniqDeterministic;
    procedure TestPrintfBasenameDirnameTest;
    procedure TestXargsAndFind;
    procedure TestSedAndGrep;
    procedure TestDeterministicClockTimestamps;
    procedure TestMemoryBudgetAndBalance;
    procedure TestWorkHookCancellation;
    procedure TestOutputLimitRefusal;
    procedure TestAdversarialFuzzInputs;
    procedure TestRoundOneRegressions;
    procedure TestRoundTwoRegressions;
    procedure TestRoundThreeRegressions;
    procedure TestSplitFlagsNamesWholeCharacter;
    procedure TestOptionLoopsNameWholeCharacter;
    procedure TestSedScriptNamesWholeCharacter;
    procedure TestSedDelimiterIsWholeCharacter;
    procedure TestSedTransliteratesWholeCharacters;
    procedure TestSortDelimiterIsWholeCharacter;
    procedure TestCutDelimiterIsWholeCharacter;
    procedure TestPrintfCharacterIsWholeCharacter;
    procedure TestWcCountsWholeCharacters;
    procedure TestGlobsMatchWholeCharacters;
    procedure TestTwoCharacterDelimitersStillRefused;
    procedure TestSedNumberAndGlobalFlag;
    procedure TestSedSecondNumberRefused;
    procedure TestSedRepeatedGlobalOrPrintRefused;
    procedure TestSedNumberTakenByItsValue;
    procedure TestSedBlanksBeforeFlags;
    procedure TestSedCommandWithoutSeparatorRefused;
    procedure TestSedSeparatorsBetweenCommands;
    procedure TestSedEarlierRefusalKeepsItsMessage;
    procedure TestSedQuitAfterTwoAddressesRefused;
    procedure TestSedQuitWithOneAddressOrNone;
    procedure TestSedOtherRefusalBeforeQuitAddresses;
    procedure TestSedEmptyMatchStepsWholeCharacter;
    procedure TestCutCharactersAreWhole;
    procedure TestTrTranslatesWholeCharacters;
    procedure TestTrSetsHoldWholeCharacters;
    procedure TestCommandsEndBeforeASmallStackDoes;
    procedure TestTrBalancesMemoryWhenRefused;
    procedure TestTrRangeLimitCountsWholeCharacters;
    procedure TestADeepCopyNeedsNoMoreOfTheStack;
  end;

  { runs one command on a small stack }
  TShellCommandThread = class(TThread)
  private
    FShell: TSandboxShell;
    FCommand: string;
    FFailure: string;
  protected
    procedure Execute; override;
  end;

// U+1F600 takes two UTF-16 code units; a message names it whole, names an
// unpaired surrogate by its code point, and names a BMP character as itself.
const
  EMOJI = #$D83D#$DE00;
  LONE_HIGH = #$D83D;
  LONE_LOW = #$DE00;
  SNOWMAN = #$2603;
  // U+1F601 shares its high surrogate with U+1F600.
  GRINNING = #$D83D#$DE01;

function TShellTestClock.Now: TDateTime;
begin
  Result := FValue;
end;

procedure TTestSandboxShell.TrackMemory(const ABytes: Int64;
  const AReserve: Boolean);
begin
  if AReserve then
  begin
    Inc(FMemoryReserveCount);
    if (FMemoryFailAfterReserves > 0) and
       (FMemoryReserveCount >= FMemoryFailAfterReserves) then
      raise EShellTestMemoryAbort.Create('test memory reserve count abort');
    if (FMemoryBudget > 0) and (FReservedBytes + ABytes > FMemoryBudget) then
      raise EShellTestMemoryAbort.Create('test memory budget exceeded');
    Inc(FReservedBytes, ABytes);
    if FReservedBytes > FPeakReservedBytes then
      FPeakReservedBytes := FReservedBytes;
  end
  else
    Dec(FReservedBytes, ABytes);
end;

procedure TTestSandboxShell.TrackWork;
begin
  Inc(FWorkCalls);
  if (FWorkLimit > 0) and (FWorkCalls > FWorkLimit) then
    raise EShellTestWorkAbort.Create('test work limit exceeded');
end;

function TTestSandboxShell.MockRegexCompile(const APattern: string;
  const ALiteral, AIgnoreCase: Boolean; out AHandle: Pointer;
  out AError: string): Boolean;
begin
  AHandle := nil;
  AError := '';
  Inc(FRegexCompileCount);
  if (FRegexFailOnCompile > 0) and
     (FRegexCompileCount = FRegexFailOnCompile) then
    raise EShellTestMemoryAbort.Create('injected regex compile abort');
  AHandle := Pointer(PtrUInt(FRegexCompileCount));
  Result := True;
end;

function TTestSandboxShell.MockRegexMatch(const AHandle: Pointer;
  const AText: string; const AStartIndex: Integer;
  out AMatch: TSandboxShellRegexMatchResult): Boolean;
begin
  AMatch := Default(TSandboxShellRegexMatchResult);
  Result := False;
end;

procedure TTestSandboxShell.MockRegexFree(const AHandle: Pointer);
begin
  if AHandle <> nil then
    Inc(FRegexFreeCount);
end;

function TTestSandboxShell.HandleCustomExec(const ACommand: string;
  const AArgs: TStringArray; const AContext: TSandboxShellCommandContext;
  var AResult: TExecResult): Boolean;
begin
  if ACommand <> 'mockrun' then
    Exit(False);
  FLastHandlerStdin := AContext.Stdin;
  FLastHandlerHasStdin := AContext.HasStdin;
  FLastHandlerCwd := AContext.WorkingDirectory;
  AResult.ExitCode := 0;
  AResult.Output := 'cwd=' + AContext.WorkingDirectory + '|in=' + AContext.Stdin;
  if Length(AArgs) > 0 then
    AResult.Output := AResult.Output + '|arg=' + AArgs[0];
  AResult.Output := AResult.Output + #10;
  Result := True;
end;

procedure TTestSandboxShell.SetupTests;
begin
  Test('Core builtins and standard flags', TestCoreBuiltinsAndFlags);
  Test('Pipelines and command chaining', TestPipesAndCommandChaining);
  Test('Redirections and /dev/null', TestRedirectionsAndDevNull);
  Test('Quoting, variables, and environment', TestQuotingVariablesAndEnv);
  Test('Glob expansion and deterministic UTF-16 order',
    TestGlobExpansionAndOrder);
  Test('Rejects unsupported bash control flow',
    TestRejectsUnsupportedControlFlow);
  Test('Scoped Exec does not mutate cwd or env',
    TestScopedExecDoesNotMutateState);
  Test('ExecHandler receives piped stdin and cwd',
    TestExecCallbackReceivesStdinAndCwd);
  Test('head, tail, wc, cut, tr, and tee', TestHeadTailWcCutTrTee);
  Test('sort and uniq deterministic behavior', TestSortAndUniqDeterministic);
  Test('printf, basename, dirname, and test/[', TestPrintfBasenameDirnameTest);
  Test('xargs and find', TestXargsAndFind);
  Test('sed and grep', TestSedAndGrep);
  Test('Deterministic TSandboxFsClock timestamps',
    TestDeterministicClockTimestamps);
  Test('Memory hook reservation and zero-leak balance',
    TestMemoryBudgetAndBalance);
  Test('Work hook cancellation stops loops', TestWorkHookCancellation);
  Test('MaxOutputBytes raises ESandboxShellLimitError',
    TestOutputLimitRefusal);
  Test('Adversarial and mutated command fuzz sweep', TestAdversarialFuzzInputs);
  Test('Round 1 review regressions (memory, redirects, mixed quotes, grep, sed)',
    TestRoundOneRegressions);
  Test('Round 2 review regressions (retained memory, sed leak, depth, globs, redirects, grep -o)',
    TestRoundTwoRegressions);
  Test('Round 3 review regressions (peak reservations, fallback regex depth, redir errors, empty matches)',
    TestRoundThreeRegressions);
  Test('A refused option of cat, ls, wc and tr names the whole character',
    TestSplitFlagsNamesWholeCharacter);
  Test('A refused option of sort, sed and grep names the whole character',
    TestOptionLoopsNameWholeCharacter);
  Test('A refused sed s flag or command names the whole character',
    TestSedScriptNamesWholeCharacter);
  Test('A sed s delimiter outside the BMP is one character',
    TestSedDelimiterIsWholeCharacter);
  Test('sed y maps a character outside the BMP as one character',
    TestSedTransliteratesWholeCharacters);
  Test('A sort -t delimiter outside the BMP is one character',
    TestSortDelimiterIsWholeCharacter);
  Test('A cut -d delimiter outside the BMP is one character',
    TestCutDelimiterIsWholeCharacter);
  Test('printf %c writes a whole character outside the BMP',
    TestPrintfCharacterIsWholeCharacter);
  Test('wc -m counts a character outside the BMP once',
    TestWcCountsWholeCharacters);
  Test('A glob ? or bracket expression matches a whole character',
    TestGlobsMatchWholeCharacters);
  Test('A two-character sort -t or cut -d delimiter is still refused',
    TestTwoCharacterDelimitersStillRefused);
  Test('sed s with a number and g replaces from that match on',
    TestSedNumberAndGlobalFlag);
  Test('sed s refuses a second number among its flags',
    TestSedSecondNumberRefused);
  Test('sed s refuses g or p given twice and takes i and I again',
    TestSedRepeatedGlobalOrPrintRefused);
  Test('sed s takes its number by its value, leading zeros and all',
    TestSedNumberTakenByItsValue);
  Test('sed s skips blanks before each of its flags',
    TestSedBlanksBeforeFlags);
  Test('sed refuses a command followed by more than blanks before a separator',
    TestSedCommandWithoutSeparatorRefused);
  Test('sed takes blanks, ;, line breaks and -e between commands',
    TestSedSeparatorsBetweenCommands);
  Test('sed keeps the error of a script refused for what follows a command',
    TestSedEarlierRefusalKeepsItsMessage);
  Test('sed refuses q after two addresses',
    TestSedQuitAfterTwoAddressesRefused);
  Test('sed q takes one address or none, and other commands keep two',
    TestSedQuitWithOneAddressOrNone);
  Test('sed gives another refusal of the script before q''s addresses',
    TestSedOtherRefusalBeforeQuitAddresses);
  Test('sed s steps past an empty match by a whole character',
    TestSedEmptyMatchStepsWholeCharacter);
  Test('cut -c counts a character outside the BMP once',
    TestCutCharactersAreWhole);
  Test('tr translates, deletes and squeezes whole characters',
    TestTrTranslatesWholeCharacters);
  Test('tr sets, ranges and complements hold whole characters',
    TestTrSetsHoldWholeCharacters);
  Test('Commands end with an error before a small native stack does',
    TestCommandsEndBeforeASmallStackDoes);
  Test('tr gives back exactly what it reserved when a reserve is refused',
    TestTrBalancesMemoryWhenRefused);
  Test('a tr range''s ends lie at most 4,096 characters apart, counted whole',
    TestTrRangeLimitCountsWholeCharacters);
  Test('cp -r into a copy that is there needs no more of the stack for depth',
    TestADeepCopyNeedsNoMoreOfTheStack);
end;

procedure TTestSandboxShell.BeforeEach;
begin
  FClock := TShellTestClock.Create;
  FClock.Value := EncodeDate(2026, 12, 3) + EncodeTime(12, 34, 56, 0);
  FFs := TSandboxVirtualFileSystem.Create(1024 * 1024, 512, FClock);
  FShell := TSandboxShell.Create(FFs, False);
  FReservedBytes := 0;
  FPeakReservedBytes := 0;
  FMemoryBudget := 0;
  FMemoryReserveCount := 0;
  FMemoryFailAfterReserves := 0;
  FWorkCalls := 0;
  FWorkLimit := 0;
  FRegexCompileCount := 0;
  FRegexFreeCount := 0;
  FRegexFailOnCompile := 0;
  FShell.OnMemory := TrackMemory;
  FShell.OnWork := TrackWork;
end;

procedure TTestSandboxShell.AfterEach;
begin
  Expect<Int64>(FReservedBytes).ToBe(FShell.EnvironmentReservedBytes);
  FShell.Free;
  Expect<Int64>(FReservedBytes).ToBe(0);
  FFs.Free;
  FClock.Free;
end;

procedure TTestSandboxShell.TestCoreBuiltinsAndFlags;
var
  Res: TExecResult;
begin
  Res := FShell.Exec('mkdir -p /work/sub && cd /work && pwd');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('/work' + #10);

  Res := FShell.Exec('touch a.txt .hidden && ls');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('a.txt' + #10 + 'sub/' + #10);

  Res := FShell.Exec('ls -a');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<Boolean>(Pos('.hidden', Res.Output) > 0).ToBe(True);
  Expect<Boolean>(Pos('./', Res.Output) > 0).ToBe(True);

  Res := FShell.Exec('ls -A');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('.hidden' + #10 + 'a.txt' + #10 + 'sub/' + #10);

  Res := FShell.Exec('echo -e "one\ntwo" > a.txt && cat -n a.txt');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('     1'#9'one'#10'     2'#9'two'#10);

  Res := FShell.Exec('cp a.txt sub && mv sub/a.txt sub/b.txt && cat sub/b.txt');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('one'#10'two'#10);

  Res := FShell.Exec('rm -f /does/not/exist');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.ErrorOutput).ToBe('');

  { A path below a file is not a missing one, but -f passes over it too. }
  Res := FShell.Exec('rm -f a.txt/below');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.ErrorOutput).ToBe('');
  Res := FShell.Exec('rm a.txt/below');
  Expect<Integer>(Res.ExitCode).ToBe(1);
  Expect<string>(Res.ErrorOutput).ToBe(
    'rm: /work/a.txt: not a directory'#10);
  Res := FShell.Exec('cat a.txt/below');
  Expect<Integer>(Res.ExitCode).ToBe(1);
  Expect<string>(Res.ErrorOutput).ToBe(
    'cat: /work/a.txt: not a directory'#10);
  Res := FShell.Exec('cd a.txt/below');
  Expect<Integer>(Res.ExitCode).ToBe(1);
  Expect<string>(Res.ErrorOutput).ToBe(
    'cd: /work/a.txt/below: not a directory'#10);
  Res := FShell.Exec('cd a.txt; cd missing/below');
  Expect<Integer>(Res.ExitCode).ToBe(1);
  Expect<string>(Res.ErrorOutput).ToBe(
    'cd: /work/a.txt: not a directory'#10 +
    'cd: /work/missing/below: no such file or directory'#10);
  Res := FShell.Exec('mkdir -p a.txt');
  Expect<Integer>(Res.ExitCode).ToBe(1);
  Expect<string>(Res.ErrorOutput).ToBe(
    'mkdir: /work/a.txt: already exists'#10);

  { Into a directory under the source's own name, and no deeper when that
    name is taken: a second cp -r writes into the first copy. }
  Res := FShell.Exec('mkdir -p from/deep into && echo 1 > from/x && ' +
    'echo f > f && cp -r from into && echo 2 > from/x && ' +
    'cp -r from into && cat into/from/x && find into');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('2'#10'into'#10'into/from'#10 +
    'into/from/deep'#10'into/from/x'#10);
  Res := FShell.Exec('mkdir into/f; cp f into; mv f into; mv from into; ' +
    'cp from into; cp -r into into/from; find into from f');
  Expect<string>(Res.ErrorOutput).ToBe(
    'cp: /work/into/f: is a directory'#10 +
    'mv: /work/into/f: is a directory'#10 +
    'mv: /work/into/from: directory not empty'#10 +
    'cp: /work/from: is a directory (use recursive copy)'#10 +
    'cp: /work/into: cannot copy a directory into itself'#10);
  Expect<string>(Res.Output).ToBe('into'#10'into/f'#10'into/from'#10 +
    'into/from/deep'#10'into/from/x'#10'from'#10'from/deep'#10 +
    'from/x'#10'f'#10);
  Res := FShell.Exec('mv f into/from && mv into/f . && find into f');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('into'#10'into/from'#10 +
    'into/from/deep'#10'into/from/f'#10'into/from/x'#10'f'#10);

  { What cannot be copied costs only itself. }
  Res := FShell.Exec('mkdir -p s/m t/s/a && echo 1 > s/a && echo 2 > s/b && ' +
    'echo 3 > s/m/x && echo 4 > t/s/m && echo 5 > s/z && cp -r s t; ' +
    'cat t/s/b t/s/m t/s/z; ls t/s/a');
  Expect<string>(Res.ErrorOutput).ToBe(
    'cp: /work/t/s/a: is a directory'#10 +
    'cp: /work/t/s/m: already exists'#10);
  Expect<string>(Res.Output).ToBe('2'#10'4'#10'5'#10);
  Expect<Integer>(FShell.Exec('cp -r s t').ExitCode).ToBe(1);
  { The root holds every directory, so it goes into none. }
  Res := FShell.Exec('cp -r / t; cp -r / t/new; ls t; rm -r s t');
  Expect<string>(Res.ErrorOutput).ToBe(
    'cp: /: cannot copy a directory into itself'#10 +
    'cp: /: cannot copy a directory into itself'#10);
  Expect<string>(Res.Output).ToBe('s/'#10);

  { Onto itself }
  Res := FShell.Exec('mkdir same && echo 1 > same/x; mv same .; ' +
    'mv same/x same; cp same/x same/x; cp -r same .; cat same/x; rm -r same');
  Expect<string>(Res.ErrorOutput).ToBe(
    'mv: /work/same and /work/same are the same file'#10 +
    'mv: /work/same/x and /work/same/x are the same file'#10 +
    'cp: /work/same/x and /work/same/x are the same file'#10 +
    'cp: /work/same and /work/same are the same file'#10);
  Expect<string>(Res.Output).ToBe('1'#10);
  Expect<Integer>(FShell.Exec('mv a.txt a.txt').ExitCode).ToBe(1);
  Expect<string>(FShell.Exec('mv no no').ErrorOutput).ToBe(
    'mv: /work/no: no such file or directory'#10);

  { Only -r deletes a directory, an empty one included. }
  Res := FShell.Exec('rm f; rm -f into');
  Expect<Integer>(Res.ExitCode).ToBe(1);
  Expect<string>(Res.ErrorOutput).ToBe('rm: /work/f: is a directory'#10 +
    'rm: /work/into: is a directory'#10);
  Res := FShell.Exec('rm -r f into from && ls');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('a.txt'#10'sub/'#10);

  Res := FShell.Exec('cd sub && cd - && pwd');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('/work'#10'/work'#10);

  Res := FShell.Exec('tree -L 1 /work');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<Boolean>(Pos('sub/', Res.Output) > 0).ToBe(True);
  Expect<Boolean>(Pos('b.txt', Res.Output) = 0).ToBe(True);

  Res := FShell.Exec('df');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<Boolean>(Pos('quota:', Res.Output) > 0).ToBe(True);
end;

procedure TTestSandboxShell.TestPipesAndCommandChaining;
var
  Res: TExecResult;
begin
  Res := FShell.Exec('echo -e "c\na\nb\na" | sort | uniq | tr a-z A-Z');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('A'#10'B'#10'C'#10);

  Res := FShell.Exec('true && echo yes || echo no');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('yes'#10);

  Res := FShell.Exec('false && echo yes || echo fallback');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('fallback'#10);

  Res := FShell.Exec('echo first; echo second # trailing comment' + #10 + 'echo third');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('first'#10'second'#10'third'#10);
end;

procedure TTestSandboxShell.TestRedirectionsAndDevNull;
var
  Res: TExecResult;
begin
  Res := FShell.Exec('echo hello > /out.txt && echo world >> /out.txt && cat < /out.txt');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('hello'#10'world'#10);

  Res := FShell.Exec('cat /missing 2> /err.txt; cat /err.txt');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.ErrorOutput).ToBe('');
  Expect<Boolean>(Pos('cat:', Res.Output) > 0).ToBe(True);

  Res := FShell.Exec('cat /missing 2>&1 | grep -c cat');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('1'#10);

  Res := FShell.Exec('echo gone > /dev/null && cat /missing 2> /dev/null || echo ok');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('ok'#10);
  Expect<string>(Res.ErrorOutput).ToBe('');

  Res := FShell.Exec('cat < /dev/null');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('');
end;

procedure TTestSandboxShell.TestQuotingVariablesAndEnv;
var
  Res: TExecResult;
begin
  Res := FShell.Exec('NAME=world; echo "hello $NAME" ''$NAME'' ${MISSING:-fallback}');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('hello world $NAME fallback'#10);

  Res := FShell.Exec('FOO=temp env | grep FOO; env | grep -c FOO');
  Expect<Integer>(Res.ExitCode).ToBe(1);
  Expect<string>(Res.Output).ToBe('FOO=temp'#10'0'#10);

  Res := FShell.Exec('false; echo $?');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('1'#10);

  Res := FShell.Exec('export A=1 B=2 && unset A && env');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<Boolean>(Pos('B=2', Res.Output) > 0).ToBe(True);
  Expect<Boolean>(Pos('A=1', Res.Output) = 0).ToBe(True);
end;

procedure TTestSandboxShell.TestGlobExpansionAndOrder;
var
  Res: TExecResult;
begin
  FFs.MakeDirectory('/src', True);
  FFs.WriteAllText('/src/b.ts', 'b');
  FFs.WriteAllText('/src/a.ts', 'a');
  FFs.WriteAllText('/src/A.ts', 'A');
  FFs.WriteAllText('/src/c.txt', 'c');

  Res := FShell.Exec('echo /src/*.ts');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('/src/A.ts /src/a.ts /src/b.ts'#10);

  { Quoted globs stay literal }
  Res := FShell.Exec('echo "/src/*.ts" ''/src/*.ts''');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('/src/*.ts /src/*.ts'#10);

  { Unmatched globs stay literal }
  Res := FShell.Exec('echo /src/*.md');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('/src/*.md'#10);

  { Parent-dir prefix glob works cleanly }
  FFs.MakeDirectory('/src/sub', True);
  Res := FShell.Exec('cd /src/sub && echo ../*.ts');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('../A.ts ../a.ts ../b.ts'#10);
end;

procedure TTestSandboxShell.TestRejectsUnsupportedControlFlow;
var
  Res: TExecResult;
begin
  Res := FShell.Exec('if true; then echo hi; fi');
  Expect<Integer>(Res.ExitCode).ToBe(2);
  Expect<Boolean>(Pos('control-flow scripting is not supported',
    Res.ErrorOutput) > 0).ToBe(True);

  Res := FShell.Exec('if false'#10'then'#10'touch /should-not-exist'#10'fi');
  Expect<Integer>(Res.ExitCode).ToBe(2);
  Expect<Boolean>(FFs.Exists('/should-not-exist')).ToBe(False);

  Res := FShell.Exec('echo $(pwd)');
  Expect<Integer>(Res.ExitCode).ToBe(2);
  Expect<Boolean>(Pos('command substitution', Res.ErrorOutput) > 0).ToBe(True);

  Res := FShell.Exec('echo `pwd`');
  Expect<Integer>(Res.ExitCode).ToBe(2);

  Res := FShell.Exec('cat <(echo hi)');
  Expect<Integer>(Res.ExitCode).ToBe(2);

  Res := FShell.Exec('echo hi &');
  Expect<Integer>(Res.ExitCode).ToBe(2);

  Res := FShell.Exec('(echo hi)');
  Expect<Integer>(Res.ExitCode).ToBe(2);

  Res := FShell.Exec('eval "echo hi"');
  Expect<Integer>(Res.ExitCode).ToBe(2);
end;

procedure TTestSandboxShell.TestScopedExecDoesNotMutateState;
var
  Opt: TSandboxShellExecOptions;
  Res: TExecResult;
  Val: string;
begin
  FFs.MakeDirectory('/dir1', True);
  FFs.MakeDirectory('/dir2', True);
  FShell.Exec('cd /dir1 && export KEEP=orig');

  Opt := DefaultSandboxShellExecOptions;
  Opt.HasCwd := True;
  Opt.Cwd := '/dir2';
  Opt.HasEnv := True;
  SetLength(Opt.Environment, 4);
  Opt.Environment[0] := 'TEMP';
  Opt.Environment[1] := 'scoped';
  Opt.Environment[2] := 'KEEP';
  Opt.Environment[3] := 'override';

  Res := FShell.Exec('pwd && echo $TEMP $KEEP && cd / && export LEAK=1', Opt);
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('/dir2'#10'scoped override'#10);

  Expect<string>(FShell.WorkingDirectory).ToBe('/dir1');
  Expect<Boolean>(FShell.GetEnvironmentVariable('KEEP', Val)).ToBe(True);
  Expect<string>(Val).ToBe('orig');
  Expect<Boolean>(FShell.GetEnvironmentVariable('TEMP', Val)).ToBe(False);
  Expect<Boolean>(FShell.GetEnvironmentVariable('LEAK', Val)).ToBe(False);

  { Only a directory can be one command's working directory. }
  FFs.WriteAllText('/dir1/f.txt', '');
  Opt.Cwd := 'f.txt';
  Res := FShell.Exec('pwd', Opt);
  Expect<Integer>(Res.ExitCode).ToBe(1);
  Expect<string>(Res.ErrorOutput).ToBe('cd: f.txt: not a directory'#10);
  Expect<string>(Res.Output).ToBe('');
end;

procedure TTestSandboxShell.TestExecCallbackReceivesStdinAndCwd;
var
  Res: TExecResult;
begin
  FFs.MakeDirectory('/app', True);
  FShell.ExecHandler := HandleCustomExec;
  Res := FShell.Exec('cd /app && echo -n payload | mockrun entry.js | tr a-z A-Z');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('CWD=/APP|IN=PAYLOAD|ARG=ENTRY.JS'#10);
  Expect<Boolean>(FLastHandlerHasStdin).ToBe(True);
  Expect<string>(FLastHandlerStdin).ToBe('payload');
  Expect<string>(FLastHandlerCwd).ToBe('/app');
end;

procedure TTestSandboxShell.TestHeadTailWcCutTrTee;
var
  Res: TExecResult;
begin
  FFs.WriteAllText('/nums.txt', '1'#10'2'#10'3'#10'4'#10'5'#10);

  Res := FShell.Exec('head -n 2 /nums.txt');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('1'#10'2'#10);

  Res := FShell.Exec('tail -n 2 /nums.txt');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('4'#10'5'#10);

  Res := FShell.Exec('tail -n +4 /nums.txt');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('4'#10'5'#10);

  Res := FShell.Exec('wc -l /nums.txt');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('5 /nums.txt'#10);

  Res := FShell.Exec('echo "a:b:c:d" | cut -d: -f2,4');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('b:d'#10);

  Res := FShell.Exec('echo "hello   world" | tr -s " " | tr "[:lower:]" "[:upper:]"');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('HELLO WORLD'#10);

  Res := FShell.Exec('echo "a1b2c3" | tr -d "[:digit:]"');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('abc'#10);

  Res := FShell.Exec('echo saved | tee /t.txt && echo more | tee -a /t.txt && cat /t.txt');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('saved'#10'more'#10'saved'#10'more'#10);
end;

procedure TTestSandboxShell.TestSortAndUniqDeterministic;
var
  Res: TExecResult;
begin
  Res := FShell.Exec('echo -e "10\n2\n1\n2" | sort -n -u');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('1'#10'2'#10'10'#10);

  Res := FShell.Exec('echo -e "b,2\na,10\nc,1" | sort -t, -k2 -n -r');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('a,10'#10'b,2'#10'c,1'#10);

  Res := FShell.Exec('echo -e "a\na\nb\nc\nc\nc" | uniq -c');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<Boolean>(Pos('2 a', Res.Output) > 0).ToBe(True);
  Expect<Boolean>(Pos('1 b', Res.Output) > 0).ToBe(True);
  Expect<Boolean>(Pos('3 c', Res.Output) > 0).ToBe(True);

  Res := FShell.Exec('echo -e "a\na\nb\nc\nc" | uniq -u');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('b'#10);
end;

procedure TTestSandboxShell.TestPrintfBasenameDirnameTest;
var
  Res: TExecResult;
begin
  Res := FShell.Exec('printf "%s=%04d %.2f\n" count 7 3.5');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('count=0007 3.50'#10);

  Res := FShell.Exec('basename /a/b/file.txt .txt && dirname /a/b/file.txt');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('file'#10'/a/b'#10);

  FFs.WriteAllText('/check.txt', 'ok');
  Res := FShell.Exec('[ -f /check.txt -a -s /check.txt ] && echo yes');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('yes'#10);

  Res := FShell.Exec('test 5 -gt 3 -a "a" != "b" && echo pass');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('pass'#10);
end;

procedure TTestSandboxShell.TestXargsAndFind;
var
  Res: TExecResult;
begin
  FFs.MakeDirectory('/proj/src', True);
  FFs.MakeDirectory('/proj/test', True);
  FFs.WriteAllText('/proj/src/a.ts', 'alpha');
  FFs.WriteAllText('/proj/src/b.js', 'beta');
  FFs.WriteAllText('/proj/test/a.test.ts', 'gamma');

  Res := FShell.Exec('find /proj -type f -name "*.ts" | sort');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('/proj/src/a.ts'#10'/proj/test/a.test.ts'#10);

  Res := FShell.Exec('find /proj -maxdepth 1 -type d | sort');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('/proj'#10'/proj/src'#10'/proj/test'#10);

  Res := FShell.Exec('find /proj -type f -name "*.ts" | sort | xargs -n 1 basename');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('a.ts'#10'a.test.ts'#10);

  Res := FShell.Exec('echo -e "x\ny" | xargs -I {} echo "item:{}"');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('item:x'#10'item:y'#10);
end;

procedure TTestSandboxShell.TestSedAndGrep;
var
  Res: TExecResult;
begin
  FFs.MakeDirectory('/logs', True);
  FFs.WriteAllText('/logs/a.log', 'INFO start'#10'ERROR disk full'#10'INFO done'#10);
  FFs.WriteAllText('/logs/b.log', 'error timeout'#10'ok'#10);

  Res := FShell.Exec('grep -r -i -n error /logs');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('/logs/a.log:2:ERROR disk full'#10'/logs/b.log:1:error timeout'#10);

  Res := FShell.Exec('grep -v INFO /logs/a.log');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('ERROR disk full'#10);

  Res := FShell.Exec('grep nonexistent /logs/a.log');
  Expect<Integer>(Res.ExitCode).ToBe(1);
  Expect<string>(Res.Output).ToBe('');

  Res := FShell.Exec('grep -C 1 ERROR /logs/a.log');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('INFO start'#10'ERROR disk full'#10'INFO done'#10);

  Res := FShell.Exec('echo "foo bar foo" | sed "s/foo/baz/g"');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('baz bar baz'#10);

  Res := FShell.Exec('sed -n "2p" /logs/a.log');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('ERROR disk full'#10);

  Res := FShell.Exec('sed -i "s/INFO/DBG/" /logs/a.log && head -n 1 /logs/a.log');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('DBG start'#10);
end;

procedure TTestSandboxShell.TestDeterministicClockTimestamps;
var
  Res: TExecResult;
begin
  FFs.WriteAllText('/stamped.txt', 'abc');
  Res := FShell.Exec('ls -l /stamped.txt');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<Boolean>(Pos('2026-12-03 12:34', Res.Output) > 0).ToBe(True);

  Res := FShell.Exec('stat /stamped.txt');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<Boolean>(Pos('2026-12-03 12:34:56', Res.Output) > 0).ToBe(True);
end;

procedure TTestSandboxShell.TestMemoryBudgetAndBalance;
var
  Raised: Boolean;
begin
  FFs.WriteAllText('/big.txt', StringOfChar('x', 8192));
  FMemoryBudget := 2048;
  Raised := False;
  try
    FShell.Exec('cat /big.txt');
  except
    on E: EShellTestMemoryAbort do
      Raised := True;
  end;
  Expect<Boolean>(Raised).ToBe(True);
  Expect<Int64>(FReservedBytes).ToBe(0);
  Expect<Boolean>(FPeakReservedBytes > 0).ToBe(True);
end;

procedure TTestSandboxShell.TestWorkHookCancellation;
var
  Raised: Boolean;
  Idx: Integer;
begin
  for Idx := 1 to 40 do
    FFs.WriteAllText('/f' + IntToStr(Idx) + '.txt', 'line1'#10'line2'#10);
  FWorkLimit := 25;
  Raised := False;
  try
    FShell.Exec('find / -type f | sort');
  except
    on E: EShellTestWorkAbort do
      Raised := True;
  end;
  Expect<Boolean>(Raised).ToBe(True);
  Expect<Int64>(FReservedBytes).ToBe(0);
end;

procedure TTestSandboxShell.TestOutputLimitRefusal;
var
  Raised: Boolean;
begin
  FFs.WriteAllText('/medium.txt', StringOfChar('a', 4096));
  FShell.MaxOutputBytes := 1024;
  Raised := False;
  try
    FShell.Exec('cat /medium.txt');
  except
    on E: ESandboxShellLimitError do
      Raised := True;
  end;
  Expect<Boolean>(Raised).ToBe(True);
  Expect<Int64>(FReservedBytes).ToBe(0);
end;

procedure TTestSandboxShell.TestAdversarialFuzzInputs;
const
  FUZZ_CORPUS: array[0..23] of string = (
    '',
    '   ' + #9 + '  ',
    '# just a comment',
    '"unterminated',
    '''unterminated',
    'trailing\',
    '| | |',
    '&& || ;',
    'echo a >',
    'echo a 2>',
    'echo ${}',
    'echo ${UNTERM',
    'echo ${1BAD}',
    'grep -E "[unclosed" /nofile',
    'sed "s/a/b" /nofile',
    'sed "y/ab/c/" /nofile',
    'find / ( -name "*.txt"',
    'test ( -f /a',
    '[ -f /a',
    'cut -f 5-1',
    'sort -k 0',
    'head -n -1',
    'tr a-z',
    'xargs -n 0 echo'
  );
  var
    Seed: QWord;
    Idx, CharIdx, Len: Integer;
    Mutated: string;
    Alphabet: string;
  begin
    FFs.WriteAllText('/fuzz.txt', 'alpha 1'#10'beta 2'#10);
    for Idx := Low(FUZZ_CORPUS) to High(FUZZ_CORPUS) do
    begin
      try
        FShell.Exec(FUZZ_CORPUS[Idx]);
      except
        on E: ESandboxShellLimitError do;
      end;
      Expect<Int64>(FReservedBytes).ToBe(FShell.EnvironmentReservedBytes);
    end;

    Alphabet := 'ab|&;<>21"''\${}[]()*?/-= #09' + #10;
    Seed := $12345678;
    for Idx := 1 to 250 do
    begin
      Seed := (Seed * 1664525 + 1013904223) and $FFFFFFFF;
      Len := Integer(Seed mod 48) + 1;
      SetLength(Mutated, Len);
      for CharIdx := 1 to Len do
      begin
        Seed := (Seed * 1664525 + 1013904223) and $FFFFFFFF;
        Mutated[CharIdx] := Alphabet[Integer(Seed mod QWord(Length(Alphabet))) + 1];
      end;
      try
        FShell.Exec(Mutated);
      except
        on E: ESandboxShellLimitError do;
      end;
      Expect<Int64>(FReservedBytes).ToBe(FShell.EnvironmentReservedBytes);
    end;
  end;

procedure TTestSandboxShell.TestRoundOneRegressions;
var
  Res: TExecResult;
  Opt: TSandboxShellExecOptions;
  Raised: Boolean;
  BigPayload: string;
  Idx: Integer;
begin
  { CR-6: failed stderr redirect aborts BEFORE destructive command executes. }
  FFs.MakeDirectory('/work', True);
  FFs.WriteAllText('/work/keep.txt', 'precious');
  Res := FShell.Exec('rm /work/keep.txt 2>/missing/err');
  Expect<Integer>(Res.ExitCode).ToBe(1);
  Expect<Boolean>(FFs.Exists('/work/keep.txt')).ToBe(True);

  { CR-6: POSIX descriptor snapshot ordering: >/first 2>&1 >/second routes
    stderr to /first and stdout to /second. }
  Res := FShell.Exec('cat /missing >/first 2>&1 >/second');
  Expect<Integer>(Res.ExitCode).ToBe(1);
  Expect<Boolean>(Pos('cat:', FFs.ReadAllText('/first')) > 0).ToBe(True);
  Expect<string>(FFs.ReadAllText('/second')).ToBe('');

  { CR-7: mixed quoting keeps quoted wildcards literal. }
  FFs.WriteAllText('/work/a.txt', 'alpha');
  Res := FShell.Exec('rm "/work/*"*.txt');
  Expect<Integer>(Res.ExitCode).ToBe(1);
  Expect<Boolean>(FFs.Exists('/work/a.txt')).ToBe(True);

  { CR-9: double-quoted backslash before $ is decoded once: "\\$X" -> \hi }
  Res := FShell.Exec('X=hi; printf %s "\\$X"');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('\hi');

  { CR-10: grep -m 0 selects no matches and exits 1. }
  Res := FShell.Exec('echo match | grep -m 0 match');
  Expect<Integer>(Res.ExitCode).ToBe(1);
  Expect<string>(Res.Output).ToBe('');

  { CR-11: sed occurrence numbers with embedded zero (e.g. s/a/b/10). }
  Res := FShell.Exec('echo "aaaaaaaaaaa" | sed "s/a/X/10"');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('aaaaaaaaaXa'#10);

  { CR-8: work cancellation during scoped env cloning preserves usable shell. }
  FShell.Exec('export A=1 B=2 C=3 D=4 E=5');
  FWorkCalls := 0;
  FWorkLimit := 2;
  Opt := DefaultSandboxShellExecOptions;
  Opt.HasEnv := True;
  SetLength(Opt.Environment, 2);
  Opt.Environment[0] := 'NEW';
  Opt.Environment[1] := 'val';
  Raised := False;
  try
    FShell.Exec('echo hi', Opt);
  except
    on E: EShellTestWorkAbort do
      Raised := True;
  end;
  Expect<Boolean>(Raised).ToBe(True);
  FWorkLimit := 0;
  Res := FShell.Exec('echo $A $E');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('1 5'#10);

  { CR-1: retained argument expansion obeys memory budget and unwinds cleanly. }
  BigPayload := StringOfChar('a', 4000);
  FMemoryBudget := 32768;
  Raised := False;
  try
    FShell.Exec('V=' + BigPayload + '; true $V $V $V $V $V $V $V $V $V $V');
  except
    on E: EShellTestMemoryAbort do
      Raised := True;
    on E: ESandboxShellLimitError do
      Raised := True;
  end;
  Expect<Boolean>(Raised).ToBe(True);
  Expect<Int64>(FReservedBytes).ToBe(FShell.EnvironmentReservedBytes);
  FShell.UnsetEnvironmentVariable('V');

  { CR-1: xargs -I bounded replacement obeys memory budget and unwinds cleanly. }
  Raised := False;
  try
    FShell.Exec('echo ' + BigPayload + ' | xargs -I {} echo "{}{}{}{}{}{}{}{}"');
  except
    on E: EShellTestMemoryAbort do
      Raised := True;
    on E: ESandboxShellLimitError do
      Raised := True;
  end;
  Expect<Boolean>(Raised).ToBe(True);
  Expect<Int64>(FReservedBytes).ToBe(FShell.EnvironmentReservedBytes);
  FMemoryBudget := 0;

  { CR-5: cut with overlapping/out-of-order ranges and work cancellation. }
  Res := FShell.Exec('echo "abcdef" | cut -c 5-6,2-4,3');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('bcdef'#10);

  { CR-4 & CR-19: inject memory refusal at every reserve site inside sort on
    stdin (covering SplitLinesToSlices growth AND sort's Order array reserve
    after slices succeed) and verify exact reservation balance on every site. }
  BigPayload := '';
  for Idx := 1 to 200 do
    BigPayload := BigPayload + 'line' + IntToStr(Idx) + #10;
  Opt := DefaultSandboxShellExecOptions;
  Opt.HasStdin := True;
  Opt.Stdin := BigPayload;
  FMemoryReserveCount := 0;
  FMemoryFailAfterReserves := 0;
  Res := FShell.Exec('sort', Opt);
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<Boolean>(FMemoryReserveCount >= 5).ToBe(True);
  for Idx := 1 to FMemoryReserveCount do
  begin
    FMemoryReserveCount := 0;
    FMemoryFailAfterReserves := Idx;
    Raised := False;
    try
      FShell.Exec('sort', Opt);
    except
      on E: EShellTestMemoryAbort do
        Raised := True;
    end;
    Expect<Boolean>(Raised).ToBe(True);
    Expect<Int64>(FReservedBytes).ToBe(FShell.EnvironmentReservedBytes);
  end;
  FMemoryFailAfterReserves := 0;
end;

procedure TTestSandboxShell.TestRoundTwoRegressions;
var
  Res: TExecResult;
  Opt: TSandboxShellExecOptions;
  Raised: Boolean;
  BigPayload, ManyTokens: string;
  Idx: Integer;
begin
  FFs.MakeDirectory('/work', True);

  { CR-13a: retained redirection targets obey memory budget and unwind cleanly. }
  BigPayload := StringOfChar('x', 4000);
  FShell.SetEnvironmentVariable('T', BigPayload);
  FMemoryBudget := 32768;
  Raised := False;
  try
    FShell.Exec('true >$T >$T >$T >$T >$T >$T');
  except
    on E: EShellTestMemoryAbort do
      Raised := True;
    on E: ESandboxShellLimitError do
      Raised := True;
  end;
  Expect<Boolean>(Raised).ToBe(True);
  Expect<Int64>(FReservedBytes).ToBe(FShell.EnvironmentReservedBytes);
  FMemoryBudget := 0;
  FShell.UnsetEnvironmentVariable('T');
  Expect<Int64>(FShell.EnvironmentReservedBytes).ToBe(0);
  Expect<Int64>(FReservedBytes).ToBe(0);

  { CR-13b: environment storage accounts for retained bytes and enforces caps. }
  FMemoryBudget := 4096;
  Raised := False;
  try
    FShell.Exec('BIG=' + StringOfChar('z', 3000));
  except
    on E: EShellTestMemoryAbort do
      Raised := True;
  end;
  Expect<Boolean>(Raised).ToBe(True);
  Expect<Int64>(FShell.EnvironmentReservedBytes).ToBe(0);
  Expect<Int64>(FReservedBytes).ToBe(0);
  FMemoryBudget := 0;

  FShell.Exec('export KEEP=1234');
  Expect<Boolean>(FShell.EnvironmentReservedBytes > 0).ToBe(True);
  Expect<Int64>(FReservedBytes).ToBe(FShell.EnvironmentReservedBytes);
  FShell.Exec('unset KEEP');
  Expect<Int64>(FShell.EnvironmentReservedBytes).ToBe(0);
  Expect<Int64>(FReservedBytes).ToBe(0);

  { CR-13c: xargs parsed items obey memory budget and unwind cleanly. }
  ManyTokens := '';
  for Idx := 1 to 1000 do
    ManyTokens := ManyTokens + 'item' + IntToStr(Idx) + #10;
  Opt := DefaultSandboxShellExecOptions;
  Opt.HasStdin := True;
  Opt.Stdin := ManyTokens;
  FMemoryBudget := 4096;
  Raised := False;
  try
    FShell.Exec('xargs true', Opt);
  except
    on E: EShellTestMemoryAbort do
      Raised := True;
    on E: ESandboxShellLimitError do
      Raised := True;
  end;
  Expect<Boolean>(Raised).ToBe(True);
  Expect<Int64>(FReservedBytes).ToBe(0);
  FMemoryBudget := 0;

  { CR-14: sed ParseScript exception after address regex compile frees address handle. }
  FRegexCompileCount := 0;
  FRegexFreeCount := 0;
  FRegexFailOnCompile := 2;
  FShell.OnRegexCompile := MockRegexCompile;
  FShell.OnRegexMatch := MockRegexMatch;
  FShell.OnRegexFree := MockRegexFree;
  Raised := False;
  try
    try
      FShell.Exec('echo a | sed "/a/s/heavy/b/"');
    except
      on E: EShellTestMemoryAbort do
        Raised := True;
    end;
  finally
    FShell.OnRegexCompile := nil;
    FShell.OnRegexMatch := nil;
    FShell.OnRegexFree := nil;
  end;
  Expect<Boolean>(Raised).ToBe(True);
  Expect<Integer>(FRegexCompileCount).ToBe(2);
  Expect<Integer>(FRegexFreeCount).ToBe(1);
  Expect<Int64>(FReservedBytes).ToBe(0);

  { CR-15: deeply nested find and test expressions fail with usage error instead of recursing unboundedly. }
  ManyTokens := '';
  for Idx := 1 to 100 do
    ManyTokens := ManyTokens + '! ';
  Opt := DefaultSandboxShellExecOptions;
  Opt.HasStdin := True;
  Opt.Stdin := ManyTokens + '-name a';
  Res := FShell.Exec('xargs find /work', Opt);
  Expect<Integer>(Res.ExitCode).ToBe(2);
  Expect<Boolean>(Pos('nesting limit', Res.ErrorOutput) > 0).ToBe(True);

  Opt.Stdin := ManyTokens + '-n x';
  Res := FShell.Exec('xargs test', Opt);
  Expect<Integer>(Res.ExitCode).ToBe(2);
  Expect<Boolean>(Pos('nesting limit', Res.ErrorOutput) > 0).ToBe(True);

  ManyTokens := '';
  for Idx := 1 to 1100 do
    ManyTokens := ManyTokens + '-name a ';
  Opt.Stdin := ManyTokens;
  Res := FShell.Exec('xargs find /work', Opt);
  Expect<Integer>(Res.ExitCode).ToBe(2);
  Expect<Boolean>(Pos('complexity limit', Res.ErrorOutput) > 0).ToBe(True);

  { CR-16: valid bracket-class mismatch does not fall back to literal '['. }
  FFs.WriteAllText('/work/a', 'one');
  FFs.WriteAllText('/work/[ab]', 'literal-bracket');
  FFs.WriteAllText('/work/[open', 'unclosed');
  Res := FShell.Exec('find /work -name "[ab]"');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('/work/a'#10);
  Res := FShell.Exec('rm /work/[ab]');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<Boolean>(FFs.Exists('/work/a')).ToBe(False);
  Expect<Boolean>(FFs.Exists('/work/[ab]')).ToBe(True);
  Res := FShell.Exec('echo /work/[open');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('/work/[open'#10);

  { CR-17: same-file input/output redirection truncates before reading input. }
  FFs.WriteAllText('/work/same.txt', 'old-data'#10);
  Res := FShell.Exec('cat < /work/same.txt > /work/same.txt');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(FFs.ReadAllText('/work/same.txt')).ToBe('');

  { CR-18: grep -o uses one shared cursor across multiple patterns. }
  Res := FShell.Exec('echo a | grep -o -e a -e a');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('a'#10);

  Res := FShell.Exec('echo ab | grep -o -e b -e a');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('a'#10'b'#10);

  Res := FShell.Exec('echo foobar | grep -o -e foo -e foobar');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('foobar'#10);
end;

procedure TTestSandboxShell.TestRoundThreeRegressions;
var
  Res: TExecResult;
  Raised: Boolean;
  Payload, OptionalPat: string;
  Idx: Integer;
begin
  FFs.MakeDirectory('/work', True);

  { CR-23: retained pipeline text, file reads, and sort line copies remain
    reserved while live, reflected in peak reservation and budget enforcement. }
  Payload := StringOfChar('m', 4000) + #10;
  FFs.WriteAllText('/work/pipe.txt', Payload);
  FPeakReservedBytes := 0;
  Res := FShell.Exec('cat /work/pipe.txt | cat');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<Boolean>(FPeakReservedBytes >= Int64(Length(Payload)) * 4).ToBe(True);
  Expect<Int64>(FReservedBytes).ToBe(0);

  FPeakReservedBytes := 0;
  Res := FShell.Exec('sort /work/pipe.txt');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<Boolean>(FPeakReservedBytes >= Int64(Length(Payload)) * 4).ToBe(True);
  Expect<Int64>(FReservedBytes).ToBe(0);

  { CR-24: standalone fallback regex enforces recursion depth without overflowing stack. }
  OptionalPat := '';
  for Idx := 1 to 400 do
    OptionalPat := OptionalPat + 'a?';
  Raised := False;
  try
    FShell.Exec('echo ' + StringOfChar('a', 400) + ' | grep -E "' + OptionalPat + '"');
  except
    on E: ESandboxShellLimitError do
      Raised := True;
  end;
  Expect<Boolean>(Raised).ToBe(True);
  Expect<Int64>(FReservedBytes).ToBe(0);

  { Linear non-quantified fallback pattern of 400 chars runs iteratively without hitting depth cap. }
  Res := FShell.Exec('echo ' + StringOfChar('a', 400) + ' | grep -E "' +
    StringOfChar('a', 400) + '"');
  Expect<Integer>(Res.ExitCode).ToBe(0);

  { CR-25: redirection setup errors honor earlier stderr redirects. }
  Res := FShell.Exec('cat 2>/work/err < /missing');
  Expect<Integer>(Res.ExitCode).ToBe(1);
  Expect<string>(Res.ErrorOutput).ToBe('');
  Expect<Boolean>(Pos('/missing', FFs.ReadAllText('/work/err')) > 0).ToBe(True);

  Res := FShell.Exec('cat 2>/dev/null < /missing');
  Expect<Integer>(Res.ExitCode).ToBe(1);
  Expect<string>(Res.ErrorOutput).ToBe('');

  { CR-26: grep -o suppresses zero-length matches while still matching subsequent text. }
  Res := FShell.Exec('echo abc | grep -o "z*"');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('');

  Res := FShell.Exec('echo "a b" | grep -o -e "z*" -e "b"');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('b'#10);

  { CR-27: global sed substitution suppresses an empty match immediately after a nonempty match. }
  Res := FShell.Exec('echo a | sed "s/a*/X/g"');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('X'#10);

  Res := FShell.Exec('echo ab | sed "s/a*/X/g"');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('XbX'#10);

  Res := FShell.Exec('echo "" | sed "s/a*/X/g"');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('X'#10);

  Res := FShell.Exec('echo b | sed "s/a*/X/g"');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('XbX'#10);

  Res := FShell.Exec('echo aba | sed "s/a*/X/g"');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe('XbX'#10);
end;

procedure TTestSandboxShell.ExpectUsageError(const ACommand,
  AExpected: string);
var
  Res: TExecResult;
begin
  Res := FShell.Exec(ACommand);
  Expect<Integer>(Res.ExitCode).ToBe(2);
  Expect<string>(Res.ErrorOutput).ToBe(AExpected + #10);
end;

procedure TTestSandboxShell.ExpectOutput(const ACommand, AExpected: string);
var
  Res: TExecResult;
begin
  Res := FShell.Exec(ACommand);
  Expect<string>(Res.ErrorOutput).ToBe('');
  Expect<Integer>(Res.ExitCode).ToBe(0);
  Expect<string>(Res.Output).ToBe(AExpected);
end;

// A glob that matches nothing stays as written, and ls fails on it.
procedure TTestSandboxShell.ExpectNoMatch(const ACommand: string);
var
  Res: TExecResult;
begin
  Res := FShell.Exec(ACommand);
  Expect<Integer>(Res.ExitCode).ToBe(1);
  Expect<string>(Res.Output).ToBe('');
end;

procedure TTestSandboxShell.TestSplitFlagsNamesWholeCharacter;
begin
  ExpectUsageError('echo a | cat -' + EMOJI, 'cat: unknown option -' + EMOJI);
  ExpectUsageError('echo a | cat -n' + EMOJI,
    'cat: unknown option -' + EMOJI);
  ExpectUsageError('ls -' + EMOJI, 'ls: unknown option -' + EMOJI);
  ExpectUsageError('echo a | wc -l' + EMOJI, 'wc: unknown option -' + EMOJI);
  ExpectUsageError('echo a | tr -' + EMOJI + ' a b',
    'tr: unknown option -' + EMOJI);
  ExpectUsageError('echo a | cat -' + LONE_HIGH,
    'cat: unknown option -U+D83D');
  ExpectUsageError('echo a | cat -' + LONE_HIGH + 'x',
    'cat: unknown option -U+D83D');
  ExpectUsageError('echo a | cat -' + LONE_LOW,
    'cat: unknown option -U+DE00');
  ExpectUsageError('echo a | cat -' + SNOWMAN,
    'cat: unknown option -' + SNOWMAN);
end;

procedure TTestSandboxShell.TestOptionLoopsNameWholeCharacter;
begin
  ExpectUsageError('echo a | sort -' + EMOJI,
    'sort: unknown option -' + EMOJI);
  ExpectUsageError('echo a | sort -r' + EMOJI,
    'sort: unknown option -' + EMOJI);
  ExpectUsageError('echo a | sed -n' + EMOJI + ' p',
    'sed: unknown option -' + EMOJI);
  ExpectUsageError('echo a | grep -i' + EMOJI + ' a',
    'grep: unknown option -' + EMOJI);
  ExpectUsageError('echo a | sort -' + LONE_HIGH,
    'sort: unknown option -U+D83D');
  ExpectUsageError('echo a | sed -' + LONE_LOW + ' p',
    'sed: unknown option -U+DE00');
  ExpectUsageError('echo a | grep -' + SNOWMAN + ' a',
    'grep: unknown option -' + SNOWMAN);
end;

procedure TTestSandboxShell.TestSedScriptNamesWholeCharacter;
begin
  ExpectUsageError('echo a | sed s/a/b/' + EMOJI,
    'sed: unknown s flag: ' + EMOJI);
  ExpectUsageError('echo a | sed s/a/b/g' + EMOJI,
    'sed: unknown s flag: ' + EMOJI);
  ExpectUsageError('echo a | sed ' + EMOJI,
    'sed: unsupported sed command: ' + EMOJI);
  ExpectUsageError('echo a | sed 1' + EMOJI,
    'sed: unsupported sed command: ' + EMOJI);
  ExpectUsageError('echo a | sed s/a/b/' + LONE_HIGH,
    'sed: unknown s flag: U+D83D');
  ExpectUsageError('echo a | sed ' + LONE_LOW,
    'sed: unsupported sed command: U+DE00');
  ExpectUsageError('echo a | sed s/a/b/' + SNOWMAN,
    'sed: unknown s flag: ' + SNOWMAN);
  ExpectUsageError('echo a | sed ' + SNOWMAN,
    'sed: unsupported sed command: ' + SNOWMAN);
end;

// A lone surrogate is one character too, so it never matches half of the
// U+1F600 pair in the input, and a BMP character keeps the result it had.

procedure TTestSandboxShell.TestSedDelimiterIsWholeCharacter;
begin
  ExpectOutput('echo a | sed s' + EMOJI + 'a' + EMOJI + 'b' + EMOJI, 'b'#10);
  ExpectOutput('echo aa | sed s' + EMOJI + 'a' + EMOJI + 'b' + EMOJI + 'g',
    'bb'#10);
  ExpectOutput('echo a | sed -n s' + EMOJI + 'a' + EMOJI + 'b' + EMOJI + 'p',
    'b'#10);
  ExpectOutput('echo aaa | sed -n s' + EMOJI + 'a' + EMOJI + 'b' + EMOJI +
    '2p', 'aba'#10);
  ExpectOutput('echo x' + EMOJI + 'y | sed ''s' + EMOJI + '\' + EMOJI +
    EMOJI + '-' + EMOJI + '''', 'x-y'#10);
  ExpectOutput('echo ab | sed ''s' + EMOJI + 'b' + EMOJI + '<\' + EMOJI +
    '>' + EMOJI + 'g''', 'a<' + EMOJI + '>'#10);
  ExpectUsageError('echo a | sed s' + EMOJI + 'a' + EMOJI + 'b' + LONE_HIGH,
    'sed: unterminated s command');
  ExpectUsageError('echo a | sed ''s' + EMOJI + '[' + EMOJI + ']' + EMOJI +
    '-' + EMOJI + '''', 'sed: unknown s flag: -');
  ExpectUsageError('echo a | sed s' + EMOJI + 'a' + EMOJI + 'b' + EMOJI + 'x',
    'sed: unknown s flag: x');
  ExpectOutput('echo a | sed s' + SNOWMAN + 'a' + SNOWMAN + 'b' + SNOWMAN,
    'b'#10);
  ExpectUsageError('echo a | sed ''s' + SNOWMAN + '[' + SNOWMAN + ']' +
    SNOWMAN + '-' + SNOWMAN + '''', 'sed: unknown s flag: -');
  ExpectOutput('echo a' + EMOJI + 'b | sed s' + LONE_LOW + EMOJI + LONE_LOW +
    'X' + LONE_LOW, 'aXb'#10);
  ExpectOutput('echo a | sed ''s' + LONE_HIGH + 'a' + LONE_HIGH + '\' +
    LONE_HIGH + LONE_HIGH + '''', LONE_HIGH + #10);
end;

procedure TTestSandboxShell.TestSedTransliteratesWholeCharacters;
begin
  ExpectOutput('echo a' + EMOJI + ' | sed y/a' + EMOJI + '/bc/', 'bc'#10);
  ExpectOutput('echo ab | sed y/ab/' + EMOJI + 'x/', EMOJI + 'x'#10);
  ExpectOutput('echo ab | sed y' + EMOJI + 'ab' + EMOJI + 'xy' + EMOJI,
    'xy'#10);
  ExpectOutput('echo ' + EMOJI + GRINNING + ' | sed y/' + EMOJI + '/x/',
    'x' + GRINNING + #10);
  ExpectOutput('echo a' + EMOJI + ' | sed ''y' + EMOJI + 'a\' + EMOJI +
    EMOJI + 'bc' + EMOJI + '''', 'bc'#10);
  ExpectUsageError('echo ab | sed y/ab/' + EMOJI + '/',
    'sed: y transform strings are not the same length');
  ExpectUsageError('echo a | sed y/a' + EMOJI + '/bcd/',
    'sed: y transform strings are not the same length');
  ExpectOutput('echo a' + SNOWMAN + ' | sed y/a' + SNOWMAN + '/bc/', 'bc'#10);
  ExpectOutput('echo ' + EMOJI + ' | sed y/' + LONE_HIGH + '/x/',
    EMOJI + #10);
  ExpectOutput('echo ' + EMOJI + ' | sed y/' + LONE_LOW + '/x/', EMOJI + #10);
  ExpectOutput('echo ' + LONE_HIGH + EMOJI + ' | sed y/' + LONE_HIGH + '/x/',
    'x' + EMOJI + #10);
end;

procedure TTestSandboxShell.TestSortDelimiterIsWholeCharacter;
begin
  ExpectOutput('printf ''a' + EMOJI + 'c\nb' + EMOJI + 'a\n'' | sort -t ' +
    EMOJI + ' -k2', 'b' + EMOJI + 'a'#10'a' + EMOJI + 'c'#10);
  ExpectOutput('printf ''a' + EMOJI + 'c\nb' + EMOJI + 'a\n'' | sort -t' +
    EMOJI + ' -k2', 'b' + EMOJI + 'a'#10'a' + EMOJI + 'c'#10);
  ExpectOutput('printf ''a' + EMOJI + '10\nb' + EMOJI + '9\n'' | sort -t ' +
    EMOJI + ' -k2 -n', 'b' + EMOJI + '9'#10'a' + EMOJI + '10'#10);
  ExpectOutput('printf ''x' + EMOJI + 'b' + EMOJI + '1\ny' + EMOJI + 'a' +
    EMOJI + '2\n'' | sort -t ' + EMOJI + ' -k2,2',
    'y' + EMOJI + 'a' + EMOJI + '2'#10'x' + EMOJI + 'b' + EMOJI + '1'#10);
  ExpectOutput('printf ''a' + SNOWMAN + 'c\nb' + SNOWMAN + 'a\n'' | sort -t' +
    SNOWMAN + ' -k2', 'b' + SNOWMAN + 'a'#10'a' + SNOWMAN + 'c'#10);
  ExpectOutput('printf ''b' + EMOJI + 'a\na' + EMOJI + 'c\n'' | sort -t ' +
    LONE_HIGH + ' -k2', 'a' + EMOJI + 'c'#10'b' + EMOJI + 'a'#10);
  ExpectOutput('printf ''b' + EMOJI + 'a\na' + EMOJI + 'c\n'' | sort -t ' +
    LONE_LOW + ' -k2', 'a' + EMOJI + 'c'#10'b' + EMOJI + 'a'#10);
  ExpectOutput('printf ''a' + LONE_HIGH + 'c\nb' + LONE_HIGH +
    'a\n'' | sort -t ' + LONE_HIGH + ' -k2',
    'b' + LONE_HIGH + 'a'#10'a' + LONE_HIGH + 'c'#10);
end;

procedure TTestSandboxShell.TestCutDelimiterIsWholeCharacter;
begin
  ExpectOutput('echo a' + EMOJI + 'b | cut -d ' + EMOJI + ' -f2', 'b'#10);
  ExpectOutput('echo a' + EMOJI + 'b | cut -d' + EMOJI + ' -f2', 'b'#10);
  ExpectOutput('echo a' + EMOJI + 'b' + EMOJI + 'c | cut -d ' + EMOJI +
    ' -f1,3', 'a' + EMOJI + 'c'#10);
  ExpectOutput('printf ''abc\na' + EMOJI + 'b\n'' | cut -s -d ' + EMOJI +
    ' -f1', 'a'#10);
  ExpectOutput('echo a' + SNOWMAN + 'b' + SNOWMAN + 'c | cut -d ' + SNOWMAN +
    ' -f1,3', 'a' + SNOWMAN + 'c'#10);
  ExpectOutput('echo a' + EMOJI + 'b | cut -d ' + LONE_HIGH + ' -f2',
    'a' + EMOJI + 'b'#10);
  ExpectOutput('echo a' + EMOJI + 'b | cut -d ' + LONE_LOW + ' -f2',
    'a' + EMOJI + 'b'#10);
  ExpectOutput('echo a' + EMOJI + 'b' + LONE_LOW + 'c | cut -d ' + LONE_LOW +
    ' -f2', 'c'#10);
end;

procedure TTestSandboxShell.TestPrintfCharacterIsWholeCharacter;
begin
  ExpectOutput('printf %c ' + EMOJI + 'x', EMOJI);
  ExpectOutput('printf %c ' + EMOJI, EMOJI);
  ExpectOutput('printf %c%c ' + EMOJI + ' b', EMOJI + 'b');
  ExpectOutput('printf %c ' + SNOWMAN + 'x', SNOWMAN);
  ExpectOutput('printf %c ' + LONE_HIGH + 'x', LONE_HIGH);
  ExpectOutput('printf %c ' + LONE_LOW + 'x', LONE_LOW);
end;

procedure TTestSandboxShell.TestWcCountsWholeCharacters;
begin
  ExpectOutput('printf a' + EMOJI + ' | wc -m', '2'#10);
  ExpectOutput('printf a' + SNOWMAN + ' | wc -m', '2'#10);
  ExpectOutput('printf ' + LONE_LOW + EMOJI + LONE_HIGH + ' | wc -m', '3'#10);
end;

procedure TTestSandboxShell.TestGlobsMatchWholeCharacters;
begin
  FFs.MakeDirectory('/e', True);
  FFs.WriteAllText('/e/' + EMOJI, 'z');
  FFs.MakeDirectory('/s', True);
  FFs.WriteAllText('/s/' + SNOWMAN, 'z');
  FFs.MakeDirectory('/h', True);
  FFs.WriteAllText('/h/' + LONE_HIGH, 'z');
  ExpectOutput('cd /e && ls ?', EMOJI + #10);
  ExpectOutput('cd /e && ls [' + EMOJI + ']', EMOJI + #10);
  ExpectOutput('cd /e && ls [!a]', EMOJI + #10);
  ExpectOutput('cd /e && ls [a-' + EMOJI + ']', EMOJI + #10);
  ExpectOutput('find /e -type f -name ''?''', '/e/' + EMOJI + #10);
  ExpectOutput('find /e -type f -name ''[' + EMOJI + ']''',
    '/e/' + EMOJI + #10);
  ExpectOutput('find /e -type f -name ''[a-' + EMOJI + ']''',
    '/e/' + EMOJI + #10);
  ExpectOutput('grep -r --include=''?'' z /e', '/e/' + EMOJI + ':z'#10);
  ExpectOutput('find /e -type f -iname ''[' + EMOJI + ']''',
    '/e/' + EMOJI + #10);
  ExpectOutput('find /e -type f -path ''/e/?''', '/e/' + EMOJI + #10);
  FFs.MakeDirectory('/x/' + EMOJI, True);
  FFs.WriteAllText('/x/' + EMOJI + '/f', 'z');
  FFs.WriteAllText('/x/ab', 'z');
  ExpectOutput('grep -r --exclude-dir=''?'' z /x', '/x/ab:z'#10);
  ExpectNoMatch('cd /e && ls ??');
  ExpectNoMatch('cd /e && ls *' + LONE_LOW);
  ExpectNoMatch('cd /e && ls [' + LONE_HIGH + ']*');
  ExpectNoMatch('cd /e && ls ' + LONE_HIGH + '*');
  ExpectOutput('find /e -type f -name ''' + LONE_HIGH + '*''', '');
  ExpectOutput('find /e -type f -name ''*' + LONE_LOW + '''', '');
  ExpectOutput('cd /s && ls ? [' + SNOWMAN + '] [a-' + SNOWMAN + ']',
    SNOWMAN + #10 + SNOWMAN + #10 + SNOWMAN + #10);
  ExpectOutput('find /s -type f -name ''?''', '/s/' + SNOWMAN + #10);
  ExpectOutput('cd /h && ls ? [' + LONE_HIGH + ']',
    LONE_HIGH + #10 + LONE_HIGH + #10);
end;

// Guards: these refusals read the same before and after a character outside
// the BMP became one character, and name nothing by half.
procedure TTestSandboxShell.TestTwoCharacterDelimitersStillRefused;
begin
  ExpectUsageError('echo a | sort -t ' + EMOJI + EMOJI,
    'sort: -t requires a single character delimiter');
  ExpectUsageError('echo a | sort -t ab',
    'sort: -t requires a single character delimiter');
  ExpectUsageError('echo a | sort -t' + EMOJI + EMOJI,
    'sort: unknown option -t');
  ExpectUsageError('echo a | sort -tab', 'sort: unknown option -t');
  ExpectUsageError('echo a | cut -d ' + EMOJI + EMOJI + ' -f1',
    'cut: -d requires a single character delimiter');
  ExpectUsageError('echo a | cut -d' + EMOJI + EMOJI + ' -f1',
    'cut: -d requires a single character delimiter');
  ExpectUsageError('echo a | cut -dab -f1',
    'cut: -d requires a single character delimiter');
end;

// GNU sed's answers: the matches before the number stay, that one and every
// one after it are replaced; a line with fewer matches stays as it is.
procedure TTestSandboxShell.TestSedNumberAndGlobalFlag;
begin
  ExpectOutput('echo aaaa | sed s/a/b/2g', 'abbb'#10);
  ExpectOutput('echo aaaa | sed s/a/b/g2', 'abbb'#10);
  ExpectOutput('echo aaaa | sed s/a/b/4g', 'aaab'#10);
  ExpectOutput('echo aaaa | sed s/a/b/1g', 'bbbb'#10);
  ExpectOutput('echo aaaa | sed s/a/b/5g', 'aaaa'#10);
  ExpectOutput('echo aaaa | sed -n s/a/b/3gp', 'aabb'#10);
  ExpectOutput('echo aaaa | sed -n s/a/b/5gp', '');
  ExpectOutput('echo aaaa | sed -n s/a/b/2pg', 'abbb'#10);
  ExpectOutput('echo abc | sed s/x*/-/2g', 'a-b-c-'#10);
  ExpectOutput('echo abc | sed s/x*/-/3g', 'ab-c-'#10);
  ExpectOutput('echo abc | sed s/b*/-/2g', 'a-c-'#10);
  ExpectUsageError('echo aaaa | sed s/a/b/0g',
    'sed: invalid s occurrence count: 0');
  // Guards: a number alone, g alone and neither keep their results.
  ExpectOutput('echo aaaa | sed s/a/b/2', 'abaa'#10);
  ExpectOutput('echo aaaa | sed s/a/b/g', 'bbbb'#10);
  ExpectOutput('echo aaaa | sed s/a/b/', 'baaa'#10);
  ExpectOutput('echo aaaa | sed s/a/b/5', 'aaaa'#10);
end;

// GNU sed reads the flags after s the same way: one number, g and p once
// each, i and I as often as given, and blanks before any flag skipped.
procedure TTestSandboxShell.TestSedSecondNumberRefused;
begin
  ExpectUsageError('echo aaaa | sed s/a/b/2p3',
    'sed: repeated s occurrence count: 3');
  ExpectUsageError('echo aaaa | sed s/a/b/2g3',
    'sed: repeated s occurrence count: 3');
  ExpectUsageError('echo aaaa | sed s/a/b/1i2',
    'sed: repeated s occurrence count: 2');
  ExpectUsageError('echo aaaa | sed s/a/b/2I03',
    'sed: repeated s occurrence count: 03');
  ExpectUsageError('echo aaaa | sed ''s/a/b/2 3''',
    'sed: repeated s occurrence count: 3');
  // Guard: digits next to each other are one number.
  ExpectOutput('echo aaaaaaaaaaaaa | sed s/a/b/12', 'aaaaaaaaaaaba'#10);
end;

procedure TTestSandboxShell.TestSedRepeatedGlobalOrPrintRefused;
begin
  ExpectUsageError('echo aaaa | sed s/a/b/gg', 'sed: repeated s flag: g');
  ExpectUsageError('echo aaaa | sed s/a/b/g2g', 'sed: repeated s flag: g');
  ExpectUsageError('echo aaaa | sed ''s/a/b/g g''',
    'sed: repeated s flag: g');
  ExpectUsageError('echo aaaa | sed s/a/b/pp', 'sed: repeated s flag: p');
  ExpectUsageError('echo aaaa | sed -n s/a/b/p2p', 'sed: repeated s flag: p');
  ExpectUsageError('echo aaaa | sed ''s/a/b/p p''',
    'sed: repeated s flag: p');
  ExpectOutput('echo Aaaa | sed s/a/b/iI', 'baaa'#10);
  ExpectOutput('echo Aaaa | sed s/a/b/ii2', 'Abaa'#10);
  // Guards: one number with g, p and i in any order.
  ExpectOutput('echo AaAa | sed s/a/b/i2g', 'Abbb'#10);
  ExpectOutput('echo aaaa | sed -n s/a/b/g2p', 'abbb'#10);
end;

procedure TTestSandboxShell.TestSedNumberTakenByItsValue;
begin
  ExpectOutput('echo aaaa | sed s/a/b/02', 'abaa'#10);
  ExpectOutput('echo aaaa | sed s/a/b/002g', 'abbb'#10);
  ExpectOutput('echo aaaaaaaaaaaa | sed s/a/b/010', 'aaaaaaaaabaa'#10);
  ExpectOutput('echo aaaa | sed s/a/b/0002147483647', 'aaaa'#10);
  ExpectUsageError('echo aaaa | sed s/a/b/0',
    'sed: invalid s occurrence count: 0');
  ExpectUsageError('echo aaaa | sed s/a/b/00',
    'sed: invalid s occurrence count: 0');
  ExpectUsageError('echo aaaa | sed s/a/b/g0',
    'sed: invalid s occurrence count: 0');
  ExpectUsageError('echo aaaa | sed s/a/b/2147483648',
    'sed: s occurrence count overflow');
  ExpectUsageError('echo aaaa | sed s/a/b/0002147483648',
    'sed: s occurrence count overflow');
  ExpectUsageError('echo aaaa | sed s/a/b/99999999999999999999',
    'sed: s occurrence count overflow');
end;

procedure TTestSandboxShell.TestSedBlanksBeforeFlags;
begin
  ExpectOutput('echo aaaa | sed ''s/a/b/ g''', 'bbbb'#10);
  ExpectOutput('echo aaaa | sed ''s/a/b/2 g''', 'abbb'#10);
  ExpectOutput('echo aaaa | sed ''s/a/b/'#9'2'#9'g''', 'abbb'#10);
  ExpectOutput('echo aaaa | sed ''s/a/b/ g p ''', 'bbbb'#10'bbbb'#10);
  ExpectOutput('echo aaaa | sed -e ''s/a/b/ 2'' -e p',
    'abaa'#10'abaa'#10);
  // Guards: a blank before a ; or a line break still ends the flags.
  ExpectOutput('echo aaaa | sed ''s/a/b/g ;p''', 'bbbb'#10'bbbb'#10);
  ExpectOutput('echo aaaa | sed ''s/a/b/2 '#10'p''', 'abaa'#10'abaa'#10);
  ExpectOutput('echo aaaa | sed ''s/a/b/g'#13#10'p''', 'bbbb'#10'bbbb'#10);
  // A carriage return alone ends the flags too; it is no blank.
  ExpectOutput('echo xyz | sed ''s/a/b/'#13'p''', 'xyz'#10'xyz'#10);
  // After a blank, p and a number are flags of s, not commands: the line
  // with no match is printed once, as GNU sed prints it.
  ExpectOutput('echo xyz | sed ''s/a/b/ p''', 'xyz'#10);
  // Any other command after a blank is an unknown flag; w, e and m stay
  // refused.
  ExpectUsageError('echo aaaa | sed ''s/a/b/ s/a/c/''',
    'sed: unknown s flag: s');
  ExpectUsageError('echo aaaa | sed ''s/a/b/ w''', 'sed: unknown s flag: w');
  ExpectUsageError('echo aaaa | sed s/a/b/e', 'sed: unknown s flag: e');
  ExpectUsageError('echo aaaa | sed ''s/a/b/ m''', 'sed: unknown s flag: m');
end;

// After a command, blanks and then a ;, a line feed, a carriage return or the
// end of its script may follow, and nothing else. GNU sed and macOS sed refuse
// each script refused here.
procedure TTestSandboxShell.TestSedCommandWithoutSeparatorRefused;
var
  Res: TExecResult;
begin
  ExpectUsageError('printf ''a\nb\n'' | sed pp',
    'sed: extra characters after p command: p');
  ExpectUsageError('printf ''a\nb\n'' | sed ''p p''',
    'sed: extra characters after p command: p');
  ExpectUsageError('printf ''a\nb\n'' | sed ''p'#9'p''',
    'sed: extra characters after p command: p');
  ExpectUsageError('printf ''a\nb\n'' | sed pd',
    'sed: extra characters after p command: d');
  ExpectUsageError('printf ''a\nb\n'' | sed =p',
    'sed: extra characters after = command: p');
  ExpectUsageError('printf ''a\nb\n'' | sed dp',
    'sed: extra characters after d command: p');
  ExpectUsageError('printf ''a\nb\n'' | sed qp',
    'sed: extra characters after q command: p');
  ExpectUsageError('printf ''a\nb\n'' | sed 3p5p',
    'sed: extra characters after p command: 5');
  ExpectUsageError('printf ''a\nb\n'' | sed ''$!pp''',
    'sed: extra characters after p command: p');
  ExpectUsageError('printf ''a\nb\n'' | sed ''p$p''',
    'sed: extra characters after p command: $');
  ExpectUsageError('printf ''a\nb\n'' | sed p/a/p',
    'sed: extra characters after p command: /');
  ExpectUsageError('printf ''a\nb\n'' | sed ''p!p''',
    'sed: extra characters after p command: !');
  ExpectUsageError('printf ''a\nb\n'' | sed y/a/b/p',
    'sed: extra characters after y command: p');
  ExpectUsageError('printf ''a\nb\n'' | sed ''y/a/b/ p''',
    'sed: extra characters after y command: p');
  ExpectUsageError('printf ''a\nb\n'' | sed -n ''p;pp''',
    'sed: extra characters after p command: p');
  // The first such command is the one named, in a later -e script too.
  ExpectUsageError('printf ''a\nb\n'' | sed ''pd;qp''',
    'sed: extra characters after p command: d');
  ExpectUsageError('printf ''a\nb\n'' | sed -e p -e pp',
    'sed: extra characters after p command: p');
  // An error in one -e script is kept while the next one parses.
  ExpectUsageError('printf ''a\nb\n'' | sed -e pp -e p',
    'sed: extra characters after p command: p');
  // Nothing is printed: the script is refused before any line is read.
  Res := FShell.Exec('printf ''a\nb\n'' | sed pd');
  Expect<string>(Res.Output).ToBe('');
end;

// Guards: these pass on main too, and pin the separators the rule must still
// take after a command.
procedure TTestSandboxShell.TestSedSeparatorsBetweenCommands;
begin
  ExpectOutput('printf ''a\nb\n'' | sed ''p;p''', 'a'#10'a'#10'a'#10'b'#10'b'#10'b'#10);
  ExpectOutput('printf ''a\nb\n'' | sed ''p ;'#9'p''', 'a'#10'a'#10'a'#10'b'#10'b'#10'b'#10);
  ExpectOutput('printf ''a\nb\n'' | sed ''p'#10'p''', 'a'#10'a'#10'a'#10'b'#10'b'#10'b'#10);
  ExpectOutput('printf ''a\nb\n'' | sed ''p '#13#10'p''', 'a'#10'a'#10'a'#10'b'#10'b'#10'b'#10);
  // A carriage return alone ends a command too, as it ends the flags of s.
  ExpectOutput('printf ''a\nb\n'' | sed ''p'#13'p''', 'a'#10'a'#10'a'#10'b'#10'b'#10'b'#10);
  ExpectOutput('printf ''a\nb\n'' | sed '';;'#10'p ;;'#10'''', 'a'#10'a'#10'b'#10'b'#10);
  ExpectOutput('printf ''a\nb\n'' | sed ''p ''', 'a'#10'a'#10'b'#10'b'#10);
  ExpectOutput('printf ''1\n2\n3\n4\n5\n'' | sed ''3p;5p''',
    '1'#10'2'#10'3'#10'3'#10'4'#10'5'#10'5'#10);
  ExpectOutput('printf ''a\nb\n'' | sed ''y/a/b/;p''', 'b'#10'b'#10'b'#10'b'#10);
  ExpectOutput('printf ''a\nb\n'' | sed ''q ;p''', 'a'#10);
  ExpectOutput('printf ''a\nb\n'' | sed ''='#10'd''', '1'#10'2'#10);
  ExpectOutput('printf ''a\nb\n'' | sed -e p -e d', 'a'#10'b'#10);
  ExpectOutput('printf ''a\nb\n'' | sed -e ''p '' -e ''p;'' -e d',
    'a'#10'a'#10'b'#10'b'#10);
  ExpectOutput('printf ''a\nb\n'' | sed -n -e p -e ''$p''', 'a'#10'b'#10'b'#10);
end;

// What follows a command may itself be refused, as an unsupported command or
// an address with no command. That error is kept, from a later -e too, so a
// script main refused keeps its message. Guards: these pass on main too, and
// fail when the new error is given at once or after each -e script.
procedure TTestSandboxShell.TestSedEarlierRefusalKeepsItsMessage;
begin
  ExpectUsageError('printf ''a\nb\n'' | sed pz', 'sed: unsupported sed command: z');
  ExpectUsageError('printf ''a\nb\n'' | sed p5', 'sed: missing command');
  ExpectUsageError('printf ''a\nb\n'' | sed ''p}''', 'sed: unsupported sed command: }');
  ExpectUsageError('printf ''a\nb\n'' | sed ''p#x''', 'sed: unsupported sed command: #');
  ExpectUsageError('printf ''a\nb\n'' | sed -e pp -e z',
    'sed: unsupported sed command: z');
end;

// q takes at most one address. GNU sed and macOS sed refuse each script
// refused here, with ! too and whichever line or pattern each address names.
procedure TTestSandboxShell.TestSedQuitAfterTwoAddressesRefused;
var
  Res: TExecResult;
begin
  ExpectUsageError('printf ''a\nb\n'' | sed 1,2q',
    'sed: q command only uses one address');
  ExpectUsageError('printf ''a\nb\n'' | sed /a/,/b/q',
    'sed: q command only uses one address');
  ExpectUsageError('printf ''a\nb\n'' | sed 2,1q',
    'sed: q command only uses one address');
  ExpectUsageError('printf ''a\nb\n'' | sed ''1,$q''',
    'sed: q command only uses one address');
  ExpectUsageError('printf ''a\nb\n'' | sed ''$,/a/q''',
    'sed: q command only uses one address');
  ExpectUsageError('printf ''a\nb\n'' | sed ''1,2!q''',
    'sed: q command only uses one address');
  ExpectUsageError('printf ''a\nb\n'' | sed ''/a/,$ ! q''',
    'sed: q command only uses one address');
  ExpectUsageError('printf ''a\nb\n'' | sed ''1 , 2 q''',
    'sed: q command only uses one address');
  ExpectUsageError('printf ''a\nb\n'' | sed ''p;1,2q;p''',
    'sed: q command only uses one address');
  ExpectUsageError('printf ''a\nb\n'' | sed ''p'#10'1,2q''',
    'sed: q command only uses one address');
  ExpectUsageError('printf ''a\nb\n'' | sed -n 1,2q',
    'sed: q command only uses one address');
  // In a later -e script too, and in an earlier one before a script that runs.
  ExpectUsageError('printf ''a\nb\n'' | sed -e p -e 1,2q',
    'sed: q command only uses one address');
  ExpectUsageError('printf ''a\nb\n'' | sed -e 1,2q -e p',
    'sed: q command only uses one address');
  // Nothing is printed: the script is refused before any line is read.
  Res := FShell.Exec('printf ''a\nb\n'' | sed ''p;1,2q''');
  Expect<string>(Res.Output).ToBe('');
  Res := FShell.Exec('printf ''a\nb\n'' | sed -e p -e 1,2q');
  Expect<string>(Res.Output).ToBe('');
  // The script is refused before a file is read or written, as GNU sed and
  // macOS sed refuse it: a missing file is not reported, and -i leaves the
  // file as it was.
  ExpectUsageError('sed 1,2q /missing.txt', 'sed: q command only uses one address');
  FShell.Exec('printf ''a\nb\n'' > /quit.txt');
  ExpectUsageError('sed -i 1,2q /quit.txt', 'sed: q command only uses one address');
  ExpectOutput('cat /quit.txt', 'a'#10'b'#10);
end;

// Guards: these pass on main too, and pin q with one address or none, and the
// other commands with two, = included, which GNU sed takes with two.
procedure TTestSandboxShell.TestSedQuitWithOneAddressOrNone;
begin
  ExpectOutput('printf ''a\nb\n'' | sed q', 'a'#10);
  ExpectOutput('printf ''a\nb\n'' | sed 1q', 'a'#10);
  ExpectOutput('printf ''a\nb\n'' | sed ''$q''', 'a'#10'b'#10);
  ExpectOutput('printf ''a\nb\n'' | sed /b/q', 'a'#10'b'#10);
  ExpectOutput('printf ''a\nb\n'' | sed ''1!q''', 'a'#10'b'#10);
  ExpectOutput('printf ''a\nb\nc\n'' | sed ''2 ! q''', 'a'#10);
  ExpectOutput('printf ''a\nb\nc\n'' | sed -e p -e 2q', 'a'#10'a'#10'b'#10'b'#10);
  ExpectOutput('printf ''a\nb\nc\n'' | sed -n ''p;2q''', 'a'#10'b'#10);
  ExpectOutput('printf ''a\nb\nc\n'' | sed 1,2=', '1'#10'a'#10'2'#10'b'#10'c'#10);
  ExpectOutput('printf ''a\nb\nc\n'' | sed -n ''/a/,/b/=''', '1'#10'2'#10);
  ExpectOutput('printf ''a\nb\nc\n'' | sed -n 1,2p', 'a'#10'b'#10);
  ExpectOutput('printf ''a\nb\nc\n'' | sed ''1,2!d''', 'a'#10'b'#10);
  ExpectOutput('printf ''a\nb\nc\n'' | sed 2,3s/./x/', 'a'#10'x'#10'x'#10);
  ExpectOutput('printf ''a\nb\nc\n'' | sed 1,2y/ab/ba/', 'b'#10'a'#10'c'#10);
end;

// A script main refused for another reason keeps that error, whichever comes
// first, as #3341's extra characters do. Guards: these pass on main too, and
// fail when q's error is given at once, and 1,2qp and 1,2q;pp when it is
// reported before the extra-characters error.
procedure TTestSandboxShell.TestSedOtherRefusalBeforeQuitAddresses;
begin
  ExpectUsageError('printf ''a\nb\n'' | sed ''1,2q;z''',
    'sed: unsupported sed command: z');
  ExpectUsageError('printf ''a\nb\n'' | sed ''1,2q;5''', 'sed: missing command');
  ExpectUsageError('printf ''a\nb\n'' | sed 1,2qp',
    'sed: extra characters after q command: p');
  ExpectUsageError('printf ''a\nb\n'' | sed ''1,2q;pp''',
    'sed: extra characters after p command: p');
  ExpectUsageError('printf ''a\nb\n'' | sed -e 1,2q -e z',
    'sed: unsupported sed command: z');
end;

procedure TTestSandboxShell.TestSedEmptyMatchStepsWholeCharacter;
begin
  ExpectOutput('echo ' + EMOJI + ' | sed s/x*/-/g', '-' + EMOJI + '-'#10);
  ExpectOutput('echo a' + EMOJI + 'b | sed s/x*/-/2g',
    'a-' + EMOJI + '-b-'#10);
  ExpectOutput('echo ' + EMOJI + EMOJI + ' | sed s/x*/-/3',
    EMOJI + EMOJI + '-'#10);
  ExpectOutput('echo ' + SNOWMAN + ' | sed s/x*/-/g', '-' + SNOWMAN + '-'#10);
  ExpectOutput('echo ' + LONE_HIGH + EMOJI + ' | sed s/x*/-/g',
    '-' + LONE_HIGH + '-' + EMOJI + '-'#10);
  // The empty match right after the b steps over the whole pair.
  ExpectOutput('echo b' + EMOJI + ' | sed s/b*/-/g', '-' + EMOJI + '-'#10);
end;

procedure TTestSandboxShell.TestCutCharactersAreWhole;
begin
  ExpectOutput('printf ''a' + EMOJI + 'b\n'' | cut -c 2', EMOJI + #10);
  ExpectOutput('printf ''a' + EMOJI + 'b\n'' | cut -c 1,3', 'ab'#10);
  ExpectOutput('printf ''a' + EMOJI + 'b\n'' | cut -c 2-', EMOJI + 'b'#10);
  ExpectOutput('printf ''a' + EMOJI + 'b\n'' | cut -c -2', 'a' + EMOJI + #10);
  ExpectOutput('printf ''' + EMOJI + GRINNING + EMOJI + '\n'' | cut -c 2-3',
    GRINNING + EMOJI + #10);
  ExpectOutput('printf ''a' + EMOJI + 'b\n'' | cut -c3', 'b'#10);
  ExpectOutput('printf ''a' + LONE_HIGH + 'b\n'' | cut -c 2',
    LONE_HIGH + #10);
  ExpectOutput('printf ''' + LONE_LOW + EMOJI + '\n'' | cut -c 2',
    EMOJI + #10);
  ExpectOutput('printf ''a' + SNOWMAN + 'b\n'' | cut -c 2', SNOWMAN + #10);
end;

procedure TTestSandboxShell.TestTrTranslatesWholeCharacters;
begin
  ExpectOutput('printf ''a' + EMOJI + 'b'' | tr ' + EMOJI + ' x', 'axb');
  ExpectOutput('printf ab | tr b ' + EMOJI, 'a' + EMOJI);
  ExpectOutput('printf ''a' + EMOJI + EMOJI + 'b'' | tr -s ' + EMOJI,
    'a' + EMOJI + 'b');
  ExpectOutput('printf ''a' + EMOJI + 'b'' | tr -d ' + EMOJI, 'ab');
  ExpectOutput('printf ''a' + EMOJI + GRINNING + 'b'' | tr -d ' + EMOJI,
    'a' + GRINNING + 'b');
  ExpectOutput('printf ''' + EMOJI + 'a'' | tr ' + EMOJI + 'a ' + GRINNING +
    'b', GRINNING + 'b');
  ExpectOutput('printf ''aa' + EMOJI + EMOJI + ''' | tr -s a',
    'a' + EMOJI + EMOJI);
  ExpectOutput('printf ''a' + SNOWMAN + 'b'' | tr ' + SNOWMAN + ' x', 'axb');
  ExpectOutput('printf ''' + EMOJI + ''' | tr ' + LONE_HIGH + ' x', EMOJI);
  ExpectOutput('printf ''' + EMOJI + ''' | tr -d ' + LONE_LOW, EMOJI);
  ExpectOutput('printf ''' + LONE_HIGH + 'a' + EMOJI + ''' | tr ' +
    LONE_HIGH + ' x', 'xa' + EMOJI);
end;

procedure TTestSandboxShell.TestTrRangeLimitCountsWholeCharacters;
const
  // U+20600 is 4,096 code points above U+1F600, and U+20601 one more.
  LIMIT_END = #$D841#$DE00;
  PAST_LIMIT_END = #$D841#$DE01;

  function RangeRefusal(const ACommand: string): string;
  begin
    Result := '';
    try
      FShell.Exec(ACommand);
    except
      on E: ESandboxShellLimitError do
        Result := E.Message;
    end;
  end;

begin
  ExpectOutput('printf ''x' + EMOJI + ''' | tr ''' + EMOJI + '-' +
    LIMIT_END + ''' y', 'xy');
  Expect<string>(RangeRefusal('printf x | tr ''' + EMOJI + '-' +
    PAST_LIMIT_END + ''' y')).ToBe('tr range too large');
  Expect<string>(RangeRefusal('printf a | tr ''a-' + EMOJI + ''' x'))
    .ToBe('tr range too large');
  Expect<Int64>(FReservedBytes).ToBe(FShell.EnvironmentReservedBytes);
end;

procedure TTestSandboxShell.TestTrBalancesMemoryWhenRefused;
const
  COMMANDS: array[0..1] of string = ('tr -s ' + EMOJI, 'tr a ' + EMOJI);
var
  Opt: TSandboxShellExecOptions;
  Res: TExecResult;
  CommandIdx, Idx, Reserves: Integer;
  Raised: Boolean;
begin
  // Each reserve the code-point path makes, the copy of the squeeze set
  // included, is refused in turn; every refusal leaves the count where it was.
  Opt := DefaultSandboxShellExecOptions;
  Opt.HasStdin := True;
  Opt.Stdin := 'a' + EMOJI + EMOJI + 'b';
  for CommandIdx := Low(COMMANDS) to High(COMMANDS) do
  begin
    FMemoryReserveCount := 0;
    FMemoryFailAfterReserves := 0;
    Res := FShell.Exec(COMMANDS[CommandIdx], Opt);
    Expect<Integer>(Res.ExitCode).ToBe(0);
    Expect<Int64>(FReservedBytes).ToBe(FShell.EnvironmentReservedBytes);
    Reserves := FMemoryReserveCount;
    Expect<Boolean>(Reserves >= 2).ToBe(True);
    for Idx := 1 to Reserves do
    begin
      FMemoryReserveCount := 0;
      FMemoryFailAfterReserves := Idx;
      Raised := False;
      try
        FShell.Exec(COMMANDS[CommandIdx], Opt);
      except
        on E: EShellTestMemoryAbort do
          Raised := True;
      end;
      Expect<Boolean>(Raised).ToBe(True);
      Expect<Int64>(FReservedBytes).ToBe(FShell.EnvironmentReservedBytes);
    end;
  end;
  FMemoryFailAfterReserves := 0;
end;

procedure TTestSandboxShell.TestTrSetsHoldWholeCharacters;
begin
  ExpectOutput('printf ''' + EMOJI + GRINNING + ''' | tr ''' + EMOJI + '-' +
    GRINNING + ''' xy', 'xy');
  ExpectOutput('printf ''a' + EMOJI + 'b'' | tr -c a x', 'axx');
  ExpectOutput('printf ''a' + EMOJI + 'b'' | tr -cd a', 'a');
  ExpectOutput('printf ''a' + EMOJI + EMOJI + 'b'' | tr -cs a x', 'ax');
  ExpectOutput('printf ''a' + EMOJI + ''' | tr -d ''[:alpha:]''', EMOJI);
  ExpectOutput('printf ''a' + EMOJI + ''' | tr -c ''[:alpha:]'' x', 'ax');
  ExpectOutput('printf abc | tr abc ' + EMOJI, EMOJI + EMOJI + EMOJI);
  ExpectOutput('printf ''ab' + EMOJI + ''' | tr ''a' + EMOJI + ''' x',
    'xbx');
  ExpectOutput('printf ''ab' + EMOJI + ''' | tr -c b ' + GRINNING,
    GRINNING + 'b' + GRINNING);
  ExpectOutput('printf ''' + LONE_HIGH + EMOJI + ''' | tr -c ' + LONE_HIGH +
    ' x', LONE_HIGH + 'x');
end;

procedure TDeepShellThread.RunFromHere;
var
  Index: Integer;
begin
  for Index := 0 to High(FCommands) do
    try
      if FShell.Exec(FCommands[Index]).ExitCode <> 0 then
        FFailure := FCommands[Index];
    except
      on E: ESandboxShellStackLow do
        Inc(FRefusals[Index]);
      {$IFNDEF PRODUCTION}
      { a build with Free Pascal's own check of the stack, which keeps as much
        of a stack this small }
      on E: EStackOverflow do
        Inc(FRefusals[Index]);
      {$ENDIF}
      on E: Exception do
        FFailure := FCommands[Index] + ': ' + E.Message;
    end;
end;

{ Uses the stack down to FScriptsEnd, then runs the commands at each step on
  the way back. }
procedure TDeepShellThread.GoDown;
var
  Used: array[0..1023] of Byte;
begin
  FillChar(Used, SizeOf(Used), 1);
  if NativeStackPosition > FScriptsEnd then
    GoDown;
  if Used[High(Used)] = 1 then
    RunFromHere;
end;

procedure TDeepShellThread.Execute;
var
  Bottom, Size: NativeUInt;
begin
  { As an engine does it, which keeps a quarter of the smallest stack free also
    where less than that stack can be used: Windows takes up to 40 KiB of it. }
  WriteLn('RTL bottom ', HexStr(StackBottom), ' length ', StackLength, ' frame ', HexStr(NativeStackPosition, 16));
  try
    TryGetThreadStackBounds(Bottom, Size);
  except
    on E: Exception do
    begin
      WriteLn('bounds: ', E.ClassName, ' ', E.Message, ' ', BackTraceStrFunc(ExceptAddr));
      raise;
    end;
  end;
  FScriptsEnd := Bottom + Max(Size, SMALLEST_NATIVE_STACK) div 4;
  WriteLn('usable ', Size, ', goes down to ', FScriptsEnd - Bottom, ', shell refuses below ', NativeStackWalkLimit - Bottom);
  GoDown;
end;

procedure TTestSandboxShell.TestCommandsEndBeforeASmallStackDoes;
const
  LEVELS = 120;
  NESTING = 60;
  STARS = 500;

  function Repeated(const AText: string; const ACount: Integer): string;
  var
    Index: Integer;
  begin
    Result := '';
    for Index := 1 to ACount do
      Result := Result + AText;
  end;

var
  Thread: TDeepShellThread;
  Index, Refused: Integer;
begin
  FFs.MakeDirectory(Repeated('/a', LEVELS), True);
  FFs.MakeDirectory('/empty');
  FFs.WriteAllText(Repeated('/a', LEVELS) + '/f', Repeated('a', 300));
  Thread := TDeepShellThread.Create(True, SMALLEST_NATIVE_STACK);
  try
    Thread.FShell := FShell;
    Thread.FCommands := ['echo hi', 'ls -R /', 'tree /', 'echo /**/f',
      'find /', 'grep -r a /',
      'find / -maxdepth 0 ' + Repeated('''('' ', NESTING) + '-type d' +
        Repeated(' '')''', NESTING),
      'test ' + Repeated('''('' ', NESTING) + 'x' + Repeated(' '')''', NESTING),
      'find / -type f | head -n 1 | xargs grep ''' + Repeated('a*', 250) + '''',
      'echo ' + Repeated('a', 300) + ' | grep ''' + Repeated('a?', 250) + '''',
      'echo /empty/' + Repeated('**/', STARS) + 'f'];
    SetLength(Thread.FRefusals, Length(Thread.FCommands));
    LaunchThread(Thread);
    JoinThread(Thread);
    Expect<string>(Thread.FFailure).ToBe('');
    { `echo hi` runs from the deepest call of a script. How many of the others
      do not depends on the processor and the system. }
    for Index := 0 to High(Thread.FCommands) do
      Write(Thread.FRefusals[Index], ' ');
    WriteLn('refusals');
    Expect<Integer>(Thread.FRefusals[0]).ToBe(0);
    Refused := 0;
    for Index := 1 to High(Thread.FCommands) do
      Inc(Refused, Thread.FRefusals[Index]);
    Expect<Boolean>(Refused > 0).ToBe(True);
  finally
    Thread.Free;
  end;
end;

procedure TShellCommandThread.Execute;
var
  Res: TExecResult;
begin
  try
    Res := FShell.Exec(FCommand);
    if Res.ExitCode <> 0 then
      FFailure := Res.ErrorOutput;
  except
    on E: Exception do
      FFailure := E.Message;
  end;
end;

procedure TTestSandboxShell.TestADeepCopyNeedsNoMoreOfTheStack;
const
  { Too little for a copy that calls itself for each level, which took 464
    bytes or more. }
  SMALL_STACK = 256 * 1024;
  DEEP = 700;
var
  Fs: TSandboxVirtualFileSystem;
  Shell: TSandboxShell;
  Thread: TShellCommandThread;
  Path: string;
  Index: Integer;
begin
  Path := '/d';
  for Index := 2 to DEEP do
    Path := Path + '/d';
  Fs := TSandboxVirtualFileSystem.Create(0, 3 * DEEP);
  Shell := TSandboxShell.Create(Fs, False);
  Thread := TShellCommandThread.Create(True, SMALL_STACK);
  try
    Fs.MakeDirectory('/s' + Path, True);
    Fs.WriteAllText('/s' + Path + '/f', 'x');
    Fs.MakeDirectory('/t' + Path, True);
    Thread.FShell := Shell;
    Thread.FCommand := 'cp -r /s/d /t';
    LaunchThread(Thread);
    JoinThread(Thread);
    Expect<string>(Thread.FFailure).ToBe('');
    Expect<string>(Fs.ReadAllText('/t' + Path + '/f')).ToBe('x');
  finally
    Thread.Free;
    Shell.Free;
    Fs.Free;
  end;
end;

begin
  TestRunnerProgram.AddSuite(TTestSandboxShell.Create('SandboxShell'));
  TestRunnerProgram.Run;
  ExitCode := TestResultToExitCode;
end.
