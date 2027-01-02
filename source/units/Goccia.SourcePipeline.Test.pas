program Goccia.SourcePipeline.Test;

{$I Goccia.inc}

uses
  Classes,
  SysUtils,

  TestingPascalLibrary,

  Goccia.Error,
  Goccia.Error.OffByDefault,
  Goccia.NativeLimits,
  Goccia.SourcePipeline,
  Goccia.SourceSpan,
  Goccia.TestSetup,
  Goccia.TextSemantics;

type
  TSourcePipelineTests = class(TTestSuite)
  private
    function ParseNanoseconds(const ASource: TStringList;
      const ASourceType: TGocciaSourceType): Int64;
    procedure ExpectModuleParseLinear(const AModuleLine, AScriptLine: string);
    procedure TestModuleConstDeclarationsParseInLinearTime;
    procedure TestModuleLetDeclarationsParseInLinearTime;
    procedure TestModuleClassDeclarationsParseInLinearTime;
    procedure TestModuleExportDeclarationsParseInLinearTime;
    procedure TestModuleImportDeclarationsParseInLinearTime;
    procedure TestModuleEarlyErrorNamesTheFirstImportInSourceOrder;
    procedure TestModuleEarlyErrorNamesTheFirstVarInSourceOrder;
    procedure TestFileLinesAreTheLinesPositionsCount;
    procedure TestAwaitSourceGoal;
    procedure TestAwaitModuleError;
    procedure ExpectModuleErrorPreserved(const ASource: string;
      const ACompatibility: TGocciaCompatibilityFlags);
    procedure TestSloppyAwaitFallback;
    procedure ExpectParsePasses(const ASource: string;
      const ASourceType, AExpectedGoal: TGocciaSourceType;
      const ACompatibility: TGocciaCompatibilityFlags;
      const AExpectedPasses: Integer);
    procedure TestExplicitGoalsParseOnce;
    procedure TestDetectionParsePassBounds;
    procedure TestAwaitUsingSelectsModule;
    function ParseErrorOf(const ASource: string;
      const ASourceType: TGocciaSourceType;
      const ACompatibility: TGocciaCompatibilityFlags;
      const AStandardIdentifiers: Boolean = False): string;
    procedure TestHTMLLikeCommentsDetection;
    procedure TestHTMLLikeCommentModuleFallback;
    procedure TestCompatibilityModeNames;
    procedure TestOffByDefaultSwitches;
    procedure TestFailedLaterReadingKeepsTheError;
    procedure TestStandardIdentifiers;
  public
    procedure SetupTests; override;
  end;

const
  { Enough declarations that a check costing time quadratic in them (as the
    module early errors once did, about 3.5 s here against 0.05 s for the
    script parse) is far past the bound, and few enough that the linear
    parse takes a fraction of a second. }
  DECLARATION_COUNT = 10000;
  { Pairs of a script parse and a module parse run back to back. A slow
    spell on a shared machine slows both parses of a pair it covers, and
    only a pair it starts or ends in can come out skewed. A quadratic pass
    puts every pair far past the bound, unless a pause slows that pair's
    script parse as much, so the check passes once two pairs are within it:
    up to four skewed pairs pass, and a quadratic pass needs two such
    pauses to hide. }
  TRIAL_PAIRS = 6;
  LINEAR_PAIRS = 2;
  { The module parse does the script parse's work plus one pass over the
    declarations, so it stays close to the script parse; the slack absorbs
    a busy machine without letting a quadratic pass through. }
  MODULE_TO_SCRIPT_RATIO = 3;
  SLACK_NANOSECONDS = 30 * 1000 * 1000;

function DeclarationLines(const ALinePattern: string;
  const ACount: Integer): TStringList;
var
  I: Integer;
begin
  Result := TStringList.Create;
  for I := 0 to ACount - 1 do
    Result.Add(Format(ALinePattern, [I]));
end;

procedure TSourcePipelineTests.SetupTests;
begin
  Test('Explicit source goals parse once', TestExplicitGoalsParseOnce);
  Test('Detection respects parse pass bounds', TestDetectionParsePassBounds);
  Test('A top-level await using selects Module', TestAwaitUsingSelectsModule);
  Test('A detected Module that read an HTML-like comment parses again',
    TestHTMLLikeCommentsDetection);
  Test('A Script reading that fails on an HTML-like comment falls back to a Module',
    TestHTMLLikeCommentModuleFallback);
  Test('Sloppy ambiguous await falls back after strict Module failure', TestSloppyAwaitFallback);
  Test('Ambiguous bare await selects Module', TestAwaitSourceGoal);
  Test('Failed await fallback preserves Module error', TestAwaitModuleError);
  Test('Module const declarations parse in linear time',
    TestModuleConstDeclarationsParseInLinearTime);
  Test('Module let declarations parse in linear time',
    TestModuleLetDeclarationsParseInLinearTime);
  Test('Module class declarations parse in linear time',
    TestModuleClassDeclarationsParseInLinearTime);
  Test('Module export declarations parse in linear time',
    TestModuleExportDeclarationsParseInLinearTime);
  Test('Module import declarations parse in linear time',
    TestModuleImportDeclarationsParseInLinearTime);
  Test('A module early error names the first conflicting import',
    TestModuleEarlyErrorNamesTheFirstImportInSourceOrder);
  Test('A module early error names the first conflicting var',
    TestModuleEarlyErrorNamesTheFirstVarInSourceOrder);
  Test('A file''s lines are the lines its positions count',
    TestFileLinesAreTheLinesPositionsCount);
  Test('Compatibility mode names map every compat flag and reject unknown names',
    TestCompatibilityModeNames);
  Test('The errors of what is off by default name a compatibility switch',
    TestOffByDefaultSwitches);
  Test('A refused source keeps its error when reading it again fails',
    TestFailedLaterReadingKeepsTheError);
  Test('Standard identifiers refuse a non-ASCII character that is not ID_Start',
    TestStandardIdentifiers);
end;

function TSourcePipelineTests.ParseNanoseconds(const ASource: TStringList;
  const ASourceType: TGocciaSourceType): Int64;
var
  Options: TGocciaSourcePipelineOptions;
  ParseResult: TGocciaSourcePipelineResult;
begin
  Options := TGocciaSourcePipeline.DefaultOptions;
  Options.SourceType := ASourceType;
  ParseResult := TGocciaSourcePipeline.Parse(ASource, '<test>', Options);
  try
    Result := ParseResult.ParseTimeNanoseconds;
  finally
    ParseResult.Free;
  end;
end;

{ The module's parse, early errors included (ES2026 §16.2.1.1), against the
  script parse of the same number of declarations on the same machine: a
  wall-clock bound would depend on the machine, a ratio does not. }
procedure TSourcePipelineTests.ExpectModuleParseLinear(const AModuleLine,
  AScriptLine: string);
var
  ModuleSource, ScriptSource: TStringList;
  ModuleTime, ScriptTime, BestModuleTime, BestScriptTime: Int64;
  Pair, LinearCount: Integer;
begin
  ModuleSource := DeclarationLines(AModuleLine, DECLARATION_COUNT);
  ScriptSource := DeclarationLines(AScriptLine, DECLARATION_COUNT);
  try
    LinearCount := 0;
    BestModuleTime := High(Int64);
    BestScriptTime := 0;
    for Pair := 1 to TRIAL_PAIRS do
    begin
      ScriptTime := ParseNanoseconds(ScriptSource, stScript);
      ModuleTime := ParseNanoseconds(ModuleSource, stModule);
      if ModuleTime <= MODULE_TO_SCRIPT_RATIO * ScriptTime +
         SLACK_NANOSECONDS then
      begin
        Inc(LinearCount);
        if LinearCount = LINEAR_PAIRS then
          Break;
      end
      { the pair nearest the bound of those past it, for the failure message }
      else if ModuleTime - MODULE_TO_SCRIPT_RATIO * ScriptTime <
         BestModuleTime - MODULE_TO_SCRIPT_RATIO * BestScriptTime then
      begin
        BestModuleTime := ModuleTime;
        BestScriptTime := ScriptTime;
      end;
    end;
    if LinearCount < LINEAR_PAIRS then
      Fail(Format('%d declarations parsed in %d ms as a module against ' +
        '%d ms as a script, the nearest of the %d of %d back-to-back pairs ' +
        'past the bound', [DECLARATION_COUNT, BestModuleTime div 1000000,
        BestScriptTime div 1000000, TRIAL_PAIRS - LinearCount,
        TRIAL_PAIRS]));
    Expect<Integer>(LinearCount).ToBe(LINEAR_PAIRS);
  finally
    ScriptSource.Free;
    ModuleSource.Free;
  end;
end;

procedure TSourcePipelineTests.TestModuleConstDeclarationsParseInLinearTime;
begin
  ExpectModuleParseLinear('const a%0:d = %0:d;', 'const a%0:d = %0:d;');
end;

procedure TSourcePipelineTests.TestModuleLetDeclarationsParseInLinearTime;
begin
  ExpectModuleParseLinear('let a%0:d = %0:d;', 'let a%0:d = %0:d;');
end;

procedure TSourcePipelineTests.TestModuleClassDeclarationsParseInLinearTime;
begin
  ExpectModuleParseLinear('class A%0:d {}', 'class A%0:d {}');
end;

procedure TSourcePipelineTests.TestModuleExportDeclarationsParseInLinearTime;
begin
  ExpectModuleParseLinear('export const a%0:d = %0:d;',
    'const a%0:d = %0:d;');
end;

procedure TSourcePipelineTests.TestModuleImportDeclarationsParseInLinearTime;
begin
  ExpectModuleParseLinear('import { x as a%0:d } from "./m.js";',
    'const a%0:d = x;');
end;

procedure TSourcePipelineTests.ExpectParsePasses(const ASource: string;
  const ASourceType, AExpectedGoal: TGocciaSourceType;
  const ACompatibility: TGocciaCompatibilityFlags;
  const AExpectedPasses: Integer);
var
  Lines: TStringList;
  Options: TGocciaSourcePipelineOptions;
  Parsed: TGocciaSourcePipelineResult;
begin
  Lines := TStringList.Create;
  try
    Lines.Text := ASource;
    Options := TGocciaSourcePipeline.DefaultOptions;
    Options.SourceType := ASourceType;
    Options.Compatibility := ACompatibility;
    Parsed := TGocciaSourcePipeline.Parse(Lines, '<test>', Options);
    try
      Expect<Boolean>(Parsed.SourceType = AExpectedGoal).ToBe(True);
      Expect<Integer>(Parsed.ParsePassCount).ToBe(AExpectedPasses);
      Expect<Boolean>(Parsed.LexTimeNanoseconds >= 0).ToBe(True);
      Expect<Boolean>(Parsed.ParseTimeNanoseconds >= 0).ToBe(True);
    finally
      Parsed.Free;
    end;
  finally
    Lines.Free;
  end;
end;

procedure TSourcePipelineTests.TestExplicitGoalsParseOnce;
begin
  // ES2026 §14.7.5: a Script has no top-level for await; neither for
  // (await using ...) nor an await using declaration (ES2027 §14.3.1)
  Expect<string>(ParseErrorOf('for await (const x of []) {}', stScript, []))
    .ToBe('''for await'' is only valid in async functions and modules');
  Expect<string>(ParseErrorOf('for (await using x of []) {}', stScript, []))
    .ToBe('''for (await using ...)'' is only valid in async functions and modules');
  Expect<string>(ParseErrorOf('for (await using x of []) {}', stModule, []))
    .ToBe('');
  Expect<string>(ParseErrorOf('await using x = null;', stScript, []))
    .ToBe('''await using'' is only valid in async functions and modules');
  Expect<string>(ParseErrorOf('await using x = null;', stModule, []))
    .ToBe('');
  ExpectParsePasses('const await = {0: 1}; await[0];',
    stScript, stScript, [], 1);
  ExpectParsePasses('await[0]; export {};', stModule, stModule, [], 1);
  ExpectParsePasses('globalThis.await = {0: 1}; await[0]; delete missing;',
    stScript, stScript, [cfNonStrictMode], 1);
  ExpectParsePasses('await[0]; export {};',
    stModule, stModule, [cfNonStrictMode], 1);
end;

procedure TSourcePipelineTests.TestDetectionParsePassBounds;
begin
  // A top-level for await is top-level await: it selects Module at once
  ExpectParsePasses('for await (const x of []) {}', stDetect, stModule, [], 1);
  ExpectParsePasses('{ for await (const x of []) {} }', stDetect, stModule,
    [cfNonStrictMode], 2);
  // ... but not inside a function body
  ExpectParsePasses('const f = async () => { for await (const x of []) {} };',
    stDetect, stScript, [], 1);
  // ES2026 §15.7.1: a class static block refuses both for-await heads, in
  // every goal and inside an async function too
  Expect<string>(ParseErrorOf('class C { static { for await (const x of []) {} } }',
    stDetect, [])).ToBe('await is not allowed in a class static block');
  Expect<string>(ParseErrorOf('class C { static { for await (const x of []) {} } }',
    stModule, [])).ToBe('await is not allowed in a class static block');
  Expect<string>(ParseErrorOf('const f = async () => { class C { static { ' +
    'for (await using x of []) {} } } };', stScript, []))
    .ToBe('await is not allowed in a class static block');
  // A for await in a static block's nested async function is that function's
  ExpectParsePasses('class C { static { const f = async () => { ' +
    'for await (const x of []) {} }; } }', stDetect, stScript, [], 1);
  // It stops the ambiguous await Script retry, so the first reading's error
  // stands
  Expect<string>(ParseErrorOf('const await = {0: 1}; await[0];' + LineEnding +
    'for await (const x of []) {}', stDetect, []))
    .ToBe('Module code must not use await as an identifier');
  // ... and when the strict Module parse fails, here on the legacy octal,
  // the Script retry does not turn the entry into a Script or a Module read
  // with `await (x)` as a call
  Expect<Boolean>(ParseErrorOf('await (x); for await (const y of []) {} 010;',
    stDetect, [cfNonStrictMode]) <> '').ToBe(True);
  ExpectParsePasses('1;', stDetect, stScript, [], 1);
  ExpectParsePasses('export {};', stDetect, stModule, [], 1);
  ExpectParsePasses('await[0];', stDetect, stModule, [], 1);
  ExpectParsePasses('await[0]; export {};', stDetect, stModule, [], 1);
  // await in a class field initializer is a name, which does not select Module
  ExpectParsePasses('class C { x = await (1); }', stDetect, stScript, [], 1);
  Expect<string>(ParseErrorOf('class C { x = await (1); } export {};',
    stDetect, [])).ToBe('Module code must not use await as an identifier');
  // Failure of the Module reading must return the second parse, never a third.
  ExpectParsePasses('const await = {0: 1}; await[0];',
    stDetect, stScript, [], 2);
  ExpectParsePasses('const await = () => 1; await();',
    stDetect, stScript, [], 2);
  ExpectParsePasses('1;', stDetect, stScript, [cfNonStrictMode], 1);
  ExpectParsePasses('export {};', stDetect, stModule, [cfNonStrictMode], 2);
  ExpectParsePasses('await[0];', stDetect, stModule, [cfNonStrictMode], 2);
  ExpectParsePasses('const await = {0: 1}; await[0];',
    stDetect, stScript, [cfNonStrictMode], 2);
  ExpectParsePasses('globalThis.await = {0: 1}; await[0]; delete missing;',
    stDetect, stScript, [cfNonStrictMode], 3);
end;

{ ES2027 §14.3.1, §14.7.5: an await using declaration and a
  for (await using … of …) head are [+Await] grammar only, which a ScriptBody
  lacks (§16.1) and a ModuleItem has (§16.2), so outside functions they
  select Module for a detected entry (ADR 0230). }
procedure TSourcePipelineTests.TestAwaitUsingSelectsModule;
begin
  // Either form, at the top level or in a top-level block, selects Module
  // from the first parse
  ExpectParsePasses('await using x = null;', stDetect, stModule, [], 1);
  ExpectParsePasses('for (await using x of []) {}', stDetect, stModule, [], 1);
  ExpectParsePasses('{ await using x = null; }', stDetect, stModule, [], 1);
  ExpectParsePasses('if (true) { for (await using x of []) {} }', stDetect,
    stModule, [], 1);
  // ... whose Module rules apply: import.meta, and await as an identifier
  ExpectParsePasses('await using x = null; import.meta;', stDetect, stModule,
    [], 1);
  Expect<string>(ParseErrorOf('const await = 1;' + LineEnding +
    'await using x = null;', stDetect, []))
    .ToBe('Module code must not use await as an identifier');
  // --compat-non-strict-mode reparses a detected Module strictly
  ExpectParsePasses('await using x = null;', stDetect, stModule,
    [cfNonStrictMode], 2);
  Expect<string>(ParseErrorOf('await using x = null; delete x;', stDetect,
    [cfNonStrictMode]))
    .ToBe('Delete of an unqualified identifier in strict mode');
  // Inside a function it is that function's
  ExpectParsePasses('const f = async () => { await using x = null; };',
    stDetect, stScript, [], 1);
  ExpectParsePasses('const f = async () => { for (await using x of []) {} };',
    stDetect, stScript, [], 1);
  // using without await is not module syntax: a Script refuses it at its top
  // level, and accepts it in a block
  Expect<string>(ParseErrorOf('using x = null;', stDetect, []))
    .ToBe('Using declarations are not allowed at the top level of a script');
  ExpectParsePasses('{ using x = null; }', stDetect, stScript, [], 1);
  // `await [no LineTerminator here] using` (§14.3.1 AwaitUsingDeclarationHead):
  // split by a line break it is an await expression, the ambiguous await of
  // ADR 0140, and neither reading parses `await\nusing x`
  ExpectParsePasses('await using' + LineEnding + 'x = null;', stDetect,
    stModule, [], 1);
  Expect<string>(ParseErrorOf('await' + LineEnding + 'using x = null;',
    stDetect, [])).ToBe('Expected ";" between expressions');
  // The ambiguous await Script retry cannot take it, so the Module reading's
  // error stands
  Expect<string>(ParseErrorOf('const await = {0: 1}; await[0];' + LineEnding +
    '{ await using x = null; }', stDetect, []))
    .ToBe('Module code must not use await as an identifier');
  // Explicit goals: a Script refuses it in a block too, a Module accepts it
  Expect<string>(ParseErrorOf('{ await using x = null; }', stScript, []))
    .ToBe('''await using'' is only valid in async functions and modules');
  Expect<string>(ParseErrorOf('{ for (await using x of []) {} }', stScript, []))
    .ToBe('''for (await using ...)'' is only valid in async functions and modules');
  Expect<string>(ParseErrorOf('{ await using x = null; }', stModule, []))
    .ToBe('');
  ExpectParsePasses('const f = async () => { { await using x = null; } };',
    stScript, stScript, [], 1);
  // A C-style for head's LexicalDeclaration is [+Await] grammar too
  // (§14.7.4)
  ExpectParsePasses('{ for (await using x = null; ;) break; }', stDetect,
    stModule, [cfTraditionalFor], 1);
  Expect<string>(ParseErrorOf('{ for (await using x = null; ;) break; }',
    stScript, [cfTraditionalFor]))
    .ToBe('''for (await using ...)'' is only valid in async functions and modules');
  // A synchronous function has no await
  Expect<string>(ParseErrorOf('const f = () => { await using x = null; };',
    stModule, []))
    .ToBe('''await using'' is only valid in async functions and at the top level of modules');
  // ES2026 §15.7.1: a class static block refuses an await using declaration
  // in every goal, in a nested block and inside an async function too
  Expect<string>(ParseErrorOf('class C { static { await using x = null; } }',
    stDetect, [])).ToBe('await is not allowed in a class static block');
  Expect<string>(ParseErrorOf('class C { static { await using x = null; } }',
    stModule, [])).ToBe('await is not allowed in a class static block');
  Expect<string>(ParseErrorOf('const f = async () => { class C { static { ' +
    '{ await using x = null; } } } };', stScript, []))
    .ToBe('await is not allowed in a class static block');
  // ... and in a synchronous function, whose own refusal comes second
  Expect<string>(ParseErrorOf('const f = () => { class C { static { ' +
    'await using x = null; } } };', stModule, []))
    .ToBe('await is not allowed in a class static block');
  Expect<string>(ParseErrorOf('const f = () => { class C { static { ' +
    'for (await using x of []) {} } } };', stModule, []))
    .ToBe('await is not allowed in a class static block');
  // ... but not one in a static block's nested async function
  ExpectParsePasses('class C { static { const f = async () => { ' +
    'await using x = null; }; } }', stDetect, stScript, [], 1);
end;

{ The parse's SyntaxError message, or '' when ASource parses. }
function TSourcePipelineTests.ParseErrorOf(const ASource: string;
  const ASourceType: TGocciaSourceType;
  const ACompatibility: TGocciaCompatibilityFlags;
  const AStandardIdentifiers: Boolean): string;
var
  Lines: TStringList;
  Options: TGocciaSourcePipelineOptions;
begin
  Result := '';
  Lines := TStringList.Create;
  try
    Lines.Text := ASource;
    Options := TGocciaSourcePipeline.DefaultOptions;
    Options.SourceType := ASourceType;
    Options.Compatibility := ACompatibility;
    Options.StandardIdentifiers := AStandardIdentifiers;
    try
      TGocciaSourcePipeline.Parse(Lines, '<test>', Options).Free;
    except
      on E: TGocciaSyntaxError do
        Result := E.Message;
    end;
  finally
    Lines.Free;
  end;
end;

{ ES2026 12.7: under StandardIdentifiers a non-ASCII character in an
  identifier is ID_Start or ID_Continue; by default GocciaScript reads any
  non-ASCII character there, emoji included. }
procedure TSourcePipelineTests.TestStandardIdentifiers;
const
  // U+1F600, which is not ID_Start, in UTF-8
  EMOJI_IDENTIFIER = 'const ' + #$F0#$9F#$98#$80 + ' = 1;';
  // U+00E9, which is ID_Start, in UTF-8
  LETTER_IDENTIFIER = 'const ' + #$C3#$A9 + ' = 1;';
begin
  Expect<string>(ParseErrorOf(EMOJI_IDENTIFIER, stScript, [], False)).ToBe('');
  Expect<Boolean>(Pos('Unexpected character',
    ParseErrorOf(EMOJI_IDENTIFIER, stScript, [], True)) > 0).ToBe(True);
  Expect<string>(ParseErrorOf(LETTER_IDENTIFIER, stScript, [], True))
    .ToBe('');
end;

{ A detected entry is lexed with HTML-like comments under compat-annex-b, and
  parsed again without them when it settles on Module after reading one: its
  source is then read under the goal detection chose (ADR 0222). }
procedure TSourcePipelineTests.TestHTMLLikeCommentsDetection;
const
  CLOSE_COMMENT = 'const a = 1;' + LineEnding + '--> a comment';
begin
  // ES2026 B.1.1: --> at the start of a line is a comment in Script code
  // under compat-annex-b, and -- followed by > (a SyntaxError) otherwise
  Expect<string>(ParseErrorOf(CLOSE_COMMENT, stDetect, [cfAnnexB])).ToBe('');
  Expect<Boolean>(ParseErrorOf(CLOSE_COMMENT, stDetect, []) <> '').ToBe(True);
  // No HTML-like comment read: no second parse
  ExpectParsePasses('export {};', stDetect, stModule, [cfAnnexB], 1);
  ExpectParsePasses('1; <!-- a comment', stDetect, stScript, [cfAnnexB], 1);
  // One read and Module settled: parsed again as a Module, where it is
  // the comparison 2 < !(--b)
  ExpectParsePasses('let b = 1; 2 <!--b;' + LineEnding + 'export {};',
    stDetect, stModule, [cfAnnexB], 2);
  ExpectParsePasses('let b = 1; 2 <!--b;' + LineEnding + 'export {};',
    stDetect, stModule, [cfAnnexB, cfNonStrictMode], 2);
  // The Module parse fails: the Module's error is reported
  Expect<string>(ParseErrorOf('export {};' + LineEnding + 'const a = 1;' +
    LineEnding + '--> a comment', stDetect, [cfAnnexB]))
    .ToBe(ParseErrorOf('export {};' + LineEnding + 'const a = 1;' +
      LineEnding + '--> a comment', stModule, [cfAnnexB]));
  // ... unless an ambiguous await reading settled it, which falls back to
  // Script as when the Module reading fails (ADR 0140)
  ExpectParsePasses('await[0]; <!-- a comment', stDetect, stScript,
    [cfAnnexB], 3);
  // Module syntax after <!-- on the same line is part of a comment, so the
  // Script reading parses and settles the entry (ADR 0222, Consequences)
  ExpectParsePasses('let b = 1; 2 <!--b; export { b };', stDetect, stScript,
    [cfAnnexB], 1);
end;

{ A detected entry whose Script reading fails after reading an HTML-like
  comment is read again as a Module, without them, and runs as one when that
  reading parses and has module syntax; otherwise the Script reading's error
  stands (ADR 0227). }
procedure TSourcePipelineTests.TestHTMLLikeCommentModuleFallback;
const
  OPEN_MODULE = 'let b = 1;' + LineEnding + 'if (b <!--b) {}' + LineEnding +
    'export {};';
  CLOSE_COMMENT_MODULE = 'let x = 5;' + LineEnding + 'if (x' + LineEnding +
    '--> 0) {}' + LineEnding + 'export {};';
  AWAIT_MODULE = 'let b = 1;' + LineEnding + 'if (b <!--b) {}' + LineEnding +
    'await 0;';
  AMBIGUOUS_AWAIT_MODULE = 'let b = 1;' + LineEnding + 'await 0;' +
    LineEnding + 'if (b <!--b) {}';
  NO_MODULE_SYNTAX = 'let b = 1;' + LineEnding + 'if (b <!--b) {}';
  // the engine runs a detected entry with a top-level for await as a Module
  FOR_AWAIT_MODULE = 'let b = [];' + LineEnding + 'if (b <!--b) {}' +
    LineEnding + 'for await (const x of b) {}';
  // and so does one with a top-level await using (ADR 0230)
  AWAIT_USING_MODULE = 'let b = 1;' + LineEnding + 'if (b <!--b) {}' +
    LineEnding + 'await using r = null;';
  FOR_AWAIT_USING_MODULE = 'let b = [];' + LineEnding + 'if (b <!--b) {}' +
    LineEnding + 'for (await using r of b) {}';
  // an await in a class static block, an early error, does not count
  STATIC_BLOCK_AWAIT_ONLY = 'let b = 1;' + LineEnding + 'if (b <!--b) {}' +
    LineEnding + 'class C { static { await 0; } }';
  INVALID_EITHER_WAY = '<!-- c' + LineEnding + 'if (1 {}' + LineEnding +
    'export {};';
begin
  // `b <!--b` is `b < !--b` in a Module: the Script reading fails, the
  // Module reading parses
  ExpectParsePasses(OPEN_MODULE, stDetect, stModule, [cfAnnexB], 2);
  ExpectParsePasses(OPEN_MODULE, stDetect, stModule,
    [cfAnnexB, cfNonStrictMode], 2);
  // Top-level await is module syntax too, and so is a top-level for await
  ExpectParsePasses(AWAIT_MODULE, stDetect, stModule, [cfAnnexB], 2);
  ExpectParsePasses(FOR_AWAIT_MODULE, stDetect, stModule, [cfAnnexB], 2);
  ExpectParsePasses(AWAIT_USING_MODULE, stDetect, stModule, [cfAnnexB], 2);
  ExpectParsePasses(FOR_AWAIT_USING_MODULE, stDetect, stModule, [cfAnnexB], 2);
  // An ambiguous await read before the failure keeps its Script retry, which
  // comes first: three parses, the most ADR 0140 allows
  ExpectParsePasses(AMBIGUOUS_AWAIT_MODULE, stDetect, stModule, [cfAnnexB], 3);
  // Without the flag no reading reads the comment: one parse, as before
  ExpectParsePasses(OPEN_MODULE, stDetect, stModule, [], 1);
  // An explicit Script keeps its error
  Expect<Boolean>(ParseErrorOf(OPEN_MODULE, stScript, [cfAnnexB]) <> '')
    .ToBe(True);
  // No module syntax: never a detected Module, so the Script reading's error
  Expect<string>(ParseErrorOf(NO_MODULE_SYNTAX, stDetect, [cfAnnexB]))
    .ToBe(ParseErrorOf(NO_MODULE_SYNTAX, stScript, [cfAnnexB]));
  Expect<Boolean>(ParseErrorOf(NO_MODULE_SYNTAX, stDetect, [cfAnnexB]) <> '')
    .ToBe(True);
  Expect<string>(ParseErrorOf(STATIC_BLOCK_AWAIT_ONLY, stDetect, [cfAnnexB]))
    .ToBe(ParseErrorOf(STATIC_BLOCK_AWAIT_ONLY, stScript, [cfAnnexB]));
  Expect<Boolean>(ParseErrorOf(STATIC_BLOCK_AWAIT_ONLY, stDetect, [cfAnnexB]) <> '')
    .ToBe(True);
  // Invalid either way: the Script reading's error, not the Module reading's
  Expect<string>(ParseErrorOf(INVALID_EITHER_WAY, stDetect, [cfAnnexB]))
    .ToBe(ParseErrorOf(INVALID_EITHER_WAY, stScript, [cfAnnexB]));
  Expect<Boolean>(ParseErrorOf(INVALID_EITHER_WAY, stDetect, [cfAnnexB]) =
    ParseErrorOf(INVALID_EITHER_WAY, stModule, [cfAnnexB])).ToBe(False);
  // A line-leading `-->` follows a line terminator, where a Module has no
  // postfix `--` (§13.4 [no LineTerminator here]) and a prefix `--` cannot
  // take `>`: the Module reading fails too, and the Script reading's error
  // stands
  Expect<Boolean>(ParseErrorOf(CLOSE_COMMENT_MODULE, stModule, []) <> '')
    .ToBe(True);
  Expect<string>(ParseErrorOf(CLOSE_COMMENT_MODULE, stDetect, [cfAnnexB]))
    .ToBe(ParseErrorOf(CLOSE_COMMENT_MODULE, stScript, [cfAnnexB]));
end;

procedure TSourcePipelineTests.TestAwaitSourceGoal;
var
  Lines: TStringList;
  Options: TGocciaSourcePipelineOptions;
  Parsed: TGocciaSourcePipelineResult;
begin
  Lines := TStringList.Create;
  try
    Lines.Text := 'await[0];';
    Options := TGocciaSourcePipeline.DefaultOptions;
    Options.SourceType := stDetect;
    Parsed := TGocciaSourcePipeline.Parse(Lines, '<test>', Options);
    try
      Expect<Boolean>(Parsed.SourceType = stModule).ToBe(True);
      Expect<Integer>(Parsed.ParsePassCount).ToBe(1);
    finally
      Parsed.Free;
    end;
  finally
    Lines.Free;
  end;
end;

procedure TSourcePipelineTests.TestSloppyAwaitFallback;
var
  Lines: TStringList;
  Options: TGocciaSourcePipelineOptions;
  Parsed: TGocciaSourcePipelineResult;
begin
  Lines := TStringList.Create;
  try
    Lines.Text := 'globalThis.await = {0: 1}; await[0]; delete missing;';
    Options := TGocciaSourcePipeline.DefaultOptions;
    Options.SourceType := stDetect;
    Options.Compatibility := [cfNonStrictMode];
    Parsed := TGocciaSourcePipeline.Parse(Lines, '<test>', Options);
    try
      Expect<Boolean>(Parsed.SourceType = stScript).ToBe(True);
      Expect<Integer>(Parsed.ParsePassCount).ToBe(3);
    finally
      Parsed.Free;
    end;
  finally
    Lines.Free;
  end;
end;

procedure TSourcePipelineTests.ExpectModuleErrorPreserved(const ASource: string;
  const ACompatibility: TGocciaCompatibilityFlags);
var
  Lines: TStringList;
  Options: TGocciaSourcePipelineOptions;
  Goal: TGocciaSourceType;
  Message, ModuleMessage: string;
  Line, Column, ModuleLine, ModuleColumn: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Text := ASource;
    Options := TGocciaSourcePipeline.DefaultOptions;
    Options.Compatibility := ACompatibility;
    ModuleMessage := '';
    ModuleLine := -1;
    ModuleColumn := -1;
    // Capture the explicit Module diagnostic before trying detection.
    for Goal in [stModule, stDetect] do
    begin
      Options.SourceType := Goal;
      Message := '';
      Line := -1;
      Column := -1;
      try
        TGocciaSourcePipeline.Parse(Lines, '<test>', Options).Free;
      except
        on E: TGocciaSyntaxError do
        begin
          Message := E.Message;
          Line := E.Line;
          Column := E.Column;
        end;
      end;
      Expect<Boolean>(Message <> '').ToBe(True);
      if Goal = stModule then
      begin
        ModuleMessage := Message;
        ModuleLine := Line;
        ModuleColumn := Column;
      end
      else
      begin
        Expect<string>(Message).ToBe(ModuleMessage);
        Expect<Integer>(Line).ToBe(ModuleLine);
        Expect<Integer>(Column).ToBe(ModuleColumn);
      end;
    end;
  finally
    Lines.Free;
  end;
end;

procedure TSourcePipelineTests.TestAwaitModuleError;
begin
  ExpectModuleErrorPreserved(
    'const await = () => 1;' + LineEnding + 'await(); export {};', []);
  ExpectModuleErrorPreserved(
    'globalThis.await = {0: 1};' + LineEnding +
    'await[0]; delete missing; export {};', [cfNonStrictMode]);
end;

function EarlyErrorOf(const ASource: string;
  const ACompatibility: TGocciaCompatibilityFlags;
  out ALine, AColumn: Integer): string;
var
  Lines: TStringList;
  Options: TGocciaSourcePipelineOptions;
begin
  Result := '';
  ALine := -1;
  AColumn := -1;
  Lines := TStringList.Create;
  try
    Lines.Text := ASource;
    Options := TGocciaSourcePipeline.DefaultOptions;
    Options.SourceType := stModule;
    Options.Compatibility := ACompatibility;
    try
      TGocciaSourcePipeline.Parse(Lines, '<test>', Options).Free;
    except
      on E: TGocciaSyntaxError do
      begin
        Result := E.Message;
        ALine := E.Line;
        AColumn := E.Column;
      end;
    end;
  finally
    Lines.Free;
  end;
end;

{ Two imports conflict with later declarations: the parser checks the
  module's declarations in source order, so the error names the first
  declaration that repeats a name and points at it. The order does not
  depend on how the names are stored. }
procedure TSourcePipelineTests.
  TestModuleEarlyErrorNamesTheFirstImportInSourceOrder;
var
  Line, Column: Integer;
begin
  Expect<string>(EarlyErrorOf(
    'const c = 0;' + LineEnding +
    'import { b } from "./m.js";' + LineEnding +
    'import { a } from "./m.js";' + LineEnding +
    'const a = 1;' + LineEnding +
    'const b = 2;', [], Line, Column))
    .ToBe('Identifier ''a'' has already been declared');
  // At the name in the declaration that repeats it (#2769).
  Expect<Integer>(Line).ToBe(4);
  Expect<Integer>(Column).ToBe(7);
end;

{ Two vars conflict with lexical declarations: the error names the var
  declared first, at that var. }
procedure TSourcePipelineTests.TestModuleEarlyErrorNamesTheFirstVarInSourceOrder;
var
  Line, Column: Integer;
begin
  Expect<string>(EarlyErrorOf(
    'const a = 1;' + LineEnding +
    'const b = 2;' + LineEnding +
    'var b = 3;' + LineEnding +
    'var a = 4;', [cfVar], Line, Column))
    .ToBe('Identifier ''b'' has already been declared');
  // At the var's name (#2769).
  Expect<Integer>(Line).ToBe(3);
  Expect<Integer>(Column).ToBe(5);
end;

{ #2949: the lines an error shows (CreateFileTextLines) are the lines its
  position counts (TGocciaSourceCoordinates), for every text of up to five
  characters made of a letter and the four line terminators. }
procedure TSourcePipelineTests.TestFileLinesAreTheLinesPositionsCount;
const
  PIECES: array[0..4] of Char = ('a', #10, #13, #$2028, #$2029);
var
  Text, LineText: string;
  Lines: TStringList;
  Coordinates: IGocciaSourceCoordinates;
  Size, Code, K, I, Offset, Mismatches, Texts: Integer;
begin
  Mismatches := 0;
  Texts := 0;
  for Size := 1 to 5 do
  begin
    Code := 0;
    while True do
    begin
      Text := '';
      K := Code;
      for I := 1 to Size do
      begin
        Text := Text + PIECES[K mod 5];
        K := K div 5;
      end;
      if K > 0 then
        Break;
      Inc(Texts);
      Lines := CreateFileTextLines(Text);
      try
        Coordinates := TGocciaSourceCoordinates.Create(Text);
        if (Coordinates.OffsetAtPosition(Lines.Count, 1) < 0) or
          (Coordinates.OffsetAtPosition(Lines.Count + 1, 1) >= 0) then
          Inc(Mismatches)
        else
          for I := 0 to Lines.Count - 1 do
          begin
            Offset := Coordinates.OffsetAtPosition(I + 1, 1);
            LineText := SourceLineText(Lines, I);
            if (Copy(Text, Offset + 1, Length(LineText)) <> LineText) or
              ((Offset + Length(LineText) < Length(Text)) and
               not CharInSet(Text[Offset + Length(LineText) + 1], [#10, #13]) and
               (Text[Offset + Length(LineText) + 1] <> #$2028) and
               (Text[Offset + Length(LineText) + 1] <> #$2029)) then
            begin
              Inc(Mismatches);
              Break;
            end;
          end;
      finally
        Lines.Free;
      end;
      Inc(Code);
    end;
  end;
  Expect<Integer>(Texts).ToBe(5 + 25 + 125 + 625 + 3125);
  Expect<Integer>(Mismatches).ToBe(0);
end;

procedure TSourcePipelineTests.TestCompatibilityModeNames;
var
  Flag, Parsed: TGocciaCompatibility;
  Name: string;
begin
  for Flag := Low(TGocciaCompatibility) to High(TGocciaCompatibility) do
  begin
    Name := COMPATIBILITY_MODE_NAMES[Flag];
    if Flag = cfExperimentalJSModuleSource then
      Expect<string>(Name).ToBe('')
    else
    begin
      Expect<Boolean>(Name <> '').ToBe(True);
      Expect<Boolean>(TryParseCompatibilityModeName(Name, Parsed)).ToBe(True);
      Expect<Integer>(Ord(Parsed)).ToBe(Ord(Flag));
    end;
  end;

  Expect<Boolean>(TryParseCompatibilityModeName('', Parsed)).ToBe(False);
  Expect<Boolean>(TryParseCompatibilityModeName('unknown', Parsed)).ToBe(False);
  Expect<Boolean>(TryParseCompatibilityModeName('all', Parsed)).ToBe(False);
  Expect<Boolean>(TryParseCompatibilityModeName('compat-function', Parsed)).ToBe(False);
  Expect<Boolean>(TryParseCompatibilityModeName('Function', Parsed)).ToBe(False);
  Expect<Boolean>(TryParseCompatibilityModeName('experimental-js-module-source', Parsed)).ToBe(False);
end;

// The switch an error names is one a host can turn on.
procedure TSourcePipelineTests.TestOffByDefaultSwitches;
var
  Construct: TGocciaOffByDefault;
  Flag: TGocciaCompatibility;
  Switch: string;
begin
  for Construct := Low(TGocciaOffByDefault) to High(TGocciaOffByDefault) do
  begin
    Switch := OFF_BY_DEFAULT[Construct].Switch;
    Expect<string>(Copy(Switch, 1, Length(COMPATIBILITY_MODE_PREFIX))).ToBe(
      COMPATIBILITY_MODE_PREFIX);
    Expect<Boolean>(TryParseCompatibilityModeName(Copy(Switch,
      Length(COMPATIBILITY_MODE_PREFIX) + 1, MaxInt), Flag)).ToBe(True);
  end;
end;

type
  TLookFailure = (lfNone, lfOutOfMemory, lfStopped);

var
  LooksTaken, LooksOfFirstReading: Integer;
  LookFailure: TLookFailure;

// A stand-in for the engine's look at the run's limits, which a reading takes
// as it goes: it fails once the first reading has ended.
function LookAtLimits: Boolean;
begin
  Inc(LooksTaken);
  Result := False;
  if LooksTaken <= LooksOfFirstReading then
    Exit;
  if LookFailure = lfOutOfMemory then
    raise EOutOfMemory.Create('Out of memory');
  Result := LookFailure = lfStopped;
end;

// Reading a refused source again can fail for want of memory, which leaves the
// error as it was, or because the run's limits stop it, which ends the run.
procedure TSourcePipelineTests.TestFailedLaterReadingKeepsTheError;

  // The first reading of either source ends at the `f`. One that has no line
  // break before it is not read again.
  function ErrorOf(const ABreak: string; const AFailure: TLookFailure): string;
  var
    Lines: TStringList;
    Options: TGocciaSourcePipelineOptions;
    I: Integer;
  begin
    Result := '';
    LooksTaken := 0;
    LookFailure := AFailure;
    Options := TGocciaSourcePipeline.DefaultOptions;
    Options.SourceType := stModule;
    Lines := TStringList.Create;
    try
      Lines.Text := 'const a = 1' + ABreak + 'f(a);';
      for I := 1 to COMPILE_LIMIT_STEPS do
        Lines.Add('f(a);');
      CompileLimitHook := LookAtLimits;
      try
        TGocciaSourcePipeline.Parse(Lines, 'refused.js', Options).Free;
      except
        on E: TGocciaSyntaxError do
          Result := Format('%s [%s]', [E.Message, E.Feature]);
        on E: ECompileStopped do
          Result := 'stopped';
      end;
    finally
      CompileLimitHook := nil;
      Lines.Free;
    end;
  end;

const
  MISSING_SEMICOLON = 'Expected ";" after variable declaration';
begin
  Expect<string>(ErrorOf(' ', lfNone)).ToBe(MISSING_SEMICOLON + ' []');
  LooksOfFirstReading := LooksTaken;
  Expect<string>(ErrorOf(#10, lfNone)).ToBe(MISSING_SEMICOLON +
    ' (automatic semicolon insertion is off by default) [compat-asi]');
  Expect<Boolean>(LooksTaken > LooksOfFirstReading).ToBe(True);
  Expect<string>(ErrorOf(#10, lfOutOfMemory)).ToBe(MISSING_SEMICOLON + ' []');
  Expect<string>(ErrorOf(#10, lfStopped)).ToBe('stopped');
end;

begin
  TestRunnerProgram.AddSuite(
    TSourcePipelineTests.Create('SourcePipeline'));
  RunGocciaTests;
  ExitCode := TestResultToExitCode;
end.
