program CLI.Parser.Test;

{$I Goccia.inc}

uses
  Classes,
  SysUtils,
  TypInfo,

  CLI.Options,
  CLI.Parser,
  TestingPascalLibrary,

  Goccia.CLI.ConfigFile,
  Goccia.CLI.Help;

type
  { Local two-value enum for testing EnumOption without coupling to engine types }
  TTestColor = (tcRed, tcBlue);

type
  TCLIOptionsTests = class(TTestSuite)
  private
    procedure TestFlagOptionNotPresentInitially;
    procedure TestFlagOptionApply;
    procedure TestStringOptionApply;
    procedure TestStringOptionValueOrWhenPresent;
    procedure TestStringOptionValueOrWhenAbsent;
    procedure TestStringOptionMarkPresentClearsValue;
    procedure TestOptionalStringOptionParsing;
    procedure TestRequiredValueOptionAcceptsDashPrefixedValues;
    procedure TestIntegerOptionApply;
    procedure TestIntegerOptionValueOrWhenPresent;
    procedure TestIntegerOptionValueOrWhenAbsent;
    procedure TestIntegerOptionInvalidValue;
    procedure TestRepeatableOptionMultipleValues;
    procedure TestEnumOptionFirstValue;
    procedure TestEnumOptionSecondValue;
    procedure TestEnumOptionInvalidValue;
    procedure TestEnumOptionValidValues;
    procedure TestEnumOptionFormatForHelp;
    procedure TestOptionListAddFlagAndString;
    procedure TestConcatOptionsMergesTwoArrays;
    procedure TestGenerateHelpText;
    procedure TestFromCommandLineIsFalseInitially;
    procedure TestMarkFromCommandLineSetsTrue;
    procedure TestConfigAppliedOptionNotFromCommandLine;
    procedure TestFlagRejectsValue;
    procedure TestShortOptionTakesNextArgument;
    procedure TestShortOptionTakesAttachedValue;
    procedure TestShortOptionWithoutValueMatchesLongForm;
    procedure TestShortFlagDoesNotConsumeNextArgument;
    procedure TestAttachedShortOptionIsNotAValue;
    procedure TestScopeListBareAndScoped;
    procedure TestScopeListAccumulates;
    procedure TestScopeListDoesNotConsumeNextArgument;
    procedure TestScopeListEmptyListRaises;
    procedure TestScopeListEmptyItemRaises;
    procedure TestScopeListRequiredScope;
    procedure TestRemovedOptionRaises;
    procedure TestHiddenOptionOmittedFromHelp;
    procedure TestUnitOptionsParse;
    procedure TestHostPathArgumentsAreReadAsUTF8;
    procedure TestHostPathArgumentThatIsNotUTF8Raises;
    procedure TestModuleNameIsReadAsUTF8;
  public
    procedure SetupTests; override;
  end;

procedure TCLIOptionsTests.SetupTests;
begin
  Test('FlagOption is not present initially', TestFlagOptionNotPresentInitially);
  Test('FlagOption.Apply sets Present to True', TestFlagOptionApply);
  Test('StringOption.Apply stores the value', TestStringOptionApply);
  Test('StringOption.ValueOr returns value when present', TestStringOptionValueOrWhenPresent);
  Test('StringOption.ValueOr returns default when absent', TestStringOptionValueOrWhenAbsent);
  Test('StringOption.MarkPresent clears existing value', TestStringOptionMarkPresentClearsValue);
  Test('OptionalStringOption parsing keeps positionals', TestOptionalStringOptionParsing);
  Test('Required value option accepts dash-prefixed values', TestRequiredValueOptionAcceptsDashPrefixedValues);
  Test('IntegerOption.Apply parses integer value', TestIntegerOptionApply);
  Test('IntegerOption.ValueOr returns value when present', TestIntegerOptionValueOrWhenPresent);
  Test('IntegerOption.ValueOr returns default when absent', TestIntegerOptionValueOrWhenAbsent);
  Test('IntegerOption.Apply raises TParseError for non-integer', TestIntegerOptionInvalidValue);
  Test('RepeatableOption accumulates multiple values', TestRepeatableOptionMultipleValues);
  Test('EnumOption applies first value', TestEnumOptionFirstValue);
  Test('EnumOption applies second value', TestEnumOptionSecondValue);
  Test('EnumOption raises TParseError for invalid value', TestEnumOptionInvalidValue);
  Test('EnumOption.ValidValues returns comma-separated list', TestEnumOptionValidValues);
  Test('EnumOption.FormatForHelp returns pipe-separated values', TestEnumOptionFormatForHelp);
  Test('OptionList tracks added options', TestOptionListAddFlagAndString);
  Test('ConcatOptions merges two arrays', TestConcatOptionsMergesTwoArrays);
  Test('GenerateHelpText includes program name and option names', TestGenerateHelpText);
  Test('FromCommandLine is False initially', TestFromCommandLineIsFalseInitially);
  Test('MarkFromCommandLine sets FromCommandLine to True', TestMarkFromCommandLineSetsTrue);
  Test('Config-applied option has Present but not FromCommandLine', TestConfigAppliedOptionNotFromCommandLine);
  Test('A flag given a value is a usage error', TestFlagRejectsValue);
  Test('A valued short option takes the next argument',
    TestShortOptionTakesNextArgument);
  Test('A valued short option takes an attached value',
    TestShortOptionTakesAttachedValue);
  Test('A valued short option without a value fails like its long form',
    TestShortOptionWithoutValueMatchesLongForm);
  Test('A short flag does not consume the next argument',
    TestShortFlagDoesNotConsumeNextArgument);
  Test('An attached short option is not the previous option''s value',
    TestAttachedShortOptionIsNotAValue);
  Test('Scope list: bare flag and scoped list', TestScopeListBareAndScoped);
  Test('Scope list: repeats accumulate', TestScopeListAccumulates);
  Test('Scope list: the next argument is never consumed',
    TestScopeListDoesNotConsumeNextArgument);
  Test('Scope list: an empty list is an error', TestScopeListEmptyListRaises);
  Test('Scope list: an empty item is an error', TestScopeListEmptyItemRaises);
  Test('Scope list: a required scope is enforced', TestScopeListRequiredScope);
  Test('A removed option raises naming its replacement',
    TestRemovedOptionRaises);
  Test('Hidden options are omitted from help', TestHiddenOptionOmittedFromHelp);
  Test('Byte size, duration, and count options parse units',
    TestUnitOptionsParse);
  Test('A host path argument is read from its bytes as UTF-8, other values ' +
    'as their text', TestHostPathArgumentsAreReadAsUTF8);
  Test('A host path argument whose bytes are not UTF-8 is a usage error',
    TestHostPathArgumentThatIsNotUTF8Raises);
  Test('A module name is read from its bytes as UTF-8, its source as text',
    TestModuleNameIsReadAsUTF8);
end;

{ AASCII's characters, then ATail, as the bytes of one argument }
function ArgumentBytes(const AASCII: string;
  const ATail: array of Byte): RawByteString;
var
  I: Integer;
begin
  SetLength(Result, Length(AASCII) + Length(ATail));
  for I := 1 to Length(AASCII) do
    Result[I] := AnsiChar(Ord(AASCII[I]));
  for I := 0 to High(ATail) do
    Result[Length(AASCII) + 1 + I] := AnsiChar(ATail[I]);
end;

function ParseMessage(const AArgs: array of string;
  const AOptions: TOptionArray; out AIsUsageError: Boolean): string;
var
  Positionals: TStringList;
begin
  Result := '';
  AIsUsageError := False;
  try
    Positionals := ParseArguments(AArgs, AOptions);
    Positionals.Free;
  except
    on E: TParseError do
    begin
      Result := E.Message;
      AIsUsageError := E is TCLIUsageError;
    end;
  end;
end;

procedure TCLIOptionsTests.TestShortOptionTakesNextArgument;
var
  Jobs: TIntegerOption;
  Options: TOptionArray;
  Positionals: TStringList;
begin
  Jobs := TIntegerOption.Create('jobs', 'Worker count');
  try
    Jobs.ShortName := 'j';
    SetLength(Options, 1);
    Options[0] := Jobs;
    Positionals := ParseArguments(['t.js', '-j', '2'], Options);
    try
      Expect<Integer>(Jobs.Value).ToBe(2);
      Expect<Integer>(Positionals.Count).ToBe(1);
      Expect<string>(Positionals[0]).ToBe('t.js');
    finally
      Positionals.Free;
    end;
    { A negative number is a value, as it is for the long form. }
    Positionals := ParseArguments(['-j', '-1'], Options);
    try
      Expect<Integer>(Jobs.Value).ToBe(-1);
      Expect<Integer>(Positionals.Count).ToBe(0);
    finally
      Positionals.Free;
    end;
  finally
    Jobs.Free;
  end;
end;

procedure TCLIOptionsTests.TestShortOptionTakesAttachedValue;
var
  Jobs: TIntegerOption;
  Options: TOptionArray;
  Positionals: TStringList;
begin
  Jobs := TIntegerOption.Create('jobs', 'Worker count');
  try
    Jobs.ShortName := 'j';
    SetLength(Options, 1);
    Options[0] := Jobs;
    Positionals := ParseArguments(['-j3', 't.js'], Options);
    try
      Expect<Integer>(Jobs.Value).ToBe(3);
      Expect<Integer>(Positionals.Count).ToBe(1);
      Expect<string>(Positionals[0]).ToBe('t.js');
    finally
      Positionals.Free;
    end;
    Positionals := ParseArguments(['-j=4'], Options);
    try
      Expect<Integer>(Jobs.Value).ToBe(4);
      Expect<Integer>(Positionals.Count).ToBe(0);
    finally
      Positionals.Free;
    end;
  finally
    Jobs.Free;
  end;
end;

procedure TCLIOptionsTests.TestShortOptionWithoutValueMatchesLongForm;
var
  Jobs: TIntegerOption;
  Options: TOptionArray;
  IsUsageError: Boolean;
begin
  Jobs := TIntegerOption.Create('jobs', 'Worker count');
  try
    Jobs.ShortName := 'j';
    SetLength(Options, 1);
    Options[0] := Jobs;
    { The same parse error as `--jobs` with no value, so one option has one
      exit code. }
    Expect<string>(ParseMessage(['t.js', '--jobs'], Options, IsUsageError))
      .ToBe('--jobs requires a value');
    Expect<Boolean>(IsUsageError).ToBe(False);
    Expect<string>(ParseMessage(['t.js', '-j'], Options, IsUsageError))
      .ToBe('-j requires a value');
    Expect<Boolean>(IsUsageError).ToBe(False);
    Expect<string>(ParseMessage(['-j', '--jobs=4'], Options, IsUsageError))
      .ToBe('-j requires a value');
    Expect<Boolean>(IsUsageError).ToBe(False);
    Expect<Boolean>(Jobs.Present).ToBe(False);
  finally
    Jobs.Free;
  end;
end;

procedure TCLIOptionsTests.TestShortFlagDoesNotConsumeNextArgument;
var
  Update: TFlagOption;
  Options: TOptionArray;
  Positionals: TStringList;
begin
  Update := TFlagOption.Create('update', 'Update snapshots');
  try
    Update.ShortName := 'u';
    SetLength(Options, 1);
    Options[0] := Update;
    Positionals := ParseArguments(['-u', 't.js'], Options);
    try
      Expect<Boolean>(Update.Present).ToBe(True);
      Expect<Integer>(Positionals.Count).ToBe(1);
      Expect<string>(Positionals[0]).ToBe('t.js');
    finally
      Positionals.Free;
    end;
  finally
    Update.Free;
  end;
end;

procedure TCLIOptionsTests.TestAttachedShortOptionIsNotAValue;
var
  Jobs: TIntegerOption;
  Log: TStringOption;
  Options: TOptionArray;
  Positionals: TStringList;
  IsUsageError: Boolean;
begin
  Jobs := TIntegerOption.Create('jobs', 'Worker count');
  Log := TStringOption.Create('log', 'Log file');
  try
    Jobs.ShortName := 'j';
    SetLength(Options, 2);
    Options[0] := Jobs;
    Options[1] := Log;
    { `-j2` is an option of its own, so the option before it has no value. }
    Expect<string>(ParseMessage(['--jobs', '-j2'], Options, IsUsageError))
      .ToBe('--jobs requires a value');
    Expect<Boolean>(IsUsageError).ToBe(False);
    Expect<string>(ParseMessage(['-j', '-j2'], Options, IsUsageError))
      .ToBe('-j requires a value');
    Expect<Boolean>(IsUsageError).ToBe(False);
    Expect<string>(ParseMessage(['-j', '-j=2'], Options, IsUsageError))
      .ToBe('-j requires a value');
    Expect<Boolean>(IsUsageError).ToBe(False);
    { A string option would otherwise take `-j2` as its value silently. }
    Expect<string>(ParseMessage(['--log', '-j2'], Options, IsUsageError))
      .ToBe('--log requires a value');
    Expect<Boolean>(IsUsageError).ToBe(False);
    Expect<Boolean>(Log.Present).ToBe(False);
    Expect<Boolean>(Jobs.Present).ToBe(False);
    { `--log=-j2` names its value explicitly, so it keeps it. }
    Positionals := ParseArguments(['--log=-j2'], Options);
    try
      Expect<string>(Log.Value).ToBe('-j2');
      Expect<Boolean>(Jobs.Present).ToBe(False);
      Expect<Integer>(Positionals.Count).ToBe(0);
    finally
      Positionals.Free;
    end;
  finally
    Log.Free;
    Jobs.Free;
  end;
end;

procedure TCLIOptionsTests.TestFlagRejectsValue;
var
  Flag: TFlagOption;
  Options: TOptionArray;
  IsUsageError: Boolean;
begin
  Flag := TFlagOption.Create('silent', 'Silence');
  try
    SetLength(Options, 1);
    Options[0] := Flag;
    Expect<string>(ParseMessage(['--silent=false'], Options, IsUsageError))
      .ToBe('--silent does not take a value; got "false". Omit the flag to ' +
        'leave it off');
    Expect<Boolean>(IsUsageError).ToBe(True);
    Expect<string>(ParseMessage(['--silent='], Options, IsUsageError))
      .ToBe('--silent does not take a value; got "". Omit the flag to ' +
        'leave it off');
    Expect<Boolean>(Flag.Present).ToBe(False);
    { A short flag with a value is the same mistake, not an input path. }
    Flag.ShortName := 's';
    Expect<string>(ParseMessage(['-s=1'], Options, IsUsageError))
      .ToBe('-s does not take a value; got "1". Omit the flag to leave it ' +
        'off');
    Expect<Boolean>(IsUsageError).ToBe(True);
    Expect<Boolean>(Flag.Present).ToBe(False);
    Expect<string>(ParseMessage(['--silent'], Options, IsUsageError)).ToBe('');
    Expect<Boolean>(Flag.Present).ToBe(True);
  finally
    Flag.Free;
  end;
end;

procedure TCLIOptionsTests.TestScopeListBareAndScoped;
var
  Opt: TScopeListOption;
  Options: TOptionArray;
  Positionals: TStringList;
begin
  Opt := TScopeListOption.Create('allow-net', 'Allow net', '<host>');
  try
    SetLength(Options, 1);
    Options[0] := Opt;
    Positionals := ParseArguments(['--allow-net'], Options);
    Positionals.Free;
    Expect<Boolean>(Opt.Unscoped).ToBe(True);
    Expect<Integer>(Opt.Scopes.Count).ToBe(0);
  finally
    Opt.Free;
  end;
  Opt := TScopeListOption.Create('allow-net', 'Allow net', '<host>');
  try
    SetLength(Options, 1);
    Options[0] := Opt;
    Positionals := ParseArguments(['--allow-net=a.test,b.test'], Options);
    Positionals.Free;
    Expect<Boolean>(Opt.Unscoped).ToBe(False);
    Expect<string>(Opt.Scopes.CommaText).ToBe('a.test,b.test');
    Expect<string>(Opt.FormatForHelp).ToBe('--allow-net[=<host>,...]');
  finally
    Opt.Free;
  end;
end;

procedure TCLIOptionsTests.TestScopeListAccumulates;
var
  Opt: TScopeListOption;
  Options: TOptionArray;
  Positionals: TStringList;
begin
  Opt := TScopeListOption.Create('allow-read', 'Allow read', '<path>');
  try
    SetLength(Options, 1);
    Options[0] := Opt;
    Positionals := ParseArguments(['--allow-read=a', '--allow-read',
      '--allow-read=b,c'], Options);
    Positionals.Free;
    Expect<Boolean>(Opt.Unscoped).ToBe(True);
    Expect<string>(Opt.Scopes.CommaText).ToBe('a,b,c');
  finally
    Opt.Free;
  end;
end;

procedure TCLIOptionsTests.TestScopeListDoesNotConsumeNextArgument;
var
  Opt: TScopeListOption;
  Options: TOptionArray;
  Positionals: TStringList;
begin
  Opt := TScopeListOption.Create('allow-read', 'Allow read', '<path>');
  try
    SetLength(Options, 1);
    Options[0] := Opt;
    Positionals := ParseArguments(['--allow-read', 'foo.js'], Options);
    try
      Expect<Boolean>(Opt.Unscoped).ToBe(True);
      Expect<Integer>(Positionals.Count).ToBe(1);
      Expect<string>(Positionals[0]).ToBe('foo.js');
    finally
      Positionals.Free;
    end;
  finally
    Opt.Free;
  end;
end;

procedure TCLIOptionsTests.TestScopeListEmptyListRaises;
var
  Opt: TScopeListOption;
  Options: TOptionArray;
  IsUsageError: Boolean;
begin
  Opt := TScopeListOption.Create('allow-net', 'Allow net', '<host>', '',
    False, 'allow every public host');
  try
    SetLength(Options, 1);
    Options[0] := Opt;
    Expect<string>(ParseMessage(['--allow-net='], Options, IsUsageError))
      .ToBe('--allow-net= has an empty scope list; omit "=" to allow every ' +
        'public host');
    Expect<Boolean>(IsUsageError).ToBe(False);
  finally
    Opt.Free;
  end;
end;

procedure TCLIOptionsTests.TestScopeListEmptyItemRaises;
var
  Opt: TScopeListOption;
  Options: TOptionArray;
  IsUsageError: Boolean;
begin
  Opt := TScopeListOption.Create('allow-read', 'Allow read', '<path>');
  try
    SetLength(Options, 1);
    Options[0] := Opt;
    Expect<string>(ParseMessage(['--allow-read=a,,b'], Options,
      IsUsageError)).ToBe('Empty scope in --allow-read=a,,b');
    Expect<string>(ParseMessage(['--allow-read=a,'], Options,
      IsUsageError)).ToBe('Empty scope in --allow-read=a,');
    { A whitespace-only item is empty too: trimmed, it would become an
      unscoped grant. }
    Expect<string>(ParseMessage(['--allow-read=a, '], Options,
      IsUsageError)).ToBe('Empty scope in --allow-read=a, ');
    Expect<string>(ParseMessage(['--allow-read= '], Options,
      IsUsageError)).ToBe('Empty scope in --allow-read= ');
    Expect<string>(ParseMessage(['--allow-read=a,'#9',b'], Options,
      IsUsageError)).ToBe('Empty scope in --allow-read=a,'#9',b');
    Expect<Boolean>(IsUsageError).ToBe(False);
  finally
    Opt.Free;
  end;
end;

procedure TCLIOptionsTests.TestScopeListRequiredScope;
var
  Opt: TScopeListOption;
  Options: TOptionArray;
  IsUsageError: Boolean;
begin
  Opt := TScopeListOption.Create('allow-import', 'Allow import', '<source>',
    '', True, '', 'node_modules[=<dir>] or a provider such as github');
  try
    SetLength(Options, 1);
    Options[0] := Opt;
    Expect<string>(ParseMessage(['--allow-import'], Options, IsUsageError))
      .ToBe('--allow-import needs a scope: node_modules[=<dir>] or a ' +
        'provider such as github');
    Expect<string>(ParseMessage(['--allow-import='], Options, IsUsageError))
      .ToBe('--allow-import needs a scope: node_modules[=<dir>] or a ' +
        'provider such as github');
    Expect<string>(ParseMessage(['--allow-import=node_modules'], Options,
      IsUsageError)).ToBe('');
    Expect<string>(Opt.FormatForHelp).ToBe('--allow-import=<source>,...');
  finally
    Opt.Free;
  end;
end;

procedure TCLIOptionsTests.TestRemovedOptionRaises;
var
  Removed: TRemovedOption;
  Options: TOptionArray;
  IsUsageError: Boolean;
begin
  Removed := TRemovedOption.Create('stack-size', 'stack-size',
    'use --max-stack instead', 'use "max-stack" instead');
  try
    SetLength(Options, 1);
    Options[0] := Removed;
    Expect<string>(ParseMessage(['--stack-size=100'], Options, IsUsageError))
      .ToBe('--stack-size was removed in GocciaScript 0.14.0; use ' +
        '--max-stack instead');
    Expect<Boolean>(IsUsageError).ToBe(True);
    Expect<string>(ParseMessage(['--stack-size'], Options, IsUsageError))
      .ToBe('--stack-size was removed in GocciaScript 0.14.0; use ' +
        '--max-stack instead');
    Expect<Boolean>(Removed.Hidden).ToBe(True);
    Expect<Boolean>(Removed.ConsumesSeparateValue).ToBe(False);
  finally
    Removed.Free;
  end;
end;

procedure TCLIOptionsTests.TestHiddenOptionOmittedFromHelp;
var
  Visible, Hidden: TFlagOption;
  Options: TOptionArray;
  HelpText: string;
begin
  Visible := TFlagOption.Create('visible-flag', 'Shown');
  Hidden := TFlagOption.Create('hidden-flag', 'Not shown');
  try
    Hidden.Hidden := True;
    SetLength(Options, 2);
    Options[0] := Visible;
    Options[1] := Hidden;
    HelpText := GenerateHelpText('Test', '[options]', Options);
    Expect<Boolean>(Pos('--visible-flag', HelpText) > 0).ToBe(True);
    Expect<Boolean>(Pos('--hidden-flag', HelpText) > 0).ToBe(False);
  finally
    Visible.Free;
    Hidden.Free;
  end;
end;

procedure TCLIOptionsTests.TestUnitOptionsParse;
var
  Bytes: TByteSizeOption;
  Duration: TDurationOption;
  Count: TCountOption;
  Options: TOptionArray;
  Positionals: TStringList;
  IsUsageError: Boolean;
begin
  Bytes := TByteSizeOption.Create('max-memory', 'Memory');
  Duration := TDurationOption.Create('timeout', 'Timeout');
  Count := TCountOption.Create('max-stack', 'Stack');
  try
    SetLength(Options, 3);
    Options[0] := Bytes;
    Options[1] := Duration;
    Options[2] := Count;
    Positionals := ParseArguments(['--max-memory=64MiB', '--timeout', '5s',
      '--max-stack=2900'], Options);
    Positionals.Free;
    Expect<Int64>(Bytes.Value).ToBe(64 * 1024 * 1024);
    Expect<Integer>(Duration.Milliseconds(0)).ToBe(5000);
    Expect<Int64>(Count.Value).ToBe(2900);
    Expect<string>(ParseMessage(['--max-stack=-1'], Options, IsUsageError))
      .ToBe('Invalid value for --max-stack: -1 (use a non-negative whole ' +
        'number)');
    Expect<string>(Bytes.FormatForHelp).ToBe('--max-memory=<bytes>');
    Expect<string>(Duration.FormatForHelp).ToBe('--timeout=<duration>');
  finally
    Bytes.Free;
    Duration.Free;
    Count.Free;
  end;
end;

{ TFlagOption tests }

procedure TCLIOptionsTests.TestFlagOptionNotPresentInitially;
var
  Opt: TFlagOption;
begin
  Opt := TFlagOption.Create('verbose', 'Enable verbose output');
  try
    Expect<Boolean>(Opt.Present).ToBe(False);
  finally
    Opt.Free;
  end;
end;

procedure TCLIOptionsTests.TestFlagOptionApply;
var
  Opt: TFlagOption;
begin
  Opt := TFlagOption.Create('verbose', 'Enable verbose output');
  try
    Opt.Apply('');
    Expect<Boolean>(Opt.Present).ToBe(True);
  finally
    Opt.Free;
  end;
end;

{ TStringOption tests }

procedure TCLIOptionsTests.TestStringOptionApply;
var
  Opt: TStringOption;
begin
  Opt := TStringOption.Create('output', 'Output path');
  try
    Opt.Apply('hello');
    Expect<Boolean>(Opt.Present).ToBe(True);
    Expect<string>(Opt.Value).ToBe('hello');
  finally
    Opt.Free;
  end;
end;

procedure TCLIOptionsTests.TestStringOptionValueOrWhenPresent;
var
  Opt: TStringOption;
begin
  Opt := TStringOption.Create('output', 'Output path');
  try
    Opt.Apply('hello');
    Expect<string>(Opt.ValueOr('fallback')).ToBe('hello');
  finally
    Opt.Free;
  end;
end;

procedure TCLIOptionsTests.TestStringOptionValueOrWhenAbsent;
var
  Opt: TStringOption;
begin
  Opt := TStringOption.Create('output', 'Output path');
  try
    Expect<string>(Opt.ValueOr('fallback')).ToBe('fallback');
  finally
    Opt.Free;
  end;
end;

procedure TCLIOptionsTests.TestStringOptionMarkPresentClearsValue;
var
  Opt: TStringOption;
begin
  Opt := TStringOption.Create('output', 'Output path');
  try
    Opt.Apply('configured.map');
    Opt.MarkPresent;
    Expect<Boolean>(Opt.Present).ToBe(True);
    Expect<string>(Opt.Value).ToBe('');
    Expect<string>(Opt.ValueOr('fallback')).ToBe('');
  finally
    Opt.Free;
  end;
end;

procedure TCLIOptionsTests.TestOptionalStringOptionParsing;

  procedure ExpectSourceMapParse(const AExpectedValue: string;
    const AArgs: array of string);
  var
    Opt: TOptionalStringOption;
    Options: TOptionArray;
    Positionals: TStringList;
    Bytes: array of RawByteString;
    I: Integer;
    FromBytes: Boolean;
  begin
    { as text, and as a host path read from the arguments' bytes, where a
      bare `--source-map` has no value either }
    Bytes := nil;
    SetLength(Bytes, Length(AArgs));
    for I := 0 to High(AArgs) do
      Bytes[I] := ArgumentBytes(AArgs[I], []);
    for FromBytes := False to True do
    begin
      Opt := TOptionalStringOption.Create('source-map', 'Write source map');
      try
        Opt.WritesHostFile := FromBytes;
        SetLength(Options, 1);
        Options[0] := Opt;
        if FromBytes then
          Positionals := ParseArguments(AArgs, Bytes, Options, True)
        else
          Positionals := ParseArguments(AArgs, Options);
        try
          Expect<Boolean>(Opt.Present).ToBe(True);
          Expect<string>(Opt.Value).ToBe(AExpectedValue);
          Expect<Integer>(Positionals.Count).ToBe(1);
          Expect<string>(Positionals[0]).ToBe('positional');
        finally
          Positionals.Free;
        end;
      finally
        Opt.Free;
      end;
    end;
  end;

begin
  ExpectSourceMapParse('', ['--source-map', 'positional']);
  ExpectSourceMapParse('out.map', ['--source-map=out.map', 'positional']);
end;

procedure TCLIOptionsTests.TestRequiredValueOptionAcceptsDashPrefixedValues;
var
  IntegerOpt: TIntegerOption;
  StringOpt: TStringOption;
  Options: TOptionArray;
  Positionals: TStringList;
begin
  IntegerOpt := TIntegerOption.Create('timeout', 'Timeout in ms');
  try
    SetLength(Options, 1);
    Options[0] := IntegerOpt;
    Positionals := ParseArguments(['--timeout', '-1'], Options);
    try
      Expect<Integer>(IntegerOpt.Value).ToBe(-1);
      Expect<Integer>(Positionals.Count).ToBe(0);
    finally
      Positionals.Free;
    end;
  finally
    IntegerOpt.Free;
  end;

  StringOpt := TStringOption.Create('output', 'Output path');
  try
    SetLength(Options, 1);
    Options[0] := StringOpt;
    Positionals := ParseArguments(['--output', '-tmp'], Options);
    try
      Expect<string>(StringOpt.Value).ToBe('-tmp');
      Expect<Integer>(Positionals.Count).ToBe(0);
    finally
      Positionals.Free;
    end;
  finally
    StringOpt.Free;
  end;
end;

{ TIntegerOption tests }

procedure TCLIOptionsTests.TestIntegerOptionApply;
var
  Opt: TIntegerOption;
begin
  Opt := TIntegerOption.Create('timeout', 'Timeout in ms');
  try
    Opt.Apply('42');
    Expect<Boolean>(Opt.Present).ToBe(True);
    Expect<Integer>(Opt.Value).ToBe(42);
  finally
    Opt.Free;
  end;
end;

procedure TCLIOptionsTests.TestIntegerOptionValueOrWhenPresent;
var
  Opt: TIntegerOption;
begin
  Opt := TIntegerOption.Create('timeout', 'Timeout in ms');
  try
    Opt.Apply('42');
    Expect<Integer>(Opt.ValueOr(100)).ToBe(42);
  finally
    Opt.Free;
  end;
end;

procedure TCLIOptionsTests.TestIntegerOptionValueOrWhenAbsent;
var
  Opt: TIntegerOption;
begin
  Opt := TIntegerOption.Create('timeout', 'Timeout in ms');
  try
    Expect<Integer>(Opt.ValueOr(100)).ToBe(100);
  finally
    Opt.Free;
  end;
end;

procedure TCLIOptionsTests.TestIntegerOptionInvalidValue;
var
  Opt: TIntegerOption;
  Raised: Boolean;
begin
  Opt := TIntegerOption.Create('timeout', 'Timeout in ms');
  try
    Raised := False;
    try
      Opt.Apply('notanumber');
    except
      on E: TParseError do
        Raised := True;
    end;
    Expect<Boolean>(Raised).ToBe(True);
  finally
    Opt.Free;
  end;
end;

{ TRepeatableOption tests }

procedure TCLIOptionsTests.TestRepeatableOptionMultipleValues;
var
  Opt: TRepeatableOption;
begin
  Opt := TRepeatableOption.Create('alias', 'Import alias');
  try
    Opt.Apply('@/=./src/');
    Opt.Apply('config=./config/default.js');
    Opt.Apply('utils=./lib/utils.js');
    Expect<Boolean>(Opt.Present).ToBe(True);
    Expect<Integer>(Opt.Values.Count).ToBe(3);
    Expect<string>(Opt.Values[0]).ToBe('@/=./src/');
    Expect<string>(Opt.Values[1]).ToBe('config=./config/default.js');
    Expect<string>(Opt.Values[2]).ToBe('utils=./lib/utils.js');
  finally
    Opt.Free;
  end;
end;

{ TEnumOption tests — uses local TTestColor enum }

procedure TCLIOptionsTests.TestEnumOptionFirstValue;
var
  Opt: TEnumOption<TTestColor>;
begin
  Opt := TEnumOption<TTestColor>.Create('color', 'Pick a color');
  try
    Opt.Apply('red');
    Expect<Boolean>(Opt.Present).ToBe(True);
    Expect<Boolean>(Opt.Matches(tcRed)).ToBe(True);
  finally
    Opt.Free;
  end;
end;

procedure TCLIOptionsTests.TestEnumOptionSecondValue;
var
  Opt: TEnumOption<TTestColor>;
begin
  Opt := TEnumOption<TTestColor>.Create('color', 'Pick a color');
  try
    Opt.Apply('blue');
    Expect<Boolean>(Opt.Present).ToBe(True);
    Expect<Boolean>(Opt.Matches(tcBlue)).ToBe(True);
  finally
    Opt.Free;
  end;
end;

procedure TCLIOptionsTests.TestEnumOptionInvalidValue;
var
  Opt: TEnumOption<TTestColor>;
  Raised: Boolean;
begin
  Opt := TEnumOption<TTestColor>.Create('color', 'Pick a color');
  try
    Raised := False;
    try
      Opt.Apply('invalid');
    except
      on E: TParseError do
        Raised := True;
    end;
    Expect<Boolean>(Raised).ToBe(True);
  finally
    Opt.Free;
  end;
end;

procedure TCLIOptionsTests.TestEnumOptionValidValues;
var
  Opt: TEnumOption<TTestColor>;
begin
  Opt := TEnumOption<TTestColor>.Create('color', 'Pick a color');
  try
    Expect<string>(Opt.ValidValues).ToBe('red, blue');
  finally
    Opt.Free;
  end;
end;

procedure TCLIOptionsTests.TestEnumOptionFormatForHelp;
var
  Opt: TEnumOption<TTestColor>;
begin
  Opt := TEnumOption<TTestColor>.Create('color', 'Pick a color');
  try
    Expect<string>(Opt.FormatForHelp).ToBe('--color=red|blue');
  finally
    Opt.Free;
  end;
end;

{ TOptionList tests }

procedure TCLIOptionsTests.TestOptionListAddFlagAndString;
var
  List: TOptionList;
  Arr: TOptionArray;
begin
  List := TOptionList.Create;
  try
    List.AddFlag('verbose', 'Enable verbose output');
    List.AddString('output', 'Output file path');
    Arr := List.Options;
    Expect<Integer>(Length(Arr)).ToBe(2);
    Expect<string>(Arr[0].LongName).ToBe('verbose');
    Expect<string>(Arr[1].LongName).ToBe('output');
  finally
    List.Free;
  end;
end;

{ ConcatOptions tests — uses OptionList, no engine/coverage dependency }

procedure TCLIOptionsTests.TestConcatOptionsMergesTwoArrays;
var
  ListA, ListB: TOptionList;
  Combined: TOptionArray;
begin
  ListA := TOptionList.Create;
  ListB := TOptionList.Create;
  try
    ListA.AddFlag('alpha', 'First flag');
    ListA.AddString('beta', 'First string');
    ListB.AddFlag('gamma', 'Second flag');
    Combined := ConcatOptions([ListA.Options, ListB.Options]);
    Expect<Integer>(Length(Combined)).ToBe(3);
    Expect<string>(Combined[0].LongName).ToBe('alpha');
    Expect<string>(Combined[1].LongName).ToBe('beta');
    Expect<string>(Combined[2].LongName).ToBe('gamma');
  finally
    ListB.Free;
    ListA.Free;
  end;
end;

{ GenerateHelpText tests }

procedure TCLIOptionsTests.TestGenerateHelpText;
var
  List: TOptionList;
  HelpText: string;
begin
  List := TOptionList.Create;
  try
    List.AddFlag('verbose', 'Enable verbose output');
    List.AddString('output', 'Output file path');
    HelpText := GenerateHelpText('myapp', '[options] <file>', List.Options);
    Expect<Boolean>(Pos('myapp', HelpText) > 0).ToBe(True);
    Expect<Boolean>(Pos('--verbose', HelpText) > 0).ToBe(True);
    Expect<Boolean>(Pos('--output', HelpText) > 0).ToBe(True);
    Expect<Boolean>(Pos('Enable verbose output', HelpText) > 0).ToBe(True);
    Expect<Boolean>(Pos('Output file path', HelpText) > 0).ToBe(True);
  finally
    List.Free;
  end;
end;

{ FromCommandLine tests }

procedure TCLIOptionsTests.TestFromCommandLineIsFalseInitially;
var
  Opt: TFlagOption;
begin
  Opt := TFlagOption.Create('feature', 'Enable feature');
  try
    Expect<Boolean>(Opt.FromCommandLine).ToBe(False);
  finally
    Opt.Free;
  end;
end;

procedure TCLIOptionsTests.TestMarkFromCommandLineSetsTrue;
var
  Opt: TFlagOption;
begin
  Opt := TFlagOption.Create('feature', 'Enable feature');
  try
    Opt.Apply('');
    Opt.MarkFromCommandLine;
    Expect<Boolean>(Opt.Present).ToBe(True);
    Expect<Boolean>(Opt.FromCommandLine).ToBe(True);
  finally
    Opt.Free;
  end;
end;

procedure TCLIOptionsTests.TestConfigAppliedOptionNotFromCommandLine;
var
  Opt: TFlagOption;
  Options: TOptionArray;
  Entries: TConfigEntryArray;
begin
  Opt := TFlagOption.Create('feature', 'Enable feature');
  try
    SetLength(Options, 1);
    Options[0] := Opt;
    SetLength(Entries, 1);
    Entries[0].Key := 'feature';
    Entries[0].Value := 'true';
    Entries[0].Kind := cvkBoolean;

    ApplyConfigEntries(Entries, Options);

    Expect<Boolean>(Opt.Present).ToBe(True);
    Expect<Boolean>(Opt.FromCommandLine).ToBe(False);
  finally
    Opt.Free;
  end;
end;

{ Under ISO-8859-1 the bytes 64 C3 A9, the UTF-8 of dé, are decoded as the
  text dÃ©; a file name is UTF-8 in every locale (ADR 0340), so an option that
  names a host path, and a positional path, take the text of the bytes as
  UTF-8, in each place a value can be given, and any other value keeps the
  decoded text. }
procedure TCLIOptionsTests.TestHostPathArgumentsAreReadAsUTF8;
const
  UTF8_OF_E_ACUTE: array[0..1] of Byte = ($C3, $A9);
var
  HostPath, Output, Label_: TStringOption;
  Paths: TRepeatableOption;
  Options: TOptionArray;
  Positionals: TStringList;
  Decoded, Path: string;
begin
  Decoded := 'd' + Char($00C3) + Char($00A9);
  Path := 'd' + Char($00E9);
  HostPath := TStringOption.Create('host-path', 'A host path');
  Output := TStringOption.Create('output', 'A file to write');
  Label_ := TStringOption.Create('label', 'Text');
  Paths := TRepeatableOption.Create('paths', 'Host paths');
  try
    HostPath.NamesHostPath := True;
    HostPath.ShortName := 'h';
    { an option that writes a host file names a host path }
    Output.WritesHostFile := True;
    Paths.NamesHostPath := True;
    Paths.ShortName := 'p';
    Expect<Boolean>(Output.NamesHostPath).ToBe(True);
    Expect<Boolean>(Label_.NamesHostPath).ToBe(False);
    SetLength(Options, 4);
    Options[0] := HostPath;
    Options[1] := Output;
    Options[2] := Label_;
    Options[3] := Paths;
    Positionals := ParseArguments(
      ['--host-path', Decoded, '--output=' + Decoded, '--label=' + Decoded,
       '-p', Decoded, '-p' + Decoded, Decoded],
      [ArgumentBytes('--host-path', []),
       ArgumentBytes('d', UTF8_OF_E_ACUTE),
       ArgumentBytes('--output=d', UTF8_OF_E_ACUTE),
       ArgumentBytes('--label=d', UTF8_OF_E_ACUTE),
       ArgumentBytes('-p', []),
       ArgumentBytes('d', UTF8_OF_E_ACUTE),
       ArgumentBytes('-pd', UTF8_OF_E_ACUTE),
       ArgumentBytes('d', UTF8_OF_E_ACUTE)],
      Options, True);
    try
      Expect<string>(HostPath.Value).ToBe(Path);
      Expect<string>(Output.Value).ToBe(Path);
      Expect<string>(Label_.Value).ToBe(Decoded);
      Expect<Integer>(Paths.Values.Count).ToBe(2);
      Expect<string>(Paths.Values[0]).ToBe(Path);
      Expect<string>(Paths.Values[1]).ToBe(Path);
      Expect<Integer>(Positionals.Count).ToBe(1);
      Expect<string>(Positionals[0]).ToBe(Path);
    finally
      Positionals.Free;
    end;

    { without APositionalPaths a positional keeps its text; with no bytes
      every value does }
    Positionals := ParseArguments(['-h', Decoded, Decoded],
      [ArgumentBytes('-h', []), ArgumentBytes('d', UTF8_OF_E_ACUTE),
       ArgumentBytes('d', UTF8_OF_E_ACUTE)], Options, False);
    try
      Expect<string>(HostPath.Value).ToBe(Path);
      Expect<string>(Positionals[0]).ToBe(Decoded);
    finally
      Positionals.Free;
    end;
    Positionals := ParseArguments(['--host-path', Decoded, Decoded], Options);
    try
      Expect<string>(HostPath.Value).ToBe(Decoded);
      Expect<string>(Positionals[0]).ToBe(Decoded);
    finally
      Positionals.Free;
    end;
  finally
    Paths.Free;
    Label_.Free;
    Output.Free;
    HostPath.Free;
  end;
end;

{ E9, ISO-8859-1's byte for U+00E9, is not UTF-8: no text names that file,
  so the run is refused rather than handed a path with U+FFFD in it }
procedure TCLIOptionsTests.TestHostPathArgumentThatIsNotUTF8Raises;
const
  LATIN1_OF_E_ACUTE: array[0..0] of Byte = ($E9);
var
  HostPath: TStringOption;
  Help: TFlagOption;
  Options: TOptionArray;
  Decoded, Message: string;
  IsUsageError: Boolean;
  Positionals: TStringList;
begin
  Decoded := 'd' + Char($00E9);
  HostPath := TStringOption.Create('host-path', 'A host path');
  Help := TFlagOption.Create('help', 'Show this help message');
  try
    HostPath.NamesHostPath := True;
    SetLength(Options, 2);
    Options[0] := HostPath;
    Options[1] := Help;
    Message := '';
    IsUsageError := False;
    try
      Positionals := ParseArguments(['--host-path=' + Decoded],
        [ArgumentBytes('--host-path=d', LATIN1_OF_E_ACUTE)], Options, False);
      Positionals.Free;
    except
      on E: TCLIUsageError do
      begin
        IsUsageError := True;
        Message := E.Message;
      end;
    end;
    Expect<Boolean>(IsUsageError).ToBe(True);
    Expect<string>(Message).ToBe('--host-path d\xE9: the path''s ' +
      'bytes are not UTF-8, and a file name is UTF-8 in every locale');

    Message := '';
    try
      Positionals := ParseArguments([Decoded],
        [ArgumentBytes('d', LATIN1_OF_E_ACUTE)], Options, True);
      Positionals.Free;
    except
      on E: TCLIUsageError do
        Message := E.Message;
    end;
    Expect<string>(Message).ToBe('d\xE9: the path''s bytes are not ' +
      'UTF-8, and a file name is UTF-8 in every locale');

    { --help answers, wherever it stands: the refusal waits for the whole
      command line }
    Message := '';
    try
      Positionals := ParseArguments([Decoded, '--help'],
        [ArgumentBytes('d', LATIN1_OF_E_ACUTE), ArgumentBytes('--help', [])],
        Options, True);
      try
        Expect<Integer>(Positionals.Count).ToBe(0);
      finally
        Positionals.Free;
      end;
    except
      on E: TCLIUsageError do
        Message := E.Message;
    end;
    Expect<string>(Message).ToBe('');
    Expect<Boolean>(Help.Present).ToBe(True);
  finally
    Help.Free;
    HostPath.Free;
  end;
end;

{ Under ISO-8859-1 the argument `--module=./dé.js=dé`, its é each the UTF-8
  bytes C3 A9, is decoded as `./dÃ©.js=dÃ©`. A module name is read as UTF-8,
  as a path is, since the import that names it is UTF-8 text; the source after
  the first '=' keeps the decoded text, as any text argument does (ADR 0280).
  A name whose bytes are not UTF-8 is refused with a path's message, naming
  only the name's bytes, and a source in the locale's bytes is not. }
procedure TCLIOptionsTests.TestModuleNameIsReadAsUTF8;
const
  { `./dé.js=dé` after `--module=` or alone, é as UTF-8 }
  UTF8_TAIL: array[0..11] of Byte = (Ord('.'), Ord('/'), Ord('d'), $C3, $A9,
    Ord('.'), Ord('j'), Ord('s'), Ord('='), Ord('d'), $C3, $A9);
  { `./dé.js`, é as ISO-8859-1's E9 }
  LATIN1_NAME: array[0..6] of Byte = (Ord('.'), Ord('/'), Ord('d'), $E9,
    Ord('.'), Ord('j'), Ord('s'));
  { `x=dé=`, é as ISO-8859-1's E9 }
  LATIN1_SOURCE: array[0..4] of Byte = (Ord('x'), Ord('='), Ord('d'), $E9,
    Ord('='));
var
  Module: TRepeatableOption;
  Options: TOptionArray;
  Positionals: TStringList;
  Decoded, Message: string;
  IsUsageError: Boolean;
begin
  Decoded := './d' + Char($00C3) + Char($00A9) + '.js=d' + Char($00C3) +
    Char($00A9);
  Module := TRepeatableOption.Create('module', 'A virtual module');
  try
    Module.ModuleNameBeforeEquals := True;
    Expect<Boolean>(Module.NamesHostPath).ToBe(False);
    SetLength(Options, 1);
    Options[0] := Module;
    Positionals := ParseArguments(
      ['--module=' + Decoded, '--module', Decoded, '--module=./d' + Char($00C3) + Char($00A9) +
       '.js'],
      [ArgumentBytes('--module=', UTF8_TAIL),
       ArgumentBytes('--module', []),
       ArgumentBytes('', UTF8_TAIL),
       ArgumentBytes('--module=', [Ord('.'), Ord('/'), Ord('d'), $C3, $A9,
         Ord('.'), Ord('j'), Ord('s')])],
      Options, False);
    try
      Expect<Integer>(Module.Values.Count).ToBe(3);
      Expect<string>(Module.Values[0]).ToBe('./d' + Char($00E9) + '.js=d' +
        Char($00C3) + Char($00A9));
      Expect<string>(Module.Values[1]).ToBe(Module.Values[0]);
      { a value with no '=' is all name }
      Expect<string>(Module.Values[2]).ToBe('./d' + Char($00E9) + '.js');
    finally
      Positionals.Free;
    end;

    { a source in the locale's bytes stays its decoded text }
    Module.Values.Clear;
    Positionals := ParseArguments(['--module=x=d' + Char($00E9) + '='],
      [ArgumentBytes('--module=', LATIN1_SOURCE)], Options, False);
    try
      Expect<string>(Module.Values[0]).ToBe('x=d' + Char($00E9) + '=');
    finally
      Positionals.Free;
    end;

    Message := '';
    IsUsageError := False;
    try
      Positionals := ParseArguments(
        ['--module=./d' + Char($00E9) + '.js=d' + Char($00E9)],
        [ArgumentBytes('--module=', LATIN1_NAME) +
         ArgumentBytes('=d', [$E9])], Options, False);
      Positionals.Free;
    except
      on E: TCLIUsageError do
      begin
        IsUsageError := True;
        Message := E.Message;
      end;
    end;
    Expect<Boolean>(IsUsageError).ToBe(True);
    Expect<string>(Message).ToBe('--module ./d\xE9.js: the path''s bytes ' +
      'are not UTF-8, and a file name is UTF-8 in every locale');
  finally
    Module.Free;
  end;
end;

begin
  TestRunnerProgram.AddSuite(TCLIOptionsTests.Create('CLI Options'));
  TestRunnerProgram.Run;
  ExitCode := TestResultToExitCode;
end.
