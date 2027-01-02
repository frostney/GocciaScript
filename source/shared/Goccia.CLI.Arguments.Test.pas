program Goccia.CLI.Arguments.Test;

{$I Goccia.inc}

uses
  Classes,
  SysUtils,

  CLI.Options,
  TestingPascalLibrary,

  Goccia.CLI.Arguments,
  Goccia.CLI.ConfigFile,
  Goccia.CLI.OptionTraits,
  Goccia.ProcessEncoding;

type
  TGocciaArgumentsTests = class(TTestSuite)
  private
    procedure TestOptionalStringOptionParsing;
    procedure TestRequiredValueOptionAcceptsDashPrefixedValues;
    procedure TestConfigAppliedOptionNotFromCommandLine;
    procedure TestFlagRejectsValue;
    procedure TestSeedFlag;
    procedure TestShortOptionTakesNextArgument;
    procedure TestShortOptionTakesAttachedValue;
    procedure TestShortOptionWithoutValueMatchesLongForm;
    procedure TestShortFlagDoesNotConsumeNextArgument;
    procedure TestAttachedShortOptionIsNotAValue;
    procedure TestScopeListDoesNotConsumeNextArgument;
    procedure TestRemovedOptionRaises;
    procedure TestHostPathArgumentsAreReadAsUTF8;
    procedure TestHostPathArgumentThatIsNotUTF8Raises;
    procedure TestModuleNameIsReadAsUTF8;
    procedure TestErrorsNameTheTextOfTheBytes;
    procedure TestEndOfOptionsMarker;
    procedure TestUnpairedSurrogateIsRefused;
  public
    procedure SetupTests; override;
  end;

procedure TGocciaArgumentsTests.SetupTests;
begin
  Test('OptionalStringOption parsing keeps positionals', TestOptionalStringOptionParsing);
  Test('Required value option accepts dash-prefixed values', TestRequiredValueOptionAcceptsDashPrefixedValues);
  Test('Config-applied option has Present but not FromCommandLine', TestConfigAppliedOptionNotFromCommandLine);
  Test('A flag given a value is a usage error', TestFlagRejectsValue);
  Test('A seed flag takes its seed after = only', TestSeedFlag);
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
  Test('Scope list: the next argument is never consumed',
    TestScopeListDoesNotConsumeNextArgument);
  Test('A removed option raises naming its replacement',
    TestRemovedOptionRaises);
  Test('A host path argument is read from its bytes as UTF-8, other values ' +
    'as their text', TestHostPathArgumentsAreReadAsUTF8);
  Test('A host path argument whose bytes are not UTF-8 is a usage error',
    TestHostPathArgumentThatIsNotUTF8Raises);
  Test('A module name is read from its bytes as UTF-8, its source as text',
    TestModuleNameIsReadAsUTF8);
  Test('An error for an argument read from bytes names its text',
    TestErrorsNameTheTextOfTheBytes);
  Test('What follows -- is positional, whatever it looks like',
    TestEndOfOptionsMarker);
  Test('A path, a repeatable value and a scope with an unpaired surrogate are ' +
    'refused, and a surrogate pair is kept', TestUnpairedSurrogateIsRefused);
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

procedure TGocciaArgumentsTests.TestSeedFlag;

  procedure ExpectSeed(const AArgument: string; const ASeed: Int64;
    const AError: string = '');
  var
    Flag: TGocciaSeedFlagOption;
    Options: TOptionArray;
    Positionals: TStringList;
    Message: string;
    FromBytes: Boolean;
  begin
    for FromBytes := False to True do
    begin
      Flag := TGocciaSeedFlagOption.Create('deterministic', 'Seeded');
      try
        Flag.Maximum := 99;
        SetLength(Options, 1);
        Options[0] := Flag;
        Message := '';
        Positionals := nil;
        try
          if FromBytes then
            Positionals := ParseArgumentBytes([ArgumentBytes(AArgument, []),
              ArgumentBytes('7', [])], Options, True)
          else
            Positionals := ParseArguments([AArgument, '7'], Options);
        except
          on E: TParseError do
            Message := E.Message;
        end;
        try
          Expect<string>(Message).ToBe(AError);
          if AError = '' then
          begin
            Expect<Int64>(Flag.Value).ToBe(ASeed);
            Expect<Boolean>(Flag.Present).ToBe(True);
            Expect<string>(Positionals.CommaText).ToBe('7');
          end;
        finally
          Positionals.Free;
        end;
        Expect<string>(Flag.FormatForHelp).ToBe('--deterministic[=<seed>]');
      finally
        Flag.Free;
      end;
    end;
  end;

const
  INVALID = 'Invalid value for --deterministic: ';
  NO_COUNT = ' (use a non-negative whole number)';
begin
  ExpectSeed('--deterministic', 0);
  ExpectSeed('--deterministic=0', 0);
  ExpectSeed('--deterministic=99', 99);
  ExpectSeed('--deterministic=', 0, INVALID + NO_COUNT);
  ExpectSeed('--deterministic=true', 0, INVALID + 'true' + NO_COUNT);
  ExpectSeed('--deterministic=-1', 0, INVALID + '-1' + NO_COUNT);
  ExpectSeed('--deterministic=100', 0, INVALID + '100 (value is too large)');
end;

procedure TGocciaArgumentsTests.TestShortOptionTakesNextArgument;
var
  Jobs: TIntegerOption;
  Options: TOptionArray;
  Positionals: TStringList;
begin
  Jobs := TIntegerOption.Create('jobs', 'Worker count');
  try
    Jobs.ShortName := 'j';
    Jobs.AllowAttachedShortValue := True;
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

procedure TGocciaArgumentsTests.TestShortOptionTakesAttachedValue;
var
  Jobs: TIntegerOption;
  Options: TOptionArray;
  Positionals: TStringList;
begin
  Jobs := TIntegerOption.Create('jobs', 'Worker count');
  try
    Jobs.ShortName := 'j';
    Jobs.AllowAttachedShortValue := True;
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

procedure TGocciaArgumentsTests.TestShortOptionWithoutValueMatchesLongForm;
var
  Jobs: TIntegerOption;
  Options: TOptionArray;
  IsUsageError: Boolean;
begin
  Jobs := TIntegerOption.Create('jobs', 'Worker count');
  try
    Jobs.ShortName := 'j';
    Jobs.AllowAttachedShortValue := True;
    SetLength(Options, 1);
    Options[0] := Jobs;
    { The same usage error as `--jobs` with no value, so one option has one
      exit code. }
    Expect<string>(ParseMessage(['t.js', '--jobs'], Options, IsUsageError))
      .ToBe('--jobs requires a value');
    Expect<Boolean>(IsUsageError).ToBe(True);
    Expect<string>(ParseMessage(['t.js', '-j'], Options, IsUsageError))
      .ToBe('-j requires a value');
    Expect<Boolean>(IsUsageError).ToBe(True);
    Expect<string>(ParseMessage(['-j', '--jobs=4'], Options, IsUsageError))
      .ToBe('-j requires a value');
    Expect<Boolean>(IsUsageError).ToBe(True);
    Expect<Boolean>(Jobs.Present).ToBe(False);
  finally
    Jobs.Free;
  end;
end;

procedure TGocciaArgumentsTests.TestShortFlagDoesNotConsumeNextArgument;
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

procedure TGocciaArgumentsTests.TestAttachedShortOptionIsNotAValue;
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
    Jobs.AllowAttachedShortValue := True;
    SetLength(Options, 2);
    Options[0] := Jobs;
    Options[1] := Log;
    { `-j2` is an option of its own, so the option before it has no value. }
    Expect<string>(ParseMessage(['--jobs', '-j2'], Options, IsUsageError))
      .ToBe('--jobs requires a value');
    Expect<Boolean>(IsUsageError).ToBe(True);
    Expect<string>(ParseMessage(['-j', '-j2'], Options, IsUsageError))
      .ToBe('-j requires a value');
    Expect<Boolean>(IsUsageError).ToBe(True);
    Expect<string>(ParseMessage(['-j', '-j=2'], Options, IsUsageError))
      .ToBe('-j requires a value');
    Expect<Boolean>(IsUsageError).ToBe(True);
    { A string option would otherwise take `-j2` as its value silently. }
    Expect<string>(ParseMessage(['--log', '-j2'], Options, IsUsageError))
      .ToBe('--log requires a value');
    Expect<Boolean>(IsUsageError).ToBe(True);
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

procedure TGocciaArgumentsTests.TestFlagRejectsValue;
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

procedure TGocciaArgumentsTests.TestScopeListDoesNotConsumeNextArgument;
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

procedure TGocciaArgumentsTests.TestRemovedOptionRaises;
var
  Removed: TGocciaRemovedOption;
  Options: TOptionArray;
  IsUsageError: Boolean;
begin
  Removed := TGocciaRemovedOption.Create('stack-size', 'stack-size',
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

procedure TGocciaArgumentsTests.TestOptionalStringOptionParsing;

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
          Positionals := ParseArgumentBytes(Bytes, Options, True)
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

procedure TGocciaArgumentsTests.TestRequiredValueOptionAcceptsDashPrefixedValues;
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

procedure TGocciaArgumentsTests.TestConfigAppliedOptionNotFromCommandLine;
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

{ A file name is UTF-8 in every locale (ADR 0340), so an option that names a
  host path, and a positional path, take the text of the argument's bytes as
  UTF-8, in each place a value can be given. Any other value is text in the
  locale's code page, so the byte E9, which is not UTF-8, is no error there. }
procedure TGocciaArgumentsTests.TestHostPathArgumentsAreReadAsUTF8;
const
  UTF8_OF_E_ACUTE: array[0..1] of Byte = ($C3, $A9);
  LATIN1_OF_E_ACUTE: array[0..0] of Byte = ($E9);
var
  HostPath, Output, Label_: TStringOption;
  Paths: TRepeatableOption;
  Options: TOptionArray;
  Positionals: TStringList;
  LocaleText, Path: string;
begin
  LocaleText := TextFromLocaleBytes(ArgumentBytes('d', LATIN1_OF_E_ACUTE));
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
    Paths.AllowAttachedShortValue := True;
    Expect<Boolean>(Output.NamesHostPath).ToBe(True);
    Expect<Boolean>(Label_.NamesHostPath).ToBe(False);
    SetLength(Options, 4);
    Options[0] := HostPath;
    Options[1] := Output;
    Options[2] := Label_;
    Options[3] := Paths;
    Positionals := ParseArgumentBytes(
      [ArgumentBytes('--host-path', []),
       ArgumentBytes('d', UTF8_OF_E_ACUTE),
       ArgumentBytes('--output=d', UTF8_OF_E_ACUTE),
       ArgumentBytes('--label=d', LATIN1_OF_E_ACUTE),
       ArgumentBytes('-p', []),
       ArgumentBytes('d', UTF8_OF_E_ACUTE),
       ArgumentBytes('-pd', UTF8_OF_E_ACUTE),
       ArgumentBytes('d', UTF8_OF_E_ACUTE)],
      Options, True);
    try
      Expect<string>(HostPath.Value).ToBe(Path);
      Expect<string>(Output.Value).ToBe(Path);
      Expect<string>(Label_.Value).ToBe(LocaleText);
      Expect<Integer>(Paths.Values.Count).ToBe(2);
      Expect<string>(Paths.Values[0]).ToBe(Path);
      Expect<string>(Paths.Values[1]).ToBe(Path);
      Expect<Integer>(Positionals.Count).ToBe(1);
      Expect<string>(Positionals[0]).ToBe(Path);
    finally
      Positionals.Free;
    end;

    { without APositionalPaths a positional is text too }
    Positionals := ParseArgumentBytes(
      [ArgumentBytes('-h', []), ArgumentBytes('d', UTF8_OF_E_ACUTE),
       ArgumentBytes('d', LATIN1_OF_E_ACUTE)], Options, False);
    try
      Expect<string>(HostPath.Value).ToBe(Path);
      Expect<string>(Positionals[0]).ToBe(LocaleText);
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
procedure TGocciaArgumentsTests.TestHostPathArgumentThatIsNotUTF8Raises;
const
  LATIN1_OF_E_ACUTE: array[0..0] of Byte = ($E9);
var
  HostPath: TStringOption;
  Help: TFlagOption;
  Options: TOptionArray;
  Message: string;
  IsUsageError: Boolean;
  Positionals: TStringList;
begin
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
      Positionals := ParseArgumentBytes(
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
      Positionals := ParseArgumentBytes(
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
      Positionals := ParseArgumentBytes(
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

{ A module name is read as UTF-8, as a path is, since the import that names it
  is UTF-8 text; the source after the first '=' is text in the locale's code
  page, as any text argument is (ADR 0280).
  A name whose bytes are not UTF-8 is refused with a path's message, naming
  only the name's bytes, and a source in the locale's bytes is not. }
procedure TGocciaArgumentsTests.TestModuleNameIsReadAsUTF8;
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
  Message: string;
  IsUsageError: Boolean;
begin
  Module := TRepeatableOption.Create('module', 'A virtual module');
  try
    Module.ModuleNameBeforeEquals := True;
    Expect<Boolean>(Module.NamesHostPath).ToBe(False);
    SetLength(Options, 1);
    Options[0] := Module;
    Positionals := ParseArgumentBytes(
      [ArgumentBytes('--module=', UTF8_TAIL),
       ArgumentBytes('--module', []),
       ArgumentBytes('', UTF8_TAIL),
       ArgumentBytes('--module=', [Ord('.'), Ord('/'), Ord('d'), $C3, $A9,
         Ord('.'), Ord('j'), Ord('s')])],
      Options, False);
    try
      Expect<Integer>(Module.Values.Count).ToBe(3);
      Expect<string>(Module.Values[0]).ToBe('./d' + Char($00E9) + '.js=' +
        TextFromLocaleBytes(ArgumentBytes('d', [$C3, $A9])));
      Expect<string>(Module.Values[1]).ToBe(Module.Values[0]);
      { a value with no '=' is all name }
      Expect<string>(Module.Values[2]).ToBe('./d' + Char($00E9) + '.js');
    finally
      Positionals.Free;
    end;

    { a source in the locale's bytes stays its decoded text }
    Module.Values.Clear;
    Positionals := ParseArgumentBytes(
      [ArgumentBytes('--module=', LATIN1_SOURCE)], Options, False);
    try
      Expect<string>(Module.Values[0]).ToBe('x=' +
        TextFromLocaleBytes(ArgumentBytes('d', [$E9, Ord('=')])));
    finally
      Positionals.Free;
    end;

    Message := '';
    IsUsageError := False;
    try
      Positionals := ParseArgumentBytes(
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

{ Whether the package refuses the argument or its option does }
procedure TGocciaArgumentsTests.TestErrorsNameTheTextOfTheBytes;

  procedure ExpectError(const AArgument: RawByteString;
    const AOptions: TOptionArray; const AMessage: string);
  var
    Message: string;
  begin
    Message := '';
    try
      ParseArgumentBytes([AArgument], AOptions, True).Free;
    except
      on E: TParseError do
        Message := string(E.Message);
    end;
    Expect<string>(Message).ToBe(AMessage);
  end;

var
  Jobs: TIntegerOption;
  Options: TOptionArray;
  Text: string;
begin
  Text := TextFromLocaleBytes(ArgumentBytes('d', [$C3, $A9]));
  Jobs := TIntegerOption.Create('jobs', 'Worker count');
  try
    SetLength(Options, 1);
    Options[0] := Jobs;
    ExpectError(ArgumentBytes('--d', [$C3, $A9]), Options,
      'Unknown option: --' + Text);
    ExpectError(ArgumentBytes('--jobs=d', [$C3, $A9]), Options,
      'Invalid integer value for --jobs: ' + Text);
  finally
    Jobs.Free;
  end;
end;

procedure TGocciaArgumentsTests.TestEndOfOptionsMarker;
var
  Flag: TFlagOption;
  Options: TOptionArray;
  Positionals: TStringList;
begin
  Flag := TFlagOption.Create('silent', 'Silence');
  try
    SetLength(Options, 1);
    Options[0] := Flag;
    Positionals := ParseArgumentBytes([ArgumentBytes('--', []),
      ArgumentBytes('--silent', [])], Options, True);
    try
      Expect<Boolean>(Flag.Present).ToBe(False);
      Expect<Integer>(Positionals.Count).ToBe(1);
      Expect<string>(Positionals[0]).ToBe('--silent');
    finally
      Positionals.Free;
    end;
  finally
    Flag.Free;
  end;
end;

{ A Windows command line can hold one. The list that keeps the argument would
  hold U+FFFD in its place, which names another file. }
procedure TGocciaArgumentsTests.TestUnpairedSurrogateIsRefused;
const
  REASON = ' (it has a character that the program''s text encoding lacks)';
  PAIR = Char($D83D) + Char($DE00);
  UNPAIRED: array[0..1] of Char = (Char($D800), Char($DC00));
  { an exception's message is UTF-8 }
  SHOWN = 'a' + Char($FFFD) + '.js';
var
  Repeatable: TRepeatableOption;
  Scopes: TScopeListOption;
  Options: TOptionArray;
  Positionals: TStringList;
  Surrogate: Char;
  Name: string;
  IsUsageError: Boolean;
begin
  Repeatable := TRepeatableOption.Create('global', 'Global');
  Scopes := TScopeListOption.Create('allow-read', 'Allow read', '<path>');
  try
    SetLength(Options, 2);
    Options[0] := Repeatable;
    Options[1] := Scopes;
    for Surrogate in UNPAIRED do
    begin
      Name := 'a' + Surrogate + '.js';
      Expect<string>(ParseMessage([Name], Options, IsUsageError))
        .ToBe('Invalid argument: ' + SHOWN + REASON);
      Expect<Boolean>(IsUsageError).ToBe(True);
      Expect<string>(ParseMessage(['--', Name], Options, IsUsageError))
        .ToBe('Invalid argument: ' + SHOWN + REASON);
      Expect<Boolean>(IsUsageError).ToBe(True);
      Expect<string>(ParseMessage(['--global=' + Name], Options, IsUsageError))
        .ToBe('Invalid value for --global: ' + SHOWN + REASON);
      Expect<Boolean>(IsUsageError).ToBe(False);
      Expect<string>(ParseMessage(['--global', Name], Options, IsUsageError))
        .ToBe('Invalid value for --global: ' + SHOWN + REASON);
      Expect<Boolean>(IsUsageError).ToBe(False);
      Expect<string>(ParseMessage(['--allow-read=b.js,' + Name], Options,
        IsUsageError)).ToBe('Invalid value for --allow-read: b.js,' + SHOWN +
        REASON);
      Expect<Boolean>(IsUsageError).ToBe(False);
    end;
    Expect<Integer>(Repeatable.Values.Count).ToBe(0);
    Expect<Integer>(Scopes.Scopes.Count).ToBe(0);

    Name := 'a' + PAIR + '.js';
    Positionals := ParseArguments([Name, '--global=' + Name,
      '--allow-read=' + Name], Options);
    try
      Expect<string>(Positionals[0]).ToBe(Name);
      Expect<string>(Repeatable.Values[0]).ToBe(Name);
      Expect<string>(Scopes.Scopes[0]).ToBe(Name);
    finally
      Positionals.Free;
    end;
  finally
    Scopes.Free;
    Repeatable.Free;
  end;
end;

begin
  TestRunnerProgram.AddSuite(TGocciaArgumentsTests.Create('Command-line arguments'));
  TestRunnerProgram.Run;
  ExitCode := TestResultToExitCode;
end.
