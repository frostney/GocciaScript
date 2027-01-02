unit CLI.Parser;

{$I Shared.inc}

interface

uses
  Classes,

  CLI.Options;

const
  { The conventional end-of-options marker. Every argument after it is a
    positional, whatever it looks like; the marker itself is dropped. }
  END_OF_OPTIONS_MARKER = '--';

type
  TCommandLineArguments = array of string;
  {$IFDEF MSWINDOWS}
  TWindowsArguments = array of UnicodeString;
  {$ENDIF}

  { How ParseArguments reads a line where programs differ. None applies
    unless the program asks for it. }
  TParseRule = (
    { AStopAtFirstPositional of ParseArguments. }
    prStopAtFirstPositional,
    { AStrictSingleDash of ParseArguments. }
    prStrictSingleDash,
    { A flag given a value (`--verify=yes`, `--verify=`, `-V=1`) is a
      TCLIUsageError. Otherwise a long flag ignores the value and `-V=1` is
      an unknown single-dash argument. }
    prFlagsTakeNoValue,
    { An option that takes the next argument as its value takes any argument
      that does not read as an option itself, so `--offset -5` and
      `--output -tmp` have a value, while `-o --verify` and `-o -v` lack
      one. An argument reads as an option when it begins with `--`, when it
      is a dash and one character other than a digit, and when it is the
      short name of an option, alone or with an attached value (`-j2`).
      Otherwise a long option refuses every argument that begins with a dash
      and a short option takes every argument. }
    prSeparateValueUnlessOption,
    { An attached short value may be spelled with `=`, which is not part of
      it: `-j=2` gives `2`, as `-j2` does. Otherwise it gives `=2`. Both
      need AllowAttachedShortValue on the option. }
    prAttachedShortValueAfterEquals,
    { An argument that names no option (`--bogus`), an option without the
      value it needs (`--output` at the end of the line), and a positional
      that the returned list would change is a TCLIUsageError. Otherwise it
      is a TParseError, which a program that parses without a registry
      cannot tell from a value that an option refuses. }
    prRejectionsAreUsageErrors);
  TParseRules = set of TParseRule;

{ Parses AArguments against the given option definitions. Returns a
  TStringList of positional (non-option) arguments; the caller owns the
  returned list. Raises TParseError for unknown long flags and unmatched
  single-character short options. An unmatched multi-character
  single-dash token remains positional.

  A short option whose ConsumesSeparateValue is True consumes the
  following argument (`-o output`) when its ShortName matches exactly,
  including a value that begins with `-`. AllowAttachedShortValue
  additionally enables an attached suffix (`-dDEBUG`, `-Fusource`); the
  longest registered short-name prefix wins.

  END_OF_OPTIONS_MARKER ends option parsing: the arguments after it are
  returned as positionals, verbatim.

  AStopAtFirstPositional ends option parsing at the first positional as
  well: that argument and every argument after it are returned verbatim,
  including a later END_OF_OPTIONS_MARKER. A program that launches another
  program uses it to hand the rest of the line through untouched.

  AStrictSingleDash makes every single-dash argument read as an option
  that matches no short option or attached short value a TParseError
  (`Unknown option: -verify`), whatever its length. A negative number
  (`-5`, `-1.5`) and a lone `-` stay positionals, and a value a valued
  option consumes is unaffected (`-o -verify`).

  Under CLI_UNICODE_STRINGS an argument that the returned list would change
  (StringListKeeps) is a TParseError.

  The overload that takes ARules reads the arguments under those rules. An
  unusable argument is a TParseError, and a TCLIUsageError where TParseRule
  says so. }
function ParseArguments(const AArguments: array of string;
  const AOptions: TOptionArray;
  const AStopAtFirstPositional: Boolean = False;
  const AStrictSingleDash: Boolean = False): TStringList; overload;
function ParseArguments(const AArguments: array of string;
  const AOptions: TOptionArray; const ARules: TParseRules): TStringList;
  overload;

{ Number of trailing positionals taken verbatim after an explicit
  END_OF_OPTIONS_MARKER. Call on the unmodified ParseArguments result.
  A marker used as an option value or in a pass-through tail does not count. }
function ArgumentsAfterMarker(const APositionals: TStrings): Integer;

{ Reports whether `--<ALongName>` or `-<AShortName>` is spelled out as an
  option before option parsing ends at the first positional or at
  END_OF_OPTIONS_MARKER. Reads AArguments under ParseArguments' rules, so a
  value consumed by a valued option is never taken for the flag. An empty
  ALongName or AShortName matches nothing. Applies no option and raises
  nothing: an argument ParseArguments would reject is still compared.
  AStrictSingleDash reads the arguments as ParseArguments does with it, so
  an unknown single-dash argument is a rejected option, not the first
  positional, and a negative number is the first positional. FlagGiven
  and EndOfOptionsIndex need no such choice: they read the same arguments
  either way.

  A program that parses with ARules passes the same ones here, to FlagGiven
  and to EndOfOptionsIndex, since they decide which argument is a value.
  prStopAtFirstPositional changes none of the three. }
function LeadingFlagGiven(const AArguments: array of string;
  const AOptions: TOptionArray; const ALongName, AShortName: string;
  const AStrictSingleDash: Boolean = False): Boolean; overload;
function LeadingFlagGiven(const AArguments: array of string;
  const AOptions: TOptionArray; const ALongName, AShortName: string;
  const ARules: TParseRules): Boolean; overload;

{ Reports whether `--<ALongName>`, `-<AShortName>` or, when ABareWord is
  not empty, ABareWord in any letter case is given as an argument of its
  own before END_OF_OPTIONS_MARKER. Reads AArguments under ParseArguments'
  rules without AStopAtFirstPositional, so a value consumed by a valued
  option (`-o help`, `--output help`) is never taken for one of them. An
  empty ALongName, AShortName or ABareWord matches nothing, so a lone `-`
  is never a flag without a short name. Applies no option and raises
  nothing: an argument ParseArguments would reject is still compared. }
function FlagGiven(const AArguments: array of string;
  const AOptions: TOptionArray; const ALongName, AShortName: string;
  const ABareWord: string = ''): Boolean; overload;
function FlagGiven(const AArguments: array of string;
  const AOptions: TOptionArray;
  const ALongName, AShortName, ABareWord: string;
  const ARules: TParseRules): Boolean; overload;

{ The index of END_OF_OPTIONS_MARKER as ParseArguments reads it without
  AStopAtFirstPositional, or Length(AArguments) when the arguments have
  none. A `--` that a valued short option takes as its value is not the
  marker. Applies no option and raises nothing: an argument ParseArguments
  would reject is skipped. }
function EndOfOptionsIndex(const AArguments: array of string;
  const AOptions: TOptionArray): Integer; overload;
function EndOfOptionsIndex(const AArguments: array of string;
  const AOptions: TOptionArray; const ARules: TParseRules): Integer;
  overload;

{ The process's own arguments from position AStartArg onward.

  On Windows they are SplitCommandLine's, where ParamStr comes from the RTL's
  own splitter. That one takes an apostrophe for a quote character, a
  backslash before a quote for an ordinary character and `""` for a quote.
  Unless CLI_UNICODE_STRINGS is set, an argument that the system code page
  cannot hold is a UTF-8 string, marked as one, so that a conversion to
  UnicodeString gives the argument back. An unpaired surrogate has no UTF-8
  form either, and becomes the code page's replacement, usually `?`. }
function GetCommandLineArguments(
  const AStartArg: Integer = 1): TCommandLineArguments;

{$IFDEF MSWINDOWS}
{ Splits a command line as the system does (CommandLineToArgvW). The first
  item is the program's name as ACommandLine spells it. Raises EOSError when
  the system cannot split it. }
function SplitCommandLine(
  const ACommandLine: UnicodeString): TWindowsArguments;
{$ENDIF}

{ ParseArguments over the process's own arguments.

  AStartArg defaults to 1 (the first real argv after the program name).
  Callers that need to skip leading words pass a higher position.
  AStrictSingleDash and ARules are ParseArguments' choices of the same
  names. }
function ParseCommandLine(const AOptions: TOptionArray;
  AStartArg: Integer = 1;
  const AStrictSingleDash: Boolean = False): TStringList; overload;
function ParseCommandLine(const AOptions: TOptionArray;
  const ARules: TParseRules;
  const AStartArg: Integer = 1): TStringList; overload;

implementation

uses
  {$IFDEF MSWINDOWS}
  Windows,
  {$ENDIF}
  SysUtils;

{$IFDEF MSWINDOWS}
type
  PWideCharPointer = ^PWideChar;

function CommandLineToArgvW(ACommandLine: PWideChar;
  AArgumentCount: PInteger): PWideCharPointer; stdcall;
  external 'shell32' name 'CommandLineToArgvW';
{$ENDIF}

const
  LONG_FLAG_PREFIX = '--';
  SHORT_FLAG_CHAR = '-';
  FLAG_VALUE_SEPARATOR = '=';

type
  TParsedPositionals = class(TStringList)
  public
    AfterMarker: Integer;
  end;

  TArgumentKind = (akPositional, akEndOfOptions, akOption, akRejected);

  { How one argument reads at its position: the single description of the
    option syntax that ParseArguments, LeadingFlagGiven, FlagGiven and
    EndOfOptionsIndex share. }
  TArgumentReading = record
    Kind: TArgumentKind;
    Option: TOptionBase;  { akOption }
    Value: string;        { akOption }
    HasEquals: Boolean;   { akOption: the argument spelled `=` }
    Width: Integer;       { arguments read: 2 with a separated value }
    Rejection: string;    { akRejected: the error message }
    UsageError: Boolean;  { akRejected: a TCLIUsageError }
  end;

procedure SplitFlag(const AArg: string; out AName, AValue: string;
  out AHasEquals: Boolean);
var
  EqualPos: Integer;
  Body: string;
begin
  Body := Copy(AArg, Length(LONG_FLAG_PREFIX) + 1, MaxInt);
  EqualPos := Pos(FLAG_VALUE_SEPARATOR, Body);
  AHasEquals := EqualPos > 0;
  if AHasEquals then
  begin
    AName := Copy(Body, 1, EqualPos - 1);
    AValue := Copy(Body, EqualPos + 1, MaxInt);
  end
  else
  begin
    AName := Body;
    AValue := '';
  end;
end;

function FindOption(const AOptions: TOptionArray;
  const AName: string): TOptionBase;
var
  I: Integer;
begin
  for I := 0 to High(AOptions) do
    if AOptions[I].LongName = AName then
      Exit(AOptions[I]);
  Result := nil;
end;

function FindOptionShortExact(const AOptions: TOptionArray;
  const AShortName: string): TOptionBase;
var
  I: Integer;
begin
  for I := 0 to High(AOptions) do
    if AOptions[I].ShortName = AShortName then
      Exit(AOptions[I]);
  Result := nil;
end;

function FindOptionShortAttached(const AOptions: TOptionArray;
  const ABody: string; out AValue: string): TOptionBase;
var
  I, BestLength: Integer;
  ShortName: string;
begin
  Result := nil;
  AValue := '';
  BestLength := 0;
  for I := 0 to High(AOptions) do
  begin
    ShortName := AOptions[I].ShortName;
    { A flag takes no attached short value. An option that declines a
      separated value, such as an optional-value option, may still take
      an attached one, so this is not ConsumesSeparateValue. }
    if (ShortName <> '') and
       not (AOptions[I] is TFlagOption) and
       AOptions[I].AllowAttachedShortValue and
       (Length(ShortName) > BestLength) and
       (Length(ABody) > Length(ShortName)) and
       (Copy(ABody, 1, Length(ShortName)) = ShortName) then
    begin
      Result := AOptions[I];
      BestLength := Length(ShortName);
      AValue := Copy(ABody, BestLength + 1, MaxInt);
    end;
  end;
end;

{ A negative decimal number: `-` and digits, optionally with a fraction
  (`-5`, `-42`, `-1.5`). }
function IsNegativeNumber(const AArg: string): Boolean;
var
  I, Digits: Integer;
  SeenPoint: Boolean;
begin
  Result := False;
  if (Length(AArg) < 2) or (AArg[1] <> SHORT_FLAG_CHAR) then
    Exit;
  Digits := 0;
  SeenPoint := False;
  for I := 2 to Length(AArg) do
    if (AArg[I] >= '0') and (AArg[I] <= '9') then
      Inc(Digits)
    else if (AArg[I] = '.') and (not SeenPoint) and (Digits > 0) and
            (I < Length(AArg)) then
      SeenPoint := True
    else
      Exit;
  Result := Digits > 0;
end;

{ The flag that AArg gives a value to by its short name (`-V=1`), or nil. }
function FindShortFlagGivenValue(const AOptions: TOptionArray;
  const AArg: string; out AShortName, AValue: string): TOptionBase;
var
  EqualPos: Integer;
begin
  Result := nil;
  EqualPos := Pos(FLAG_VALUE_SEPARATOR, AArg);
  if EqualPos <= 2 then
    Exit;
  AShortName := Copy(AArg, 2, EqualPos - 2);
  AValue := Copy(AArg, EqualPos + 1, MaxInt);
  Result := FindOptionShortExact(AOptions, AShortName);
  if not (Result is TFlagOption) then
    Result := nil;
end;

{ Whether AArg is an option's spelling, so that under
  prSeparateValueUnlessOption it is no separate value for the option before
  it. }
function ReadsAsOption(const AArg: string;
  const AOptions: TOptionArray): Boolean;
var
  Name, Value: string;
begin
  if Copy(AArg, 1, Length(LONG_FLAG_PREFIX)) = LONG_FLAG_PREFIX then
    Exit(True);
  if (Length(AArg) < 2) or (AArg[1] <> SHORT_FLAG_CHAR) then
    Exit(False);
  Name := Copy(AArg, 2, MaxInt);
  Result := ((Length(AArg) = 2) and not IsNegativeNumber(AArg))
    or (FindOptionShortExact(AOptions, Name) <> nil)
    or (FindOptionShortAttached(AOptions, Name, Value) <> nil);
end;

procedure Reject(var AReading: TArgumentReading; const AMessage: string);
begin
  AReading.Kind := akRejected;
  AReading.Rejection := AMessage;
end;

procedure RejectFlagValue(var AReading: TArgumentReading;
  const AFlag, AValue: string);
begin
  Reject(AReading, Format('%s does not take a value; got "%s". Omit the ' +
    'flag to leave it off', [AFlag, AValue]));
  AReading.UsageError := True;
end;

{ Gives the option named by AArguments[AIndex] the next argument as its
  value, or rejects the reading when there is none for it. ARefusesDash is
  the default rule for the option's spelling: whether an argument that
  begins with a dash is no value. }
procedure ReadSeparateValue(var AReading: TArgumentReading;
  const AArguments: array of string; const AIndex: Integer;
  const AOptions: TOptionArray; const ARules: TParseRules;
  const ARefusesDash: Boolean);
var
  Missing: Boolean;
begin
  if AIndex >= High(AArguments) then
    Missing := True
  else if prSeparateValueUnlessOption in ARules then
    Missing := ReadsAsOption(AArguments[AIndex + 1], AOptions)
  else
    Missing := ARefusesDash and
      (Copy(AArguments[AIndex + 1], 1, 1) = SHORT_FLAG_CHAR);
  if Missing then
    Reject(AReading, Format('%s requires a value', [AArguments[AIndex]]))
  else
  begin
    AReading.Value := AArguments[AIndex + 1];
    AReading.Width := 2;
  end;
end;

function ReadArgument(const AArguments: array of string;
  const AIndex: Integer; const AOptions: TOptionArray;
  const ARules: TParseRules): TArgumentReading;
var
  Arg, FlagValue, Name: string;
  HasEquals: Boolean;
begin
  Arg := AArguments[AIndex];
  Result.Kind := akOption;
  Result.Option := nil;
  Result.Value := '';
  Result.Width := 1;
  Result.HasEquals := False;
  Result.Rejection := '';
  Result.UsageError := False;

  if Arg = END_OF_OPTIONS_MARKER then
    Result.Kind := akEndOfOptions
  else if Copy(Arg, 1, Length(LONG_FLAG_PREFIX)) = LONG_FLAG_PREFIX then
  begin
    SplitFlag(Arg, Name, Result.Value, HasEquals);
    Result.HasEquals := HasEquals;
    Result.Option := FindOption(AOptions, Name);
    if Result.Option = nil then
      Reject(Result, Format('Unknown option: --%s', [Name]))
    else if HasEquals then
    begin
      if (prFlagsTakeNoValue in ARules) and
         (Result.Option is TFlagOption) then
        RejectFlagValue(Result, LONG_FLAG_PREFIX + Name, Result.Value);
    end
    { Valued options accept the space-separated form (--mode release) as
      well as --mode=release; an option that declines a separated value,
      such as a flag, takes none. }
    else if Result.Option.ConsumesSeparateValue then
      ReadSeparateValue(Result, AArguments, AIndex, AOptions, ARules, True);
  end
  else if (Length(Arg) > 1) and
          (Arg[1] = SHORT_FLAG_CHAR) and
          (Arg[2] <> SHORT_FLAG_CHAR) then
  begin
    Name := Copy(Arg, 2, MaxInt);
    Result.Option := FindOptionShortExact(AOptions, Name);
    if Result.Option <> nil then
    begin
      if Result.Option.ConsumesSeparateValue then
        ReadSeparateValue(Result, AArguments, AIndex, AOptions, ARules,
          False);
      Exit;
    end;

    Result.Option := FindOptionShortAttached(AOptions, Name, Result.Value);
    if Result.Option <> nil then
    begin
      if (prAttachedShortValueAfterEquals in ARules) and
         (Copy(Result.Value, 1, 1) = FLAG_VALUE_SEPARATOR) then
      begin
        Delete(Result.Value, 1, 1);
        Result.HasEquals := True;
      end;
      Exit;
    end;

    if (prFlagsTakeNoValue in ARules) and
       (FindShortFlagGivenValue(AOptions, Arg, Name, FlagValue) <> nil) then
      RejectFlagValue(Result, SHORT_FLAG_CHAR + Name, FlagValue)
    { Preserve the pre-valued-short behavior for multi-character
      single-dash tokens when no option opted into attachment:
      they remain positional. A one-character short name is the
      only shape that was previously recognized and rejected as
      unknown. Strict parsing rejects every unknown single-dash
      argument except a negative number. }
    else if (prStrictSingleDash in ARules) and IsNegativeNumber(Arg) then
      Result.Kind := akPositional
    else if (prStrictSingleDash in ARules) or (Length(Arg) = 2) then
      Reject(Result, Format('Unknown option: %s', [Arg]))
    else
      Result.Kind := akPositional;
  end
  else
    Result.Kind := akPositional;
end;

{ The rules that the Boolean parameters of the older overloads name. }
function RulesOf(const AStopAtFirstPositional,
  AStrictSingleDash: Boolean): TParseRules;
begin
  Result := [];
  if AStopAtFirstPositional then
    Include(Result, prStopAtFirstPositional);
  if AStrictSingleDash then
    Include(Result, prStrictSingleDash);
end;

function ArgumentsAfterMarker(const APositionals: TStrings): Integer;
begin
  if APositionals is TParsedPositionals then
    Result := TParsedPositionals(APositionals).AfterMarker
  else
    Result := 0;
end;

function ParseArguments(const AArguments: array of string;
  const AOptions: TOptionArray;
  const AStopAtFirstPositional: Boolean = False;
  const AStrictSingleDash: Boolean = False): TStringList;
begin
  Result := ParseArguments(AArguments, AOptions,
    RulesOf(AStopAtFirstPositional, AStrictSingleDash));
end;

procedure RaiseRejection(const AMessage: string; const AUsageError: Boolean);
begin
  if AUsageError then
    raise TCLIUsageError.Create(AMessage)
  else
    raise TParseError.Create(AMessage);
end;

procedure AddPositional(const APositionals: TStrings;
  const AArgument: string; const ARules: TParseRules);
begin
  if not StringListKeeps(AArgument) then
    RaiseRejection(Format('Invalid argument: %s (%s)',
      [AArgument, NOT_KEPT_REASON]), prRejectionsAreUsageErrors in ARules);
  APositionals.Add(AArgument);
end;

function ParseArguments(const AArguments: array of string;
  const AOptions: TOptionArray; const ARules: TParseRules): TStringList;
var
  I, VerbatimFrom: Integer;
  Reading: TArgumentReading;
begin
  Result := TParsedPositionals.Create;
  try
    I := 0;
    VerbatimFrom := Length(AArguments);
    while I < VerbatimFrom do
    begin
      Reading := ReadArgument(AArguments, I, AOptions, ARules);
      case Reading.Kind of
        akRejected:
          RaiseRejection(Reading.Rejection, Reading.UsageError or
            (prRejectionsAreUsageErrors in ARules));
        akOption:
          Reading.Option.ApplyExplicit(Reading.Value, Reading.HasEquals);
        akEndOfOptions:
          begin
            VerbatimFrom := I + 1;
            TParsedPositionals(Result).AfterMarker := Length(AArguments)
              - VerbatimFrom;
          end;
        akPositional:
          begin
            if prStopAtFirstPositional in ARules then
              VerbatimFrom := I
            else
              AddPositional(Result, AArguments[I], ARules);
          end;
      end;
      Inc(I, Reading.Width);
    end;
    for I := VerbatimFrom to High(AArguments) do
      AddPositional(Result, AArguments[I], ARules);
  except
    Result.Free;
    raise;
  end;
end;

{ The scan LeadingFlagGiven and FlagGiven share. It compares only the
  argument each reading starts at, so a value a valued option consumes is
  never compared. }
function ScanForFlag(const AArguments: array of string;
  const AOptions: TOptionArray; const ALongName, AShortName,
  ABareWord: string; const ALeadingOnly: Boolean;
  const ARules: TParseRules): Boolean;
var
  I: Integer;
  Reading: TArgumentReading;
begin
  I := 0;
  while I <= High(AArguments) do
  begin
    Reading := ReadArgument(AArguments, I, AOptions, ARules);
    if (Reading.Kind = akEndOfOptions) or
       (ALeadingOnly and (Reading.Kind = akPositional)) then
      Exit(False);
    if ((ALongName <> '') and
        (AArguments[I] = LONG_FLAG_PREFIX + ALongName)) or
       ((AShortName <> '') and
        (AArguments[I] = SHORT_FLAG_CHAR + AShortName)) or
       ((ABareWord <> '') and SameText(AArguments[I], ABareWord)) then
      Exit(True);
    Inc(I, Reading.Width);
  end;
  Result := False;
end;

function LeadingFlagGiven(const AArguments: array of string;
  const AOptions: TOptionArray; const ALongName, AShortName: string;
  const AStrictSingleDash: Boolean = False): Boolean;
begin
  Result := LeadingFlagGiven(AArguments, AOptions, ALongName, AShortName,
    RulesOf(False, AStrictSingleDash));
end;

function LeadingFlagGiven(const AArguments: array of string;
  const AOptions: TOptionArray; const ALongName, AShortName: string;
  const ARules: TParseRules): Boolean;
begin
  Result := ScanForFlag(AArguments, AOptions, ALongName, AShortName, '',
    True, ARules);
end;

function FlagGiven(const AArguments: array of string;
  const AOptions: TOptionArray; const ALongName, AShortName: string;
  const ABareWord: string = ''): Boolean;
begin
  Result := FlagGiven(AArguments, AOptions, ALongName, AShortName,
    ABareWord, []);
end;

function FlagGiven(const AArguments: array of string;
  const AOptions: TOptionArray;
  const ALongName, AShortName, ABareWord: string;
  const ARules: TParseRules): Boolean;
begin
  Result := ScanForFlag(AArguments, AOptions, ALongName, AShortName,
    ABareWord, False, ARules);
end;

function EndOfOptionsIndex(const AArguments: array of string;
  const AOptions: TOptionArray): Integer;
begin
  Result := EndOfOptionsIndex(AArguments, AOptions, []);
end;

function EndOfOptionsIndex(const AArguments: array of string;
  const AOptions: TOptionArray; const ARules: TParseRules): Integer;
var
  Reading: TArgumentReading;
begin
  Result := 0;
  while Result <= High(AArguments) do
  begin
    Reading := ReadArgument(AArguments, Result, AOptions, ARules);
    if Reading.Kind = akEndOfOptions then
      Exit;
    Inc(Result, Reading.Width);
  end;
end;

{$IFDEF MSWINDOWS}
function SplitCommandLine(
  const ACommandLine: UnicodeString): TWindowsArguments;
var
  Arguments, Argument: PWideCharPointer;
  Count, I: Integer;
begin
  Result := nil;
  Arguments := CommandLineToArgvW(PWideChar(ACommandLine), @Count);
  if Arguments = nil then
    RaiseLastOSError;
  try
    SetLength(Result, Count);
    Argument := Arguments;
    for I := 0 to High(Result) do
    begin
      Result[I] := UnicodeString(Argument^);
      Inc(Argument);
    end;
  finally
    LocalFree(HLOCAL(Arguments));
  end;
end;

{ AArgument in the program's string type. }
function ArgumentText(const AArgument: UnicodeString): string;
{$IFDEF CLI_UNICODE_STRINGS}
begin
  Result := AArgument;
end;
{$ELSE}
var
  Bytes: RawByteString;
begin
  Result := string(AArgument);
  if UnicodeString(Result) = AArgument then
    Exit;
  Bytes := UTF8Encode(AArgument);
  { Assigned from a RawByteString, the text keeps its code page. }
  if UTF8Decode(Bytes) = AArgument then
    Result := Bytes;
end;
{$ENDIF}

function GetCommandLineArguments(
  const AStartArg: Integer = 1): TCommandLineArguments;
var
  Arguments: TWindowsArguments;
  I: Integer;
begin
  Result := nil;
  Arguments := SplitCommandLine(GetCommandLineW);
  if AStartArg > High(Arguments) then
    Exit;
  SetLength(Result, Length(Arguments) - AStartArg);
  for I := AStartArg to High(Arguments) do
    { ParamStr(0) is the program's full path. }
    if I < 1 then
      Result[I - AStartArg] := ParamStr(I)
    else
      Result[I - AStartArg] := ArgumentText(Arguments[I]);
end;
{$ELSE}
function GetCommandLineArguments(
  const AStartArg: Integer = 1): TCommandLineArguments;
var
  I: Integer;
begin
  Result := nil;
  if AStartArg > ParamCount then
    Exit;
  SetLength(Result, ParamCount - AStartArg + 1);
  for I := AStartArg to ParamCount do
    Result[I - AStartArg] := ParamStr(I);
end;
{$ENDIF}

function ParseCommandLine(const AOptions: TOptionArray;
  AStartArg: Integer = 1;
  const AStrictSingleDash: Boolean = False): TStringList;
begin
  Result := ParseCommandLine(AOptions, RulesOf(False, AStrictSingleDash),
    AStartArg);
end;

function ParseCommandLine(const AOptions: TOptionArray;
  const ARules: TParseRules; const AStartArg: Integer = 1): TStringList;
begin
  Result := ParseArguments(GetCommandLineArguments(AStartArg), AOptions,
    ARules);
end;

end.
