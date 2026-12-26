unit CLI.Parser;

{$I Goccia.inc}

interface

uses
  Classes,

  CLI.Options;

type
  TCommandLineArguments = array of string;
  TCommandLineArgumentBytes = array of RawByteString;

{ Parses command-line arguments against the given option definitions.
  Returns a TStringList of positional (non-option) arguments; the caller
  owns the returned list.  Raises TParseError for unknown options. }
function ParseArguments(const AArgs: array of string;
  const AOptions: TOptionArray): TStringList; overload;
{ As above, with ABytes the bytes each of AArgs was decoded from (or none, to
  read every argument as its text). The value of an option that
  NamesHostPath, and each positional argument when APositionalPaths, is the
  text whose UTF-8 bytes are those of its argument, in every locale: a file
  name is UTF-8 whatever the locale (ADR 0340), and the locale's code page
  would read those bytes as other characters, or as U+FFFD. So is the name
  before the first '=' of an option that ModuleNameBeforeEquals; the rest of
  that value stays text. Bytes that are not UTF-8 are a TCLIUsageError: no
  text names that file. }
function ParseArguments(const AArgs: array of string;
  const ABytes: array of RawByteString; const AOptions: TOptionArray;
  const APositionalPaths: Boolean): TStringList; overload;
function GetCommandLineArguments: TCommandLineArguments;
{ The bytes of each command-line argument as the system gave them on Linux
  and macOS, in the order GetCommandLineArguments decodes them; none on
  Windows and WASI, whose arguments arrive as the text a file call takes. }
function GetCommandLineArgumentBytes: TCommandLineArgumentBytes;
{ ParseArguments on this program's command line; APositionalPaths says
  whether its positional arguments are paths. }
function ParseCommandLine(const AOptions: TOptionArray;
  const APositionalPaths: Boolean = False): TStringList;

implementation

uses
  SysUtils
  {$IFDEF MSWINDOWS},
  Windows{$ENDIF},

  Goccia.FileUtils,
  Goccia.ProcessEncoding;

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

procedure SplitFlag(const AArg: string; out AName, AValue: string);
var
  EqualPos: Integer;
  Body: string;
begin
  Body := Copy(AArg, Length(LONG_FLAG_PREFIX) + 1, MaxInt);
  EqualPos := Pos(FLAG_VALUE_SEPARATOR, Body);
  if EqualPos > 0 then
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

function FindOptionShort(const AOptions: TOptionArray;
  const AShortName: Char): TOptionBase;
var
  I: Integer;
begin
  for I := 0 to High(AOptions) do
    if (AOptions[I].ShortName <> '') and (AOptions[I].ShortName[1] = AShortName) then
      Exit(AOptions[I]);
  Result := nil;
end;

function LooksLikeOptionToken(const AArg: string): Boolean;
begin
  if Copy(AArg, 1, Length(LONG_FLAG_PREFIX)) = LONG_FLAG_PREFIX then
    Exit(True);

  Result := (Length(AArg) = 2) and
    (AArg[1] = SHORT_FLAG_CHAR) and
    not (AArg[2] in ['0'..'9']);
end;

{ Whether AArg is a short option that takes a value, spelled with the value
  attached (`-j2`, `-j=2`). A flag's short name never matches, so `-P=1`
  stays the usage error ParseArguments reports for it. }
function IsAttachedShortOptionValue(const AArg: string;
  const AOptions: TOptionArray; out AOption: TOptionBase): Boolean;
begin
  AOption := nil;
  if (Length(AArg) <= 2) or (AArg[1] <> SHORT_FLAG_CHAR) or
     (AArg[2] = SHORT_FLAG_CHAR) then
    Exit(False);
  AOption := FindOptionShort(AOptions, AArg[2]);
  Result := Assigned(AOption) and AOption.ConsumesSeparateValue;
  if not Result then
    AOption := nil;
end;

{ Whether the option at AIndex has no separate value to take: it is the last
  argument, or the next one is an option of its own (`--name`, `-x`, `-j2`). }
function MissingSeparateValue(const AArgs: array of string;
  const AIndex: Integer; const AOptions: TOptionArray): Boolean;
var
  AttachedOption: TOptionBase;
begin
  Result := (AIndex >= High(AArgs)) or
    LooksLikeOptionToken(AArgs[AIndex + 1]) or
    IsAttachedShortOptionValue(AArgs[AIndex + 1], AOptions, AttachedOption);
end;

{ ABytes after the first '=' of an argument `--<name>=<value>`, and none
  for `--<name>` alone }
function BytesAfterEquals(const ABytes: RawByteString): RawByteString;
var
  Body: RawByteString;
  Separator: Integer;
begin
  Body := Copy(ABytes, Length(LONG_FLAG_PREFIX) + 1, MaxInt);
  Separator := Pos(FLAG_VALUE_SEPARATOR, Body);
  if Separator = 0 then
    Exit('');
  Result := Copy(Body, Separator + 1, MaxInt);
end;

{ AText in AValue, or, when ABytes are the argument's bytes for a host path,
  the text of those bytes as UTF-8; when they are those of a value
  `<name>=<text>` whose name is a module name (AIsModuleName), the name read
  so and the rest of AText after it. False when those bytes are not UTF-8:
  the first such argument's refusal, AOption naming its option (empty for a
  positional), is kept in ARefusal and raised once the whole command line is
  read, so --help still answers. }
function TryArgumentValue(const AText: string; const ABytes: RawByteString;
  const AIsHostPath, AIsModuleName: Boolean; const AOption: string;
  out AValue: string; var ARefusal: string): Boolean;
var
  NameBytes: RawByteString;
  Name: string;
  Separator: Integer;
begin
  AValue := AText;
  if AIsHostPath then
  begin
    Result := HostPathFromBytes(ABytes, AValue);
    if (not Result) and (ARefusal = '') then
      ARefusal := HostPathNotUTF8Message(AOption, ABytes);
    Exit;
  end;
  if not AIsModuleName then
    Exit(True);
  { '=' is the byte 3D in UTF-8 and in every single-byte code page a locale
    gives, and no byte before it decodes to '=', so the first '=' of the
    bytes and of AText end the same name }
  Separator := Pos(FLAG_VALUE_SEPARATOR, ABytes);
  if Separator = 0 then
    NameBytes := ABytes
  else
    NameBytes := Copy(ABytes, 1, Separator - 1);
  Result := HostPathFromBytes(NameBytes, Name);
  if not Result then
  begin
    if ARefusal = '' then
      ARefusal := HostPathNotUTF8Message(AOption, NameBytes);
    Exit;
  end;
  Separator := Pos(FLAG_VALUE_SEPARATOR, AText);
  if Separator = 0 then
    AValue := Name
  else
    AValue := Name + Copy(AText, Separator, MaxInt);
end;

{ Whether the command line asked for help (an option named `help` is
  present), which answers before a refused path argument }
function HelpRequested(const AOptions: TOptionArray): Boolean;
var
  Option: TOptionBase;
begin
  Option := FindOption(AOptions, 'help');
  Result := Assigned(Option) and Option.Present;
end;

function ParseArguments(const AArgs: array of string;
  const AOptions: TOptionArray): TStringList;
begin
  Result := ParseArguments(AArgs, [], AOptions, False);
end;

function ParseArguments(const AArgs: array of string;
  const ABytes: array of RawByteString; const AOptions: TOptionArray;
  const APositionalPaths: Boolean): TStringList;
var
  I: Integer;
  Arg, Name, Value, Decoded, Refusal: string;
  Option: TOptionBase;
  HasEquals, HasBytes: Boolean;
  ValueBytes: RawByteString;
begin
  HasBytes := Length(ABytes) = Length(AArgs);
  Refusal := '';
  ValueBytes := '';
  Result := TStringList.Create;
  try
    I := 0;
    while I <= High(AArgs) do
    begin
      Arg := AArgs[I];

      if Copy(Arg, 1, Length(LONG_FLAG_PREFIX)) = LONG_FLAG_PREFIX then
      begin
        HasEquals := Pos(FLAG_VALUE_SEPARATOR,
          Copy(Arg, Length(LONG_FLAG_PREFIX) + 1, MaxInt)) > 0;
        SplitFlag(Arg, Name, Value);
        Option := FindOption(AOptions, Name);
        if Option = nil then
          raise TParseError.CreateFmt('Unknown option: --%s', [Name]);
        if HasBytes then
          ValueBytes := BytesAfterEquals(ABytes[I]);

        if (Value = '') and (not HasEquals) and
           Option.ConsumesSeparateValue then
        begin
          if MissingSeparateValue(AArgs, I, AOptions) then
            raise TParseError.CreateFmt(
              '--%s requires a value', [Name]);
          Inc(I);
          Value := AArgs[I];
          if HasBytes then
            ValueBytes := ABytes[I];
        end;

        if TryArgumentValue(Value, ValueBytes, HasBytes and
           Option.NamesHostPath, HasBytes and Option.ModuleNameBeforeEquals,
           '--' + Name, Decoded, Refusal) then
          Option.ApplyExplicit(Decoded, HasEquals);
      end
      else if (Length(Arg) > 2) and (Arg[1] = SHORT_FLAG_CHAR) and
              (Arg[3] = FLAG_VALUE_SEPARATOR) and
              (FindOptionShort(AOptions, Arg[2]) is TFlagOption) then
        { `-P=1`: a short flag given a value, the same mistake as
          `--flag=value`, rather than an input path. }
        raise TCLIUsageError.CreateFmt(
          '-%s does not take a value; got "%s". Omit the flag to leave it off',
          [Arg[2], Copy(Arg, 4, MaxInt)])
      else if (Length(Arg) = 2) and
              (Arg[1] = SHORT_FLAG_CHAR) and
              (Arg[2] <> SHORT_FLAG_CHAR) then
      begin
        Option := FindOptionShort(AOptions, Arg[2]);
        if Option = nil then
          raise TParseError.CreateFmt('Unknown option: %s', [Arg]);
        if Option.ConsumesSeparateValue then
        begin
          { `-j 2`: a valued short option takes the next argument, as its
            long form does. }
          if MissingSeparateValue(AArgs, I, AOptions) then
            raise TParseError.CreateFmt('%s requires a value', [Arg]);
          Inc(I);
          if HasBytes then
            ValueBytes := ABytes[I];
          if TryArgumentValue(AArgs[I], ValueBytes, HasBytes and
             Option.NamesHostPath, HasBytes and
             Option.ModuleNameBeforeEquals, Arg, Decoded, Refusal) then
            Option.ApplyExplicit(Decoded, False);
        end
        else
          Option.Apply('');
      end
      else if IsAttachedShortOptionValue(Arg, AOptions, Option) then
      begin
        { `-j2` or `-j=2`: a valued short option with its value attached. }
        Value := Copy(Arg, 3, MaxInt);
        if Value[1] = FLAG_VALUE_SEPARATOR then
          Delete(Value, 1, 1);
        if HasBytes then
        begin
          ValueBytes := Copy(ABytes[I], 3, MaxInt);
          if ValueBytes[1] = FLAG_VALUE_SEPARATOR then
            Delete(ValueBytes, 1, 1);
        end;
        if TryArgumentValue(Value, ValueBytes, HasBytes and
           Option.NamesHostPath, HasBytes and Option.ModuleNameBeforeEquals,
           Copy(Arg, 1, 2), Decoded, Refusal) then
          Option.ApplyExplicit(Decoded, False);
      end
      else if HasBytes and APositionalPaths then
      begin
        if TryArgumentValue(Arg, ABytes[I], True, False, '', Decoded,
           Refusal) then
          Result.Add(Decoded);
      end
      else
        Result.Add(Arg);

      Inc(I);
    end;
    if (Refusal <> '') and not HelpRequested(AOptions) then
      raise TCLIUsageError.Create(Refusal);
  except
    Result.Free;
    raise;
  end;
end;

function GetCommandLineArguments: TCommandLineArguments;
{$IFDEF MSWINDOWS}
var
  ArgumentCount, I: Integer;
  ArgumentList, ArgumentPointer: PWideCharPointer;
begin
  ArgumentList := CommandLineToArgvW(GetCommandLineW, @ArgumentCount);
  if not Assigned(ArgumentList) then
    RaiseLastOSError;
  try
    if ArgumentCount <= 1 then
      Exit;

    SetLength(Result, ArgumentCount - 1);
    ArgumentPointer := ArgumentList;
    Inc(ArgumentPointer);
    for I := 0 to High(Result) do
    begin
      Result[I] := string(string(ArgumentPointer^));
      Inc(ArgumentPointer);
    end;
  finally
    LocalFree(HLOCAL(ArgumentList));
  end;
end;
{$ELSE}
var
  I: Integer;
begin
  { the arguments are bytes in the locale's code page }
  SetLength(Result, ParamCount);
  for I := 0 to High(Result) do
    Result[I] := TextFromLocaleBytes(RawByteString(argv[I + 1]));
end;
{$ENDIF}

function GetCommandLineArgumentBytes: TCommandLineArgumentBytes;
{$IFDEF UNIX}
var
  I: Integer;
begin
  SetLength(Result, ParamCount);
  for I := 0 to High(Result) do
    Result[I] := ParamBytes(I + 1);
end;
{$ELSE}
begin
  { the arguments arrive as text (UTF-16 on Windows, UTF-8 on WASI), which
    a file call takes as it is }
  Result := nil;
end;
{$ENDIF}

function ParseCommandLine(const AOptions: TOptionArray;
  const APositionalPaths: Boolean): TStringList;
begin
  Result := ParseArguments(GetCommandLineArguments,
    GetCommandLineArgumentBytes, AOptions, APositionalPaths);
end;

end.
