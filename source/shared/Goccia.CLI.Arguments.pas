unit Goccia.CLI.Arguments;

{ The command line of a TGocciaCLIApplication, read by lwpt's cli package
  under one set of rules. On Linux and macOS the arguments are bytes in the
  locale's code page, while a file name is UTF-8 in every locale (ADR 0340),
  so a value is decoded by what its option says it is. }

{$I Goccia.inc}

interface

uses
  Classes,

  CLI.Options,
  CLI.Parser;

const
  PARSE_RULES = [prFlagsTakeNoValue, prSeparateValueUnlessOption,
    prAttachedShortValueAfterEquals, prRejectionsAreUsageErrors];

type
  TCommandLineArguments = CLI.Parser.TCommandLineArguments;

{ The package's ParseArguments under PARSE_RULES }
function ParseArguments(const AArguments: array of string;
  const AOptions: TOptionArray): TStringList; overload;

{ The same line from the bytes of its arguments, as the system gave them. The
  value of an option that names a host path (NamesHostPath), the name in a
  ModuleNameBeforeEquals value and, with APositionalPaths, each positional are
  read as UTF-8, and everything else as text in the locale's code page.
  Raises TCLIUsageError for a path whose bytes are not UTF-8, once the whole
  line is read and only when it does not ask for help. }
function ParseArgumentBytes(const AArguments: array of RawByteString;
  const AOptions: TOptionArray;
  const APositionalPaths: Boolean): TStringList;

{ The process's own arguments as text }
function GetCommandLineArguments: TCommandLineArguments;

{ The process's own arguments, parsed from their bytes where the system gives
  bytes }
function ParseCommandLine(const AOptions: TOptionArray;
  const APositionalPaths: Boolean): TStringList;

implementation

uses
  SysUtils
  {$IFDEF MSWINDOWS},
  Windows{$ENDIF},

  Goccia.CLI.OptionTraits,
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
  NAME_VALUE_SEPARATOR = '=';
  HELP_OPTION = 'help';

type
  { What one line's bytes decode to, and the first refusal among them }
  TArgumentDecoder = class
  public
    Refusal: string;
    { Whether an option has a decoded value in hand: an error raised then is
      text already, unlike the package's own errors }
    Applying: Boolean;
    { AByteText's bytes as a host path. False when they are not UTF-8, which
      keeps the refusal; AOption names the option, and is empty for a
      positional. }
    function TryHostPath(const AByteText, AOption: string;
      out AValue: string): Boolean;
    function TryValue(const AOption: TOptionBase; const AByteText: string;
      out AValue: string): Boolean;
  end;

  { Stand in for an option of the program while the package reads a line whose
    characters are the arguments' bytes: each has its option's spelling, and
    hands it the decoded value. A flag has a class of its own, since the
    package tells flags from valued options by class. }
  TDecodedOption = class(TOptionBase)
  private
    FOption: TOptionBase;
    FDecoder: TArgumentDecoder;
  public
    constructor Create(const AOption: TOptionBase;
      const ADecoder: TArgumentDecoder);
    procedure Apply(const AValue: string); override;
    procedure ApplyExplicit(const AValue: string;
      const AHasEquals: Boolean); override;
    function ConsumesSeparateValue: Boolean; override;
    function FormatForHelp: string; override;
  end;

  TDecodedFlag = class(TFlagOption)
  private
    FOption: TOptionBase;
  public
    constructor Create(const AOption: TOptionBase);
    procedure ApplyExplicit(const AValue: string;
      const AHasEquals: Boolean); override;
  end;

{ One character U+0000 to U+00FF for each byte. Option names, dashes and `=`
  are ASCII, so the package reads the line as it would read its text. }
function ByteText(const ABytes: RawByteString): string;
var
  I: Integer;
begin
  SetLength(Result, Length(ABytes));
  for I := 1 to Length(ABytes) do
    Result[I] := Char(Ord(ABytes[I]));
end;

function BytesOf(const AByteText: string): RawByteString;
var
  I: Integer;
begin
  SetLength(Result, Length(AByteText));
  for I := 1 to Length(AByteText) do
    Result[I] := AnsiChar(Ord(AByteText[I]));
end;

function DecodedText(const AByteText: string): string;
begin
  Result := TextFromLocaleBytes(BytesOf(AByteText));
end;

{ TArgumentDecoder }

function TArgumentDecoder.TryHostPath(const AByteText, AOption: string;
  out AValue: string): Boolean;
begin
  Result := HostPathFromBytes(BytesOf(AByteText), AValue);
  if (not Result) and (Refusal = '') then
    Refusal := HostPathNotUTF8Message(AOption, BytesOf(AByteText));
end;

function TArgumentDecoder.TryValue(const AOption: TOptionBase;
  const AByteText: string; out AValue: string): Boolean;
var
  Name: string;
  NameLength: Integer;
begin
  Name := '--' + AOption.LongName;
  if AOption.NamesHostPath then
    Exit(TryHostPath(AByteText, Name, AValue));
  if not AOption.ModuleNameBeforeEquals then
  begin
    AValue := DecodedText(AByteText);
    Exit(True);
  end;
  NameLength := Pos(NAME_VALUE_SEPARATOR, AByteText) - 1;
  if NameLength < 0 then
    NameLength := Length(AByteText);
  Result := TryHostPath(Copy(AByteText, 1, NameLength), Name, AValue);
  if Result then
    AValue := AValue + DecodedText(Copy(AByteText, NameLength + 1, MaxInt));
end;

{ TDecodedOption }

constructor TDecodedOption.Create(const AOption: TOptionBase;
  const ADecoder: TArgumentDecoder);
begin
  inherited Create(AOption.LongName, '');
  ShortName := AOption.ShortName;
  AllowAttachedShortValue := AOption.AllowAttachedShortValue;
  FOption := AOption;
  FDecoder := ADecoder;
end;

procedure TDecodedOption.Apply(const AValue: string);
begin
  ApplyExplicit(AValue, False);
end;

procedure TDecodedOption.ApplyExplicit(const AValue: string;
  const AHasEquals: Boolean);
var
  Value: string;
begin
  if not FDecoder.TryValue(FOption, AValue, Value) then
    Exit;
  FDecoder.Applying := True;
  FOption.ApplyExplicit(Value, AHasEquals);
  FDecoder.Applying := False;
end;

function TDecodedOption.ConsumesSeparateValue: Boolean;
begin
  Result := FOption.ConsumesSeparateValue;
end;

function TDecodedOption.FormatForHelp: string;
begin
  Result := FOption.FormatForHelp;
end;

{ TDecodedFlag }

constructor TDecodedFlag.Create(const AOption: TOptionBase);
begin
  inherited Create(AOption.LongName, '');
  ShortName := AOption.ShortName;
  FOption := AOption;
end;

procedure TDecodedFlag.ApplyExplicit(const AValue: string;
  const AHasEquals: Boolean);
begin
  FOption.ApplyExplicit(AValue, AHasEquals);
end;

{ Whether the line asked for help (an option named `help` is present), which
  answers before a refused path argument }
function HelpRequested(const AOptions: TOptionArray): Boolean;
var
  I: Integer;
begin
  for I := 0 to High(AOptions) do
    if AOptions[I].LongName = HELP_OPTION then
      Exit(AOptions[I].Present);
  Result := False;
end;

function ParseArguments(const AArguments: array of string;
  const AOptions: TOptionArray): TStringList;
begin
  Result := CLI.Parser.ParseArguments(AArguments, AOptions, PARSE_RULES);
end;

function ParseArgumentBytes(const AArguments: array of RawByteString;
  const AOptions: TOptionArray;
  const APositionalPaths: Boolean): TStringList;
var
  Decoder: TArgumentDecoder;
  Stands: TOptionList;
  Texts: TCommandLineArguments;
  Positionals: TStringList;
  Text: string;
  I: Integer;
begin
  Positionals := nil;
  Result := TStringList.Create;
  Decoder := TArgumentDecoder.Create;
  Stands := TOptionList.Create;
  try
    try
      for I := 0 to High(AOptions) do
        if AOptions[I] is TFlagOption then
          Stands.Add(TDecodedFlag.Create(AOptions[I]))
        else
          Stands.Add(TDecodedOption.Create(AOptions[I], Decoder));
      Texts := nil;
      SetLength(Texts, Length(AArguments));
      for I := 0 to High(Texts) do
        Texts[I] := ByteText(AArguments[I]);
      try
        Positionals := ParseArguments(Texts, Stands.Options);
      except
        on E: TParseError do
        begin
          if not Decoder.Applying then
            E.Message := DecodedText(string(E.Message));
          raise;
        end;
      end;
      for I := 0 to Positionals.Count - 1 do
        if not APositionalPaths then
          Result.Add(DecodedText(Positionals[I]))
        else if Decoder.TryHostPath(Positionals[I], '', Text) then
          Result.Add(Text);
      if (Decoder.Refusal <> '') and not HelpRequested(AOptions) then
        raise TCLIUsageError.Create(Decoder.Refusal);
    except
      Result.Free;
      raise;
    end;
  finally
    Positionals.Free;
    Stands.Free;
    Decoder.Free;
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

function ParseCommandLine(const AOptions: TOptionArray;
  const APositionalPaths: Boolean): TStringList;
{$IFDEF UNIX}
var
  Arguments: array of RawByteString;
  I: Integer;
begin
  Arguments := nil;
  SetLength(Arguments, ParamCount);
  for I := 0 to High(Arguments) do
    Arguments[I] := ParamBytes(I + 1);
  Result := ParseArgumentBytes(Arguments, AOptions, APositionalPaths);
end;
{$ELSE}
begin
  { the arguments arrive as text (UTF-16 on Windows, UTF-8 on WASI), which
    a file call takes as it is }
  Result := ParseArguments(GetCommandLineArguments, AOptions);
end;
{$ENDIF}

end.
