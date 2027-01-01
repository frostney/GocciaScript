program Goccia.ProcessEncoding.Test;

{$I Goccia.inc}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Classes,
  Process,
  SysUtils,
  {$IFDEF MSWINDOWS}
  Windows,
  {$ENDIF}

  Goccia.ChildProcess,
  Goccia.ProcessEncoding,
  TestingPascalLibrary;

type
  TProcessEncodingTests = class(TTestSuite)
  public
    procedure SetupTests; override;
    procedure TestTextIsUTF8WhateverTheLocale;
    {$IFDEF UNIX}
    procedure TestAProgramUnderCHoldsTextAsUTF8;
    procedure TestParamBytesAreTheArgumentsOwn;
    procedure TestASingleByteCodePageWritesALoneSurrogateAsAQuestionMark;
    {$ENDIF}
    {$IFDEF MSWINDOWS}
    procedure TestArgumentsAreTheOnesWindowsGives;
    {$ENDIF}
    procedure TestLocaleBytesAreReadInTheLocalesCodePage;
  end;

const
  CP_LATIN1 = 28591;
  CP_LATIN9 = 28605;
  // Run as `Goccia.ProcessEncoding.Test CODE_PAGE_SWITCH`, the program prints its
  // system, file-system, RTL file-system and locale code pages and the bytes
  // of a Format result, and exits.
  CODE_PAGE_SWITCH = '--report-code-page';
  // Run as `Goccia.ProcessEncoding.Test PARAM_BYTES_SWITCH <argument>`, the program
  // prints ParamBytes(2), the argument's bytes, and exits.
  PARAM_BYTES_SWITCH = '--report-param-bytes';
  // Run as `Goccia.ProcessEncoding.Test ARGUMENTS_SWITCH <argument>...`, the program
  // prints the arguments after the switch, `|` after each, and exits.
  ARGUMENTS_SWITCH = '--report-arguments';

{ 'd', U+00E9 and U+4E2D, made at run time: a constant expression would be
  converted by the compiler, not by the process's string manager }
function MixedText: string;
begin
  Result := 'd';
  Result := Result + Char($00E9) + Char($4E2D);
end;

{ ABytes as lower-case hexadecimal pairs separated by spaces }
function HexBytes(const ABytes: RawByteString): string;
var
  I: Integer;
begin
  Result := '';
  for I := 1 to Length(ABytes) do
  begin
    if I > 1 then
      Result := Result + ' ';
    Result := Result + LowerCase(IntToHex(Ord(ABytes[I]), 2));
  end;
end;

{ What CODE_PAGE_SWITCH prints, in ASCII so the console writes it whole }
procedure ReportCodePage;
var
  Text: AnsiString;
begin
  Text := Format('%s', [MixedText]);
  WriteLn(IntToStr(DefaultSystemCodePage), ' ',
    IntToStr(DefaultFileSystemCodePage), ' ',
    IntToStr(DefaultRTLFileSystemCodePage), ' ', IntToStr(LocaleCodePage), ' ',
    HexBytes(RawByteString(Text)));
end;

{ ABytes as a byte string: a character literal here is UTF-16 text }
function Bytes(const ABytes: array of Byte): RawByteString;
var
  I: Integer;
begin
  SetLength(Result, Length(ABytes));
  for I := 0 to High(ABytes) do
    Result[I + 1] := AnsiChar(ABytes[I]);
end;

procedure TProcessEncodingTests.SetupTests;
begin
  Test('An AnsiString made from text holds UTF-8 while a test simulates ASCII',
    TestTextIsUTF8WhateverTheLocale);
  {$IFDEF UNIX}
  Test('A program started under LC_ALL=C or a Latin-1 locale holds text and file names as UTF-8',
    TestAProgramUnderCHoldsTextAsUTF8);
  Test('ParamBytes gives an argument''s bytes as the system gave them, UTF-8 or not',
    TestParamBytesAreTheArgumentsOwn);
  Test('ASCII, ISO-8859-1 and ISO-8859-15 write a lone surrogate as ?, as they write U+FFFD',
    TestASingleByteCodePageWritesALoneSurrogateAsAQuestionMark);
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  Test('The arguments are split as CommandLineToArgvW splits them, and keep an unpaired surrogate',
    TestArgumentsAreTheOnesWindowsGives);
  {$ENDIF}
  Test('TextFromLocaleBytes reads bytes in the locale''s code page',
    TestLocaleBytesAreReadInTheLocalesCodePage);
end;

{ ADR 0280: Format and other AnsiString routes keep every character; only a
  lone surrogate, which UTF-8 cannot hold, becomes U+FFFD }
procedure TProcessEncodingTests.TestTextIsUTF8WhateverTheLocale;
var
  Saved: TSystemCodePage;
  Text: AnsiString;
  Wide, Lone: string;
begin
  { built at run time: a constant expression would be converted by the
    compiler, not by the process's string manager }
  Wide := MixedText;
  Lone := 'd';
  Lone := Lone + Char($D800) + 'x';
  Saved := LocaleCodePage;
  SetLocaleCodePage(CP_ASCII);
  try
    Expect<Integer>(DefaultSystemCodePage).ToBe(CP_UTF8);
    Text := Wide;
    Expect<string>(string(Text)).ToBe('d' + Char($00E9) + Char($4E2D));
    Expect<string>(Format('%s!', [Wide])).ToBe(
      'd' + Char($00E9) + Char($4E2D) + '!');
    Text := Lone;
    Expect<string>(string(Text)).ToBe('d' + Char($FFFD) + 'x');
  finally
    SetLocaleCodePage(Saved);
  end;
end;

{$IFDEF UNIX}
{ What AExecutable, started with AParameters under ALocale (an LC_ALL value),
  writes to standard output, or `exit <status>` when it fails }
function ChildReport(const AExecutable: string;
  const AParameters: array of string; const ALocale: string): string;
var
  Child: TChildProcess;
  Buffer: array[0..255] of Byte;
  Count: LongInt;
  Output: RawByteString;
  I: Integer;
begin
  Output := '';
  Child := TChildProcess.Create(nil);
  try
    Child.Executable := AExecutable;
    for I := 0 to High(AParameters) do
      Child.Parameters.Add(AParameters[I]);
    Child.Environment.Add('LC_ALL=' + ALocale);
    Child.Options := [poUsePipes];
    Child.Execute;
    Child.CloseInput;
    repeat
      Count := Child.Output.Read(Buffer, SizeOf(Buffer));
      if Count > 0 then
      begin
        SetLength(Output, Length(Output) + Count);
        Move(Buffer[0], Output[Length(Output) - Count + 1], Count);
      end;
    until Count <= 0;
    Child.WaitOnExit;
    if Child.ExitStatus <> 0 then
      Output := 'exit ' + IntToStr(Child.ExitStatus);
  finally
    Child.Free;
  end;
  Result := Trim(string(Output));
end;

{ What this program, started again under ALocale, reports through
  CODE_PAGE_SWITCH }
function ReportUnderLocale(const ALocale: string): string;
begin
  Result := ChildReport(LocaleParamStr(0), [CODE_PAGE_SWITCH], ALocale);
end;

{ The child is this program again, under LC_ALL=C and then a Latin-1 locale,
  so its code pages come from that locale as a shipped program's do: an ASCII
  locale used to make the system code page ASCII, and the Format result
  '64 3f 3f' (ADR 0280), and the file-system code pages the locale's (ADR
  0340). Only the locale's code page, the console's, follows the locale. }
procedure TProcessEncodingTests.TestAProgramUnderCHoldsTextAsUTF8;
begin
  Expect<string>(ReportUnderLocale('C')).ToBe(
    '65001 65001 65001 20127 64 c3 a9 e4 b8 ad');
  Expect<string>(ReportUnderLocale('de_DE.ISO-8859-1')).ToBe(
    '65001 65001 65001 28591 64 c3 a9 e4 b8 ad');
end;

{ ParamStr decodes an argument as UTF-8, so the byte E9 would come back as
  U+FFFD, whose UTF-8 is EF BF BD, and a path argument that is not UTF-8
  would pass for one that is. The shell gives this program again the bytes
  64 E9, then 64 C3 A9, under a Latin-1 locale and under C. }
procedure TProcessEncodingTests.TestParamBytesAreTheArgumentsOwn;
const
  SCRIPT = 'exec "$0" ' + PARAM_BYTES_SWITCH + ' "$(printf ''d\351'')" ' +
    '"$(printf ''d\303\251'')"';
begin
  Expect<string>(ChildReport('/bin/sh', ['-c', SCRIPT, LocaleParamStr(0)],
    'de_DE.ISO-8859-1')).ToBe('64 e9|64 c3 a9');
  Expect<string>(ChildReport('/bin/sh', ['-c', SCRIPT, LocaleParamStr(0)],
    'C')).ToBe('64 e9|64 c3 a9');
end;

{ The bytes `Write` sends for AText to an output in ACodePage: the string
  manager's conversion, straight from UTF-16. A string passed through an
  AnsiString first has U+FFFD where a lone surrogate was. }
function WrittenBytes(const AText: string;
  const ACodePage: TSystemCodePage): string;
var
  Bytes: RawByteString;
begin
  WideStringManager.Unicode2AnsiMoveProc(PUnicodeChar(AText), Bytes, ACodePage,
    Length(AText));
  Result := HexBytes(Bytes);
end;

{ A lone surrogate keeps its place as U+FFFD does, which a single-byte code
  page writes as '?'; dropped, it would join its neighbours (#3652). A
  surrogate pair stays one character, one '?'. }
procedure TProcessEncodingTests.TestASingleByteCodePageWritesALoneSurrogateAsAQuestionMark;
const
  CODE_PAGES: array[0..2] of TSystemCodePage = (CP_ASCII, CP_LATIN1, CP_LATIN9);
var
  CodePage: TSystemCodePage;
  Lead, Trail, Pair, Differing: string;
begin
  Pair := Char($D83D) + Char($DE00);
  { made at run time, as in MixedText }
  Lead := '';
  Lead := Lead + Char($D800);
  Trail := '';
  Trail := Trail + Char($DC00);
  for CodePage in CODE_PAGES do
  begin
    Expect<string>(WrittenBytes(Char($FFFD), CodePage)).ToBe('3f');
    Expect<string>(WrittenBytes(Lead, CodePage)).ToBe('3f');
    Expect<string>(WrittenBytes('a' + Lead + 'b', CodePage)).ToBe('61 3f 62');
    Expect<string>(WrittenBytes('a' + Trail + 'b', CodePage)).ToBe('61 3f 62');
    Expect<string>(WrittenBytes(Trail + Lead, CodePage)).ToBe('3f 3f');
    Expect<string>(WrittenBytes(Lead + Pair + Trail, CodePage)).ToBe('3f 3f 3f');
    Expect<string>(WrittenBytes('a' + Pair + 'b', CodePage)).ToBe('61 3f 62');
  end;
  Expect<string>(WrittenBytes('a' + Lead + 'b', CP_UTF8)).ToBe('61 ef bf bd 62');

  { what each code page has beside ASCII, U+00A4 and the euro sign differ }
  Differing := Char($0085) + Char($00E9) + Char($00A4) + Char($20AC);
  Expect<string>(WrittenBytes(Differing, CP_ASCII)).ToBe('3f 3f 3f 3f');
  Expect<string>(WrittenBytes(Differing, CP_LATIN1)).ToBe('85 e9 a4 3f');
  Expect<string>(WrittenBytes(Differing, CP_LATIN9)).ToBe('85 e9 3f a4');
end;
{$ENDIF}

{ What ARGUMENTS_SWITCH prints: a UTF-16 code unit outside ASCII as <XXXX> }
procedure ReportArguments;
var
  I: Integer;
  Character: Char;
  Params: TLocaleParams;
begin
  Params := LocaleParams;
  if High(Params) <> LocaleParamCount then
    Write('LocaleParamCount gives ', LocaleParamCount);
  for I := 0 to High(Params) do
    if Params[I] <> LocaleParamStr(I) then
      Write('LocaleParams differs at ', I);
  for I := 2 to LocaleParamCount do
  begin
    for Character in LocaleParamStr(I) do
      if Ord(Character) < $80 then
        Write(Character)
      else
        Write('<', IntToHex(Ord(Character), 4), '>');
    Write('|');
  end;
end;

{$IFDEF MSWINDOWS}
{ What this program prints under ARGUMENTS_SWITCH when the rest of its command
  line is ATail as it stands. TChildProcess puts quotes around an argument with
  a space, and keeps it as 8-bit text. }
function ArgumentsReport(const ATail: string): string;
var
  Attributes: TSecurityAttributes;
  Startup: TStartupInfoW;
  Child: TProcessInformation;
  CommandLine: string;
  Reading, Writing: THandle;
  Buffer: array[0..1023] of AnsiChar;
  Count, Status: DWORD;
  Chunk: RawByteString;
begin
  Result := '';
  Attributes := Default(TSecurityAttributes);
  Attributes.nLength := SizeOf(Attributes);
  Attributes.bInheritHandle := True;
  if not CreatePipe(Reading, Writing, @Attributes, 0) then
    RaiseLastOSError;
  try
    try
      SetHandleInformation(Reading, HANDLE_FLAG_INHERIT, 0);
      Startup := Default(TStartupInfoW);
      Startup.cb := SizeOf(Startup);
      Startup.dwFlags := STARTF_USESTDHANDLES;
      Startup.hStdOutput := Writing;
      Startup.hStdError := Writing;
      Child := Default(TProcessInformation);
      CommandLine := '"' + LocaleParamStr(0) + '" ' + ARGUMENTS_SWITCH + ' ' + ATail;
      if not CreateProcessW(nil, PWideChar(CommandLine), nil, nil, True, 0, nil,
         nil, Startup, Child) then
        RaiseLastOSError;
    finally
      CloseHandle(Writing);
    end;
    try
      while ReadFile(Reading, Buffer, SizeOf(Buffer), Count, nil) and (Count > 0) do
      begin
        SetString(Chunk, PAnsiChar(@Buffer[0]), Count);
        Result := Result + string(Chunk);
      end;
      WaitForSingleObject(Child.hProcess, INFINITE);
      if not GetExitCodeProcess(Child.hProcess, Status) then
        RaiseLastOSError;
      if Status <> 0 then
        Result := Result + 'exit ' + IntToStr(Status);
    finally
      CloseHandle(Child.hThread);
      CloseHandle(Child.hProcess);
    end;
  finally
    CloseHandle(Reading);
  end;
end;

{ ParamStr gave `its.js --max-memory=64MiB` for the first line and `"` for an
  empty argument (#2856) }
procedure TProcessEncodingTests.TestArgumentsAreTheOnesWindowsGives;
var
  Line: string;
begin
  Expect<string>(ArgumentsReport('it''s.js --max-memory=64MiB')).ToBe(
    'it''s.js|--max-memory=64MiB|');
  Expect<string>(ArgumentsReport('"C:\O''Neil\my app\main.js" ''a b''')).ToBe(
    'C:\O''Neil\my app\main.js|''a|b''|');
  Expect<string>(ArgumentsReport('"" a.js ""')).ToBe('|a.js||');
  Expect<string>(ArgumentsReport('"say \"hi\"" "C:\my dir\\" C:\dir\ last')).ToBe(
    'say "hi"|C:\my dir\|C:\dir\|last|');
  Expect<string>(ArgumentsReport('')).ToBe('');
  { made at run time, as in MixedText }
  Line := 'a';
  Line := Line + Char($D800) + '.js ' + Char($4E2D) + Char($D83D) + Char($DE00);
  Expect<string>(ArgumentsReport(Line)).ToBe('a<D800>.js|<4E2D><D83D><DE00>|');
end;
{$ENDIF}

{ On Linux and macOS the command line and the environment are bytes in the
  locale's code page; elsewhere they reach the process as UTF-8 }
procedure TProcessEncodingTests.TestLocaleBytesAreReadInTheLocalesCodePage;
var
  Saved: TSystemCodePage;
begin
  Saved := LocaleCodePage;
  SetLocaleCodePage(CP_UTF8);
  try
    Expect<string>(TextFromLocaleBytes(Bytes([$64, $C3, $A9]))).ToBe('d' + Char($00E9));
  finally
    SetLocaleCodePage(Saved);
  end;
  {$IFDEF UNIX}
  Saved := LocaleCodePage;
  SetLocaleCodePage(CP_LATIN1);
  try
    Expect<string>(TextFromLocaleBytes(Bytes([$64, $E9]))).ToBe('d' + Char($00E9));
    Expect<string>(TextFromLocaleBytes(Bytes([$64, $C3, $A9]))).ToBe(
      'd' + Char($00C3) + Char($00A9));
  finally
    SetLocaleCodePage(Saved);
  end;
  Saved := LocaleCodePage;
  SetLocaleCodePage(CP_ASCII);
  try
    Expect<string>(TextFromLocaleBytes(Bytes([$64, $E9]))).ToBe('d' + Char($FFFD));
  finally
    SetLocaleCodePage(Saved);
  end;
  {$ENDIF}
end;

begin
  if (ParamCount >= 1) and (ParamStr(1) = CODE_PAGE_SWITCH) then
  begin
    ReportCodePage;
    Halt(0);
  end;
  if (ParamCount >= 3) and (ParamStr(1) = PARAM_BYTES_SWITCH) then
  begin
    WriteLn(HexBytes(ParamBytes(2)), '|', HexBytes(ParamBytes(3)));
    Halt(0);
  end;
  if LocaleParamStr(1) = ARGUMENTS_SWITCH then
  begin
    ReportArguments;
    Halt(0);
  end;
  TestRunnerProgram.AddSuite(TProcessEncodingTests.Create('ProcessEncoding'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
