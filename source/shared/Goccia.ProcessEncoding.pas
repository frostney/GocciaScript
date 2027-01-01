{ The process-wide string encoding.

  GocciaScript strings are UTF-16, and FPC 3.2's RTL is not Unicode: every
  AnsiString it takes or returns (Format results, exception messages,
  TStringList items, TFileStream and FindFirst file names, text written with
  WriteLn) goes through a code page. This unit sets those code pages for the
  whole process (docs/adr/0280-process-text-is-utf-8-in-every-locale.md).

  Text is UTF-8 on every platform: the system code page (CP_ACP), which
  Format, exception messages and TStringList convert through, is UTF-8
  whatever the locale, so a message keeps every character of the text it
  quotes.

  On Windows this unit also makes UTF-8 the code page of the names the RTL
  takes from and returns to the file system, and the code page of standard
  output and standard error, so Windows reads, lists and writes the same
  strings and the same bytes as the other platforms when output is redirected
  to a file or a pipe; a GUI application's standard files keep the RTL's
  settings. When a standard handle is a console, Goccia.ConsoleOutput writes its text
  to the console as UTF-16 with WriteConsoleW, so the console shows every
  character its font has, without a change to the console's code page. A unit
  that converts strings through the RTL lists this unit in its uses, so that
  it is initialized first.

  Standard output and standard error are thread variables in FPC, which the
  RTL opens again for each new thread with its defaults, so this applies to the
  main thread. The thread pool's workers capture their output for the main
  thread to write.

  On Linux and macOS this unit installs a string manager of its own that
  converts between UTF-16 and UTF-8 (or the locale's ASCII or Latin code page)
  directly, without cwstring's setlocale and iconv. File names are UTF-8 in
  every locale, so every file call of the RTL sends, and every name it reads
  back is, the UTF-8 bytes of the path's text
  (docs/adr/0340-a-file-name-is-utf-8-in-every-locale.md). The standard text
  files use the locale's code page, and the command line and environment
  variables arrive in it, so they are decoded with TextFromLocaleBytes; a path
  among them is read from its own bytes instead (Goccia.FileUtils). On WASI, whose
  runtime library has no string manager at all, it installs the same one,
  with UTF-8 as every code page and no iconv. }

unit Goccia.ProcessEncoding;

{$I Goccia.inc}

interface

type
  { The command line's arguments as text, the program's own path first }
  TLocaleParams = array of string;

{ The code page the system exchanges text in on Linux and macOS: the
  console's, the command line's and the environment's, as the locale names
  it (UTF-8, ASCII, ISO-8859-1 or ISO-8859-15). File names are UTF-8 whatever
  it is. UTF-8 on Windows and WASI. }
function LocaleCodePage: TSystemCodePage;

{ Makes ACodePage the locale's code page for this process, as if it had been
  started under such a locale; LocaleCodePage gives it back. For a test that
  simulates a locale and puts the old one back: a program takes the locale's
  code page from its environment when it starts. }
procedure SetLocaleCodePage(const ACodePage: TSystemCodePage);

{ The text of ABytes, which the system gave in the locale's code page (a
  command-line argument or an environment variable on Linux and macOS). A
  byte that code page does not define becomes U+FFFD. On Windows and WASI the
  bytes are UTF-8. }
function TextFromLocaleBytes(const ABytes: RawByteString): string;

{ AText as bytes in the locale's code page, for a child's environment (a
  character the code page lacks becomes '?'). On Windows and WASI UTF-8. }
function LocaleBytesOfText(const AText: string): RawByteString;

{ The bytes of the environment variable AName ('' when it is not set), as
  the system gave them: on Linux and macOS in the locale's code page, on
  Windows the UTF-8 of its value. }
function EnvironmentVariableBytes(const AName: string): RawByteString;

{ The bytes of the command-line argument AIndex, as the system gave them:
  on Linux and macOS in the locale's code page, on Windows the UTF-8 of the
  argument. }
function ParamBytes(const AIndex: Integer): RawByteString;

{ How many arguments follow the program's name on the command line: the last
  AIndex of LocaleParamStr and ParamBytes. On Windows the system splits the
  line (CommandLineToArgvW). ParamStr and ParamCount come from the RTL's own
  splitter, which takes an apostrophe for a quote character, a backslash
  before a quote for an ordinary character and `""` for a quote. }
function LocaleParamCount: Integer;

{ The environment variable AName's value as text ('' when it is not set): on
  Linux and macOS its bytes are in the locale's code page (TextFromLocaleBytes),
  where SysUtils.GetEnvironmentVariable would read them as UTF-8. The
  programs read a path with EnvironmentHostPath. }
function LocaleEnvironmentVariable(const AName: string): string;

{ The environment variable AName, which holds a path or a list of them
  (HOME, PATH, TMPDIR), as text ('' when it is not set): on Linux and macOS
  its bytes read as UTF-8 whatever the locale, as every file name is (ADR
  0340), a byte outside a well-formed UTF-8 sequence as U+FFFD, so a value
  that is not UTF-8 names a file that is not there. }
function EnvironmentHostPath(const AName: string): string;

{ The command-line argument AIndex as text ('' above LocaleParamCount), and for
  0 the program's own path: on Linux and macOS the argument's bytes are in the
  locale's code page (TextFromLocaleBytes), where ParamStr would read them as
  UTF-8. On Windows the argument's UTF-16 as the system gave it, an unpaired
  surrogate included. }
function LocaleParamStr(const AIndex: Integer): string;

{ LocaleParamStr(0) to LocaleParamStr(LocaleParamCount). On Windows each of the
  three splits the whole line again, so a program that takes many arguments
  reads them with this one. }
function LocaleParams: TLocaleParams;

implementation

{$IF DEFINED(MSWINDOWS)}
uses
  SysUtils,

  Windows,

  Goccia.ConsoleOutput,
  Goccia.TextEncoding;

const
  { At most as many UTF-16 code units as UTF-8 bytes: a one-byte to
    three-byte character is one code unit, a four-byte one two. }
  CONSOLE_CHUNK_BYTES = 1024;

function IsConsoleHandle(const AHandle: THandle): Boolean;
var
  Mode: DWORD;
begin
  Result := GetConsoleMode(AHandle, Mode);
end;

function WriteConsoleCharacters(const AHandle: THandle;
  const ACharacters: PWideChar; const ACount: SizeInt): Boolean;
var
  Next: PWideChar;
  Left: SizeInt;
  Written: DWORD;
begin
  Next := ACharacters;
  Left := ACount;
  while Left > 0 do
  begin
    Written := 0;
    if not WriteConsoleW(AHandle, Next, Left, Written, nil) or
      (Written = 0) then
      Exit(False);
    Inc(Next, Written);
    Dec(Left, Written);
  end;
  Result := True;
end;

{ Converts UTF-8 to UTF-16 in a buffer on the stack, so that writing to the
  console allocates no memory, like the RTL's own write function: the runtime
  error message at exit can follow a failed allocation. A malformed byte
  becomes U+FFFD. }
function WriteConsoleUTF8(const AHandle: THandle; const AText: PAnsiChar;
  const ALength: SizeInt): Boolean;
var
  Characters: array[0..CONSOLE_CHUNK_BYTES - 1] of WideChar;
  Next: PAnsiChar;
  Left, Chunk, Count: SizeInt;
begin
  Next := AText;
  Left := ALength;
  while Left > 0 do
  begin
    Chunk := Left;
    if Chunk > CONSOLE_CHUNK_BYTES then
      Chunk := CompleteUTF8Length(Next, CONSOLE_CHUNK_BYTES);
    Count := MultiByteToWideChar(CP_UTF8, 0, Next, Chunk, @Characters[0],
      CONSOLE_CHUNK_BYTES);
    if (Count = 0) or
      not WriteConsoleCharacters(AHandle, @Characters[0], Count) then
      Exit(False);
    Inc(Next, Chunk);
    Dec(Left, Chunk);
  end;
  Result := True;
end;

var
  GPlatformUnicode2AnsiMove: procedure(ASource: PUnicodeChar;
    var ADest: RawByteString; ACodePage: TSystemCodePage; ALength: SizeInt);

{ UTF-8 text from UTF-16: ASCII copied as it is, anything else through
  Goccia.TextEncoding, so an unpaired surrogate becomes U+FFFD as on Linux and macOS
  (this unit's own string manager there); other code pages keep the RTL's
  conversion. }
procedure OutputUnicode2AnsiMove(ASource: PUnicodeChar;
  var ADest: RawByteString; ACodePage: TSystemCodePage; ALength: SizeInt);
var
  Target: PAnsiChar;
  I: SizeInt;
  Text: UnicodeString;
  Bytes: TBytes;
begin
  if (ACodePage = CP_UTF8) or (ACodePage = CP_ASCII) then
  begin
    I := 0;
    while (I < ALength) and (Ord(ASource[I]) <= $7F) do
      Inc(I);
    if I = ALength then
    begin
      SetLength(ADest, ALength);
      Target := PAnsiChar(ADest);
      for I := 0 to ALength - 1 do
        Target[I] := AnsiChar(Ord(ASource[I]));
      SetCodePage(ADest, ACodePage, False);
      Exit;
    end;
  end;
  if ACodePage = CP_UTF8 then
  begin
    // Keeps the explicit length, NULs included, and calls no other RTL
    // conversion from inside the string manager's own callback.
    SetString(Text, ASource, ALength);
    Bytes := EncodeUTF8WithReplacement(Text);
    SetLength(ADest, Length(Bytes));
    if Length(Bytes) > 0 then
      Move(Bytes[0], ADest[1], Length(Bytes));
    SetCodePage(ADest, CP_UTF8, False);
    Exit;
  end;
  GPlatformUnicode2AnsiMove(ASource, ADest, ACodePage, ALength);
end;

function TextFromLocaleBytes(const ABytes: RawByteString): string;
var
  Bytes: RawByteString;
begin
  Bytes := ABytes;
  SetCodePage(Bytes, CP_UTF8, False);
  Result := string(Bytes);
end;

function LocaleEnvironmentVariable(const AName: string): string;
begin
  Result := SysUtils.GetEnvironmentVariable(AName);
end;

function EnvironmentHostPath(const AName: string): string;
begin
  Result := SysUtils.GetEnvironmentVariable(AName);
end;

type
  PWideCharPointer = ^PWideChar;

function CommandLineToArgvW(ACommandLine: PWideChar;
  AArgumentCount: PInteger): PWideCharPointer; stdcall;
  external 'shell32' name 'CommandLineToArgvW';

function LocaleParams: TLocaleParams;
var
  Arguments, Argument: PWideCharPointer;
  Count, I: Integer;
begin
  Result := nil;
  Arguments := CommandLineToArgvW(GetCommandLineW, @Count);
  if not Assigned(Arguments) then
    RaiseLastOSError;
  try
    SetLength(Result, Count);
    Argument := Arguments;
    for I := 0 to High(Result) do
    begin
      Result[I] := string(Argument^);
      Inc(Argument);
    end;
  finally
    LocalFree(HLOCAL(Arguments));
  end;
  Result[0] := ParamStr(0);
end;

function LocaleParamCount: Integer;
begin
  Result := High(LocaleParams);
end;

function LocaleParamStr(const AIndex: Integer): string;
var
  Params: TLocaleParams;
begin
  Params := LocaleParams;
  if (AIndex < 0) or (AIndex > High(Params)) then
    Exit('');
  Result := Params[AIndex];
end;

function LocaleCodePage: TSystemCodePage;
begin
  Result := CP_UTF8;
end;

procedure SetLocaleCodePage(const ACodePage: TSystemCodePage);
begin
end;

function LocaleBytesOfText(const AText: string): RawByteString;
begin
  Result := UTF8Encode(AText);
end;

function EnvironmentVariableBytes(const AName: string): RawByteString;
begin
  Result := UTF8Encode(SysUtils.GetEnvironmentVariable(AName));
end;

function ParamBytes(const AIndex: Integer): RawByteString;
begin
  Result := UTF8Encode(LocaleParamStr(AIndex));
end;

initialization
  GPlatformUnicode2AnsiMove := WideStringManager.Unicode2AnsiMoveProc;
  WideStringManager.Unicode2AnsiMoveProc := OutputUnicode2AnsiMove;
  SetMultiByteConversionCodePage(CP_UTF8);
  SetMultiByteRTLFileSystemCodePage(CP_UTF8);
  // A GUI application's StdOut and StdErr show a message box, and its other
  // standard files are not open, so they keep the RTL's settings.
  if IsConsole then
  begin
    UseUnicodeOutput(Output, IsConsoleHandle, WriteConsoleUTF8);
    UseUnicodeOutput(StdOut, IsConsoleHandle, WriteConsoleUTF8);
    UseUnicodeOutput(ErrOutput, IsConsoleHandle, WriteConsoleUTF8);
    UseUnicodeOutput(StdErr, IsConsoleHandle, WriteConsoleUTF8);
  end;
{$ELSEIF DEFINED(FPC) AND (DEFINED(UNIX) OR DEFINED(WASI))}
{$IFDEF UNIX}
uses
  BaseUnix,
  unixcp,
  UnixType;
{$ELSE}
uses
  SysUtils;
{$ENDIF}

{ A UTF-16 string manager of the engine's own, in place of cwstring. cwstring
  converts through iconv and calls setlocale at start-up, which loads the
  locale's files and iconv's modules on every run (about 0.75 ms); the
  conversions the engine needs are to and from UTF-8 and a few single-byte
  code pages, done here directly. Any other code page (an explicit
  SetCodePage to one) goes through iconv, opened only for that conversion,
  as cwstring did for a code page other than the process's.

  The locale's code page, which the console, the command line and the
  environment use, follows the locale environment as cwstring's process
  code page does, without setlocale: the first of LC_ALL, LC_CTYPE and LANG
  that is set and not empty names it. None set, a codeset of UTF-8, or one this unit does not
  know: UTF-8. "C", "POSIX" or an ASCII codeset: ASCII. ISO-8859-1 and
  ISO-8859-15: those. A locale name without a codeset (en_US) is UTF-8 here,
  where cwstring would have taken the locale's legacy codeset.

  Malformed UTF-8 and lone surrogates become U+FFFD in UTF-8. In a single-byte
  code page a character it does not have becomes '?' (a surrogate pair one
  '?'), and so does a lone surrogate, as U+FFFD does there, so it keeps its
  place in the text; iconv's transliterations (an em dash as "--") are not
  made. Case mapping and comparison through the
  RTL's string manager (UnicodeUpperCase, UnicodeCompareStr and their wide
  forms) are ASCII case mapping and code unit order: the engine maps case
  with its own Unicode data (Goccia.TextSemantics), and nothing compares through the
  manager by locale. }

const
  CP_LATIN1 = 28591;
  CP_LATIN9 = 28605;
  REPLACEMENT_CHARACTER = $FFFD;

var
  GLocaleCodePage: TSystemCodePage;

{$IFDEF UNIX}
type
  TIconv = Pointer;

const
  ICONV_FAILED = TIconv(-1);
  UTF16_NATIVE = {$IFDEF ENDIAN_LITTLE}'UTF-16LE'{$ELSE}'UTF-16BE'{$ENDIF};
  { macOS keeps iconv in libiconv, not libc; naming it here does not make FPC link it there, so the $linklib
    below does, as in cwstring, which this unit replaced }
  ICONV_LIBRARY = {$IFDEF DARWIN}'iconv'{$ELSE}'c'{$ENDIF};

{$IFDEF DARWIN}
  {$LINKLIB iconv}
{$ENDIF}

function iconv_open(ATo, AFrom: PAnsiChar): TIconv; cdecl; external ICONV_LIBRARY name 'iconv_open';
function Iconv(ACd: TIconv; AIn: PPAnsiChar; AInLeft: psize_t; AOut: PPAnsiChar; AOutLeft: psize_t): size_t;
  cdecl; external ICONV_LIBRARY name 'iconv';
function iconv_close(ACd: TIconv): cint; cdecl; external ICONV_LIBRARY name 'iconv_close';

{ iconv's name for a code page ('' when unixcp does not know it) }
function IconvName(const ACodePage: TSystemCodePage): RawByteString;
var
  Index: Integer;
begin
  Index := GetCodepageData(ACodePage);
  if Index >= 0 then
    Result := UnixCpMap[Index].name
  else
    Result := '';
end;

{ ALength bytes from AFrom converted by iconv's converter ACd into ADest (ADestUnit bytes a unit: 1 a byte
  string, 2 UTF-16), an input unit it cannot convert as '?' in the output; False when iconv failed otherwise }
function IconvConvert(ACd: TIconv; AFrom: PAnsiChar; ALength: SizeInt; AFromUnit: Integer;
  var ABuffer: RawByteString; out AUsed: SizeInt; AReplacement: PAnsiChar; AReplacementSize: SizeInt): Boolean;
var
  InP, OutP: PAnsiChar;
  InLeft, OutLeft: size_t;
  Offset: SizeInt;
begin
  SetLength(ABuffer, ALength * 4 + 16);
  InP := AFrom;
  InLeft := ALength;
  OutP := PAnsiChar(Pointer(ABuffer));
  OutLeft := Length(ABuffer);
  while InLeft > 0 do
    if Iconv(ACd, @InP, @InLeft, @OutP, @OutLeft) = size_t(-1) then
    begin
      Offset := OutP - PAnsiChar(Pointer(ABuffer));
      if (fpgeterrno = ESysE2BIG) or (OutLeft < size_t(AReplacementSize)) then
      begin
        SetLength(ABuffer, Length(ABuffer) * 2);
        OutP := PAnsiChar(Pointer(ABuffer)) + Offset;
        OutLeft := Length(ABuffer) - Offset;
        Continue;
      end;
      if (fpgeterrno <> ESysEILSEQ) and (fpgeterrno <> ESysEINVAL) then
        Exit(False);
      { a unit it cannot convert: the replacement, then the next one }
      Move(AReplacement^, OutP^, AReplacementSize);
      Inc(OutP, AReplacementSize);
      Dec(OutLeft, AReplacementSize);
      Inc(InP, AFromUnit);
      if InLeft >= size_t(AFromUnit) then Dec(InLeft, AFromUnit) else InLeft := 0;
    end;
  AUsed := OutP - PAnsiChar(Pointer(ABuffer));
  Result := True;
end;

function IconvFromUTF16(ASource: PUnicodeChar; var ADest: RawByteString; ACodePage: TSystemCodePage;
  ALength: SizeInt): Boolean;
var
  Name: RawByteString;
  Cd: TIconv;
  Used: SizeInt;
  Question: AnsiChar;
begin
  Name := IconvName(ACodePage);
  if Name = '' then
    Exit(False);
  Cd := iconv_open(PAnsiChar(Name), UTF16_NATIVE);
  if Cd = ICONV_FAILED then
    Exit(False);
  Question := '?';
  Result := IconvConvert(Cd, PAnsiChar(ASource), ALength * 2, 2, ADest, Used, @Question, 1);
  iconv_close(Cd);
  if Result then
    SetLength(ADest, Used);
end;

function IconvToUTF16(ASource: PAnsiChar; ACodePage: TSystemCodePage; var ADest: UnicodeString;
  ALength: SizeInt): Boolean;
var
  Name, Buffer: RawByteString;
  Cd: TIconv;
  Used: SizeInt;
  Replacement: UnicodeChar;
begin
  Name := IconvName(ACodePage);
  if Name = '' then
    Exit(False);
  Cd := iconv_open(UTF16_NATIVE, PAnsiChar(Name));
  if Cd = ICONV_FAILED then
    Exit(False);
  Replacement := UnicodeChar($FFFD);
  Result := IconvConvert(Cd, ASource, ALength, 1, Buffer, Used, @Replacement, 2);
  iconv_close(Cd);
  if Result then
  begin
    SetLength(ADest, Used div 2);
    if Used > 0 then
      Move(Pointer(Buffer)^, Pointer(ADest)^, Used);
  end;
end;

{$ELSE}
{ WASI has no iconv: a code page other than UTF-8, ASCII and the two Latin ones converts as ASCII does }
function IconvFromUTF16(ASource: PUnicodeChar; var ADest: RawByteString; ACodePage: TSystemCodePage;
  ALength: SizeInt): Boolean;
begin
  Result := False;
end;

function IconvToUTF16(ASource: PAnsiChar; ACodePage: TSystemCodePage; var ADest: UnicodeString;
  ALength: SizeInt): Boolean;
begin
  Result := False;
end;
{$ENDIF}

{ The code page a locale value (en_GB.UTF-8, C, de_DE.ISO-8859-15@euro) names. }
function CodePageOfLocale(const ALocale: AnsiString): TSystemCodePage;
var
  Codeset: AnsiString;
  Dot, I: SizeInt;
  C: AnsiChar;
begin
  if (ALocale = 'C') or (ALocale = 'POSIX') then
    Exit(CP_ASCII);
  Dot := Pos('.', ALocale);
  if Dot = 0 then
    Exit(CP_UTF8);
  Codeset := '';
  for I := Dot + 1 to Length(ALocale) do
  begin
    C := ALocale[I];
    if C = '@' then
      Break;
    if (C = '-') or (C = '_') then
      Continue;
    if (C >= 'A') and (C <= 'Z') then
      C := AnsiChar(Ord(C) + 32);
    Codeset := Codeset + C;
  end;
  if (Codeset = 'iso88591') or (Codeset = 'latin1') then
    Result := CP_LATIN1
  else if (Codeset = 'iso885915') or (Codeset = 'latin9') then
    Result := CP_LATIN9
  else if (Codeset = 'ascii') or (Codeset = 'usascii') or (Codeset = 'ansix3.41968') then
    Result := CP_ASCII
  else
    Result := CP_UTF8;
end;

function DetectProcessCodePage: TSystemCodePage;
{$IFDEF UNIX}
const
  NAMES: array[0..2] of PAnsiChar = ('LC_ALL', 'LC_CTYPE', 'LANG');
var
  I: Integer;
  Value: PAnsiChar;
begin
  for I := Low(NAMES) to High(NAMES) do
  begin
    Value := fpGetEnv(NAMES[I]);
    if (Value <> nil) and (Value^ <> #0) then
      Exit(CodePageOfLocale(AnsiString(Value)));
  end;
  Result := CP_UTF8;
end;
{$ELSE}
begin
  { WASI: the host's locale variables describe the host, not the module's text, which is UTF-8 }
  Result := CP_UTF8;
end;
{$ENDIF}

{ The process holds text as UTF-8 (CP_ACP and CP_NONE). A conversion that
  still names CP_OEMCP gets the locale's code page; the runtime library
  resolves most CP_OEMCP requests to the system code page before they reach
  here, and the standard text files get the locale's code page from
  GetStandardCodePage and SetStdIOCodePage. }
function ResolveCodePage(const ACodePage: TSystemCodePage): TSystemCodePage; inline;
begin
  if (ACodePage = CP_ACP) or (ACodePage = CP_NONE) then
    Result := CP_UTF8
  else if ACodePage = CP_OEMCP then
    Result := GLocaleCodePage
  else
    Result := ACodePage;
end;

{ ISO-8859-15's eight characters that differ from ISO-8859-1: byte, character. }
const
  LATIN9_BYTES: array[0..7] of Byte = ($A4, $A6, $A8, $B4, $B8, $BC, $BD, $BE);
  LATIN9_CHARS: array[0..7] of Word = ($20AC, $0160, $0161, $017D, $017E, $0152, $0153, $0178);

function Latin9ByteOf(const ACharacter: Word): Integer;
var
  I: Integer;
begin
  for I := 0 to High(LATIN9_CHARS) do
    if LATIN9_CHARS[I] = ACharacter then
      Exit(LATIN9_BYTES[I]);
  if ACharacter <= $FF then
  begin
    for I := 0 to High(LATIN9_BYTES) do
      if LATIN9_BYTES[I] = ACharacter then
        Exit(-1);
    Exit(ACharacter);
  end;
  Result := -1;
end;

function Latin9CharOf(const AByte: Byte): Word;
var
  I: Integer;
begin
  for I := 0 to High(LATIN9_BYTES) do
    if LATIN9_BYTES[I] = AByte then
      Exit(LATIN9_CHARS[I]);
  Result := AByte;
end;

procedure UTF16ToUTF8(ASource: PUnicodeChar; var ADest: RawByteString; ALength: SizeInt);
var
  I, Size: SizeInt;
  C, D: Cardinal;
  P: PByte;
begin
  { the size first: one to three bytes a code unit, four for a surrogate pair }
  Size := 0;
  I := 0;
  while I < ALength do
  begin
    C := Ord(ASource[I]);
    if C < $80 then
      Inc(Size)
    else if C < $800 then
      Inc(Size, 2)
    else if (C >= $D800) and (C <= $DBFF) and (I + 1 < ALength) and
      (Ord(ASource[I + 1]) >= $DC00) and (Ord(ASource[I + 1]) <= $DFFF) then
    begin
      Inc(Size, 4);
      Inc(I);
    end
    else
      Inc(Size, 3);
    Inc(I);
  end;
  SetLength(ADest, Size);
  if Size = 0 then
    Exit;
  P := PByte(Pointer(ADest));
  I := 0;
  while I < ALength do
  begin
    C := Ord(ASource[I]);
    if C < $80 then
    begin
      P^ := C;
      Inc(P);
    end
    else if C < $800 then
    begin
      P[0] := $C0 or (C shr 6);
      P[1] := $80 or (C and $3F);
      Inc(P, 2);
    end
    else
    begin
      if (C >= $D800) and (C <= $DBFF) and (I + 1 < ALength) and
        (Ord(ASource[I + 1]) >= $DC00) and (Ord(ASource[I + 1]) <= $DFFF) then
      begin
        D := Ord(ASource[I + 1]);
        C := $10000 + ((C - $D800) shl 10) + (D - $DC00);
        P[0] := $F0 or (C shr 18);
        P[1] := $80 or ((C shr 12) and $3F);
        P[2] := $80 or ((C shr 6) and $3F);
        P[3] := $80 or (C and $3F);
        Inc(P, 4);
        Inc(I, 2);
        Continue;
      end;
      if (C >= $D800) and (C <= $DFFF) then
        C := REPLACEMENT_CHARACTER;
      P[0] := $E0 or (C shr 12);
      P[1] := $80 or ((C shr 6) and $3F);
      P[2] := $80 or (C and $3F);
      Inc(P, 3);
    end;
    Inc(I);
  end;
end;

procedure UTF8ToUTF16(ASource: PByte; var ADest: UnicodeString; ALength: SizeInt);
var
  I, J, N, Need: SizeInt;
  C, Min: Cardinal;
  B: Byte;
  Q: PUnicodeChar;
  Valid: Boolean;
begin
  { at most a code unit a byte: the string sized for that, then cut to what it holds }
  SetLength(ADest, ALength);
  if ALength = 0 then
    Exit;
  Q := PUnicodeChar(Pointer(ADest));
  N := 0;
  I := 0;
  while I < ALength do
  begin
    B := ASource[I];
    if B < $80 then
    begin
      Q[N] := UnicodeChar(B);
      Inc(N);
      Inc(I);
      Continue;
    end;
    if (B and $E0) = $C0 then
    begin
      Need := 1; C := B and $1F; Min := $80;
    end
    else if (B and $F0) = $E0 then
    begin
      Need := 2; C := B and $0F; Min := $800;
    end
    else if (B and $F8) = $F0 then
    begin
      Need := 3; C := B and $07; Min := $10000;
    end
    else
    begin
      { a continuation byte or a byte no sequence starts with }
      Q[N] := UnicodeChar(REPLACEMENT_CHARACTER);
      Inc(N);
      Inc(I);
      Continue;
    end;
    Valid := I + Need < ALength;
    J := 1;
    while Valid and (J <= Need) do
    begin
      if (ASource[I + J] and $C0) <> $80 then
        Valid := False
      else
        C := (C shl 6) or (ASource[I + J] and $3F);
      Inc(J);
    end;
    if not Valid or (C < Min) or (C > $10FFFF) or ((C >= $D800) and (C <= $DFFF)) then
    begin
      { a truncated, overlong or out-of-range sequence: one replacement for its first byte }
      Q[N] := UnicodeChar(REPLACEMENT_CHARACTER);
      Inc(N);
      Inc(I);
      Continue;
    end;
    if C >= $10000 then
    begin
      Dec(C, $10000);
      Q[N] := UnicodeChar($D800 + (C shr 10));
      Q[N + 1] := UnicodeChar($DC00 + (C and $3FF));
      Inc(N, 2);
    end
    else
    begin
      Q[N] := UnicodeChar(C);
      Inc(N);
    end;
    Inc(I, Need + 1);
  end;
  SetLength(ADest, N);
end;

procedure Unicode2AnsiMove(ASource: PUnicodeChar; var ADest: RawByteString;
  ACodePage: TSystemCodePage; ALength: SizeInt);
var
  CodePage: TSystemCodePage;
  I, N, B: SizeInt;
  P: PAnsiChar;
begin
  CodePage := ResolveCodePage(ACodePage);
  if CodePage = CP_UTF8 then
    UTF16ToUTF8(ASource, ADest, ALength)
  else if (CodePage <> CP_ASCII) and (CodePage <> CP_LATIN1) and (CodePage <> CP_LATIN9) and
    IconvFromUTF16(ASource, ADest, CodePage, ALength) then
    { iconv's }
  else
  begin
    { a surrogate pair is one character ('?'), and a lone surrogate is written as U+FFFD is, which none of these
      code pages has }
    SetLength(ADest, ALength);
    P := PAnsiChar(Pointer(ADest));
    N := 0;
    I := 0;
    while I < ALength do
    begin
      B := Ord(ASource[I]);
      Inc(I);
      if B > $7F then
      begin
        if (B >= $D800) and (B <= $DBFF) and (I < ALength) and
          (Ord(ASource[I]) >= $DC00) and (Ord(ASource[I]) <= $DFFF) then
          Inc(I);
        if CodePage = CP_LATIN9 then
          B := Latin9ByteOf(B)
        else if (CodePage <> CP_LATIN1) or (B > $FF) then
          B := -1;
      end;
      if B < 0 then
        P[N] := '?'
      else
        P[N] := AnsiChar(B);
      Inc(N);
    end;
    SetLength(ADest, N);
  end;
  if Pointer(ADest) <> nil then
    SetCodePage(ADest, CodePage, False);
end;

procedure Ansi2UnicodeMove(ASource: PAnsiChar; ACodePage: TSystemCodePage;
  var ADest: UnicodeString; ALength: SizeInt);
var
  CodePage: TSystemCodePage;
  I: SizeInt;
  B: Byte;
  Q: PUnicodeChar;
begin
  CodePage := ResolveCodePage(ACodePage);
  if CodePage = CP_UTF8 then
  begin
    UTF8ToUTF16(PByte(ASource), ADest, ALength);
    Exit;
  end;
  if (CodePage <> CP_ASCII) and (CodePage <> CP_LATIN1) and (CodePage <> CP_LATIN9) and
    IconvToUTF16(ASource, CodePage, ADest, ALength) then
    Exit;
  SetLength(ADest, ALength);
  if ALength = 0 then
    Exit;
  Q := PUnicodeChar(Pointer(ADest));
  for I := 0 to ALength - 1 do
  begin
    B := Byte(ASource[I]);
    if CodePage = CP_LATIN9 then
      Q[I] := UnicodeChar(Latin9CharOf(B))
    else if (CodePage = CP_LATIN1) or (B <= $7F) then
      Q[I] := UnicodeChar(B)
    else
      Q[I] := UnicodeChar(REPLACEMENT_CHARACTER);
  end;
end;

procedure Wide2AnsiMove(ASource: PWideChar; var ADest: RawByteString;
  ACodePage: TSystemCodePage; ALength: SizeInt);
begin
  Unicode2AnsiMove(PUnicodeChar(ASource), ADest, ACodePage, ALength);
end;

procedure Ansi2WideMove(ASource: PAnsiChar; ACodePage: TSystemCodePage;
  var ADest: WideString; ALength: SizeInt);
var
  U: UnicodeString;
begin
  Ansi2UnicodeMove(ASource, ACodePage, U, ALength);
  ADest := U;
end;

function AsciiCase(const AText: UnicodeString; const AUpper: Boolean): UnicodeString;
var
  I: SizeInt;
  C: UnicodeChar;
begin
  Result := AText;
  UniqueString(Result);
  for I := 1 to Length(Result) do
  begin
    C := Result[I];
    if AUpper and (C >= 'a') and (C <= 'z') then
      Result[I] := UnicodeChar(Ord(C) - 32)
    else if not AUpper and (C >= 'A') and (C <= 'Z') then
      Result[I] := UnicodeChar(Ord(C) + 32);
  end;
end;

function UpperUnicodeString(const AText: UnicodeString): UnicodeString;
begin
  Result := AsciiCase(AText, True);
end;

function LowerUnicodeString(const AText: UnicodeString): UnicodeString;
begin
  Result := AsciiCase(AText, False);
end;

function UpperWideString(const AText: WideString): WideString;
begin
  Result := AsciiCase(AText, True);
end;

function LowerWideString(const AText: WideString): WideString;
begin
  Result := AsciiCase(AText, False);
end;

{ code unit order; coIgnoreCase folds ASCII letters }
function CompareUnicodeString(const A, B: UnicodeString; AOptions: TCompareOptions): PtrInt;
var
  I, N: SizeInt;
  CA, CB: Word;
begin
  N := Length(A);
  if Length(B) < N then
    N := Length(B);
  for I := 1 to N do
  begin
    CA := Ord(A[I]);
    CB := Ord(B[I]);
    if coIgnoreCase in AOptions then
    begin
      if (CA >= Ord('A')) and (CA <= Ord('Z')) then Inc(CA, 32);
      if (CB >= Ord('A')) and (CB <= Ord('Z')) then Inc(CB, 32);
    end;
    if CA <> CB then
      Exit(PtrInt(CA) - PtrInt(CB));
  end;
  Result := Length(A) - Length(B);
end;

function CompareWideString(const A, B: WideString; AOptions: TCompareOptions): PtrInt;
begin
  Result := CompareUnicodeString(A, B, AOptions);
end;

function GetStandardCodePage(const AStandardCodePage: TStandardCodePageEnum): TSystemCodePage;
begin
  { file names are UTF-8 in every locale (ADR 0340); the console's code page
    is the locale's }
  if AStandardCodePage in [scpAnsi, scpFileSystemSingleByte] then
    Result := CP_UTF8
  else
    Result := GLocaleCodePage;
end;

function LocaleCodePage: TSystemCodePage;
begin
  Result := GLocaleCodePage;
end;

procedure SetLocaleCodePage(const ACodePage: TSystemCodePage);
begin
  GLocaleCodePage := ACodePage;
end;

function TextFromLocaleBytes(const ABytes: RawByteString): string;
var
  Bytes: RawByteString;
begin
  Bytes := ABytes;
  {$IFDEF UNIX}
  SetCodePage(Bytes, GLocaleCodePage, False);
  {$ELSE}
  SetCodePage(Bytes, CP_UTF8, False);
  {$ENDIF}
  Result := string(Bytes);
end;

function LocaleBytesOfText(const AText: string): RawByteString;
begin
  { an AnsiString made from text holds UTF-8 (CP_ACP) }
  Result := AnsiString(AText);
  {$IFDEF UNIX}
  SetCodePage(Result, GLocaleCodePage, True);
  {$ENDIF}
end;

function EnvironmentVariableBytes(const AName: string): RawByteString;
{$IFDEF UNIX}
var
  Name: RawByteString;
begin
  Name := UTF8Encode(AName);
  Result := RawByteString(fpGetEnv(PAnsiChar(Name)));
end;
{$ELSE}
begin
  Result := UTF8Encode(GetEnvironmentVariable(AName));
end;
{$ENDIF}

function LocaleEnvironmentVariable(const AName: string): string;
begin
  Result := TextFromLocaleBytes(EnvironmentVariableBytes(AName));
end;

function EnvironmentHostPath(const AName: string): string;
var
  Bytes: RawByteString;
begin
  Bytes := EnvironmentVariableBytes(AName);
  SetCodePage(Bytes, CP_UTF8, False);
  Result := string(Bytes);
end;

function ParamBytes(const AIndex: Integer): RawByteString;
begin
  {$IFDEF UNIX}
  { argv holds an argument's bytes as the system gave them. ParamStr gives
    this program a string, made from those bytes read as UTF-8 with U+FFFD for
    a byte outside a well-formed sequence, so its bytes are not always the
    argument's (Goccia.ProcessEncoding.Test, TestParamBytesAreTheArgumentsOwn).
    Argument 0 is the program's own path, which ParamStr finds. }
  if (AIndex >= 1) and (AIndex < argc) then
    Result := RawByteString(argv[AIndex])
  else
    Result := RawByteString(ParamStr(AIndex));
  {$ELSE}
  Result := UTF8Encode(ParamStr(AIndex));
  {$ENDIF}
end;

function LocaleParamCount: Integer;
begin
  Result := ParamCount;
end;

function LocaleParamStr(const AIndex: Integer): string;
begin
  {$IFDEF UNIX}
  Result := TextFromLocaleBytes(ParamBytes(AIndex));
  {$ELSE}
  Result := ParamStr(AIndex);
  {$ENDIF}
end;

function LocaleParams: TLocaleParams;
var
  I: Integer;
begin
  Result := nil;
  SetLength(Result, LocaleParamCount + 1);
  for I := 0 to High(Result) do
    Result[I] := LocaleParamStr(I);
end;

procedure SetStdIOCodePage(var T: Text);
begin
  case TextRec(T).Mode of
    fmInput, fmOutput:
      TextRec(T).CodePage := GLocaleCodePage;
  end;
end;

procedure InstallStringManager;
var
  Manager: TUnicodeStringManager;
begin
  GLocaleCodePage := DetectProcessCodePage;
  GetUnicodeStringManager(Manager);
  Manager.Wide2AnsiMoveProc := @Wide2AnsiMove;
  Manager.Ansi2WideMoveProc := @Ansi2WideMove;
  Manager.Unicode2AnsiMoveProc := @Unicode2AnsiMove;
  Manager.Ansi2UnicodeMoveProc := @Ansi2UnicodeMove;
  Manager.UpperWideStringProc := @UpperWideString;
  Manager.LowerWideStringProc := @LowerWideString;
  Manager.UpperUnicodeStringProc := @UpperUnicodeString;
  Manager.LowerUnicodeStringProc := @LowerUnicodeString;
  Manager.CompareWideStringProc := @CompareWideString;
  Manager.CompareUnicodeStringProc := @CompareUnicodeString;
  Manager.GetStandardCodePageProc := @GetStandardCodePage;
  SetUnicodeStringManager(Manager);
  DefaultSystemCodePage := CP_UTF8;
  { a file name is the UTF-8 of its text in every locale (ADR 0340), as a
    path is judged (Goccia.FileUtils.CanonicalHostPath) }
  DefaultFileSystemCodePage := CP_UTF8;
  DefaultRTLFileSystemCodePage := CP_UTF8;
  SetStdIOCodePage(Input);
  SetStdIOCodePage(Output);
  SetStdIOCodePage(ErrOutput);
  SetStdIOCodePage(StdOut);
  SetStdIOCodePage(StdErr);
end;

initialization
  InstallStringManager;
{$ELSE}
uses
  SysUtils;

function TextFromLocaleBytes(const ABytes: RawByteString): string;
begin
  Result := string(ABytes);
end;

function LocaleEnvironmentVariable(const AName: string): string;
begin
  Result := GetEnvironmentVariable(AName);
end;

function EnvironmentHostPath(const AName: string): string;
begin
  Result := GetEnvironmentVariable(AName);
end;

function LocaleParamCount: Integer;
begin
  Result := ParamCount;
end;

function LocaleParamStr(const AIndex: Integer): string;
begin
  Result := ParamStr(AIndex);
end;

function LocaleParams: TLocaleParams;
var
  I: Integer;
begin
  Result := nil;
  SetLength(Result, LocaleParamCount + 1);
  for I := 0 to High(Result) do
    Result[I] := LocaleParamStr(I);
end;

function LocaleCodePage: TSystemCodePage;
begin
  Result := CP_UTF8;
end;

procedure SetLocaleCodePage(const ACodePage: TSystemCodePage);
begin
end;

function LocaleBytesOfText(const AText: string): RawByteString;
begin
  Result := UTF8Encode(AText);
end;

function EnvironmentVariableBytes(const AName: string): RawByteString;
begin
  Result := UTF8Encode(GetEnvironmentVariable(AName));
end;

function ParamBytes(const AIndex: Integer): RawByteString;
begin
  Result := UTF8Encode(ParamStr(AIndex));
end;
{$ENDIF}

end.
