program Goccia.ProcessEncoding.Test;

{$I Goccia.inc}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Classes,
  Process,
  SysUtils,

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
    {$ENDIF}
    procedure TestLocaleBytesAreReadInTheLocalesCodePage;
  end;

const
  CP_LATIN1 = 28591;
  // Run as `Goccia.ProcessEncoding.Test CODE_PAGE_SWITCH`, the program prints its
  // system code page and the bytes of a Format result, and exits.
  CODE_PAGE_SWITCH = '--report-code-page';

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
  WriteLn(IntToStr(DefaultSystemCodePage), ' ', HexBytes(RawByteString(Text)));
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
  Test('A program started under LC_ALL=C holds text as UTF-8',
    TestAProgramUnderCHoldsTextAsUTF8);
  {$ENDIF}
  Test('TextFromLocaleBytes reads bytes in the locale''s code page',
    TestLocaleBytesAreReadInTheLocalesCodePage);
end;

{ ADR 0280: Format and other AnsiString routes keep every character; only a
  lone surrogate, which UTF-8 cannot hold, becomes U+FFFD }
procedure TProcessEncodingTests.TestTextIsUTF8WhateverTheLocale;
var
  Saved: TProcessCodePages;
  Text: AnsiString;
  Wide, Lone: string;
begin
  { built at run time: a constant expression would be converted by the
    compiler, not by the process's string manager }
  Wide := MixedText;
  Lone := 'd';
  Lone := Lone + Char($D800) + 'x';
  Saved := UseProcessCodePage(CP_ASCII);
  try
    Expect<Integer>(DefaultSystemCodePage).ToBe(CP_UTF8);
    Text := Wide;
    Expect<string>(string(Text)).ToBe('d' + Char($00E9) + Char($4E2D));
    Expect<string>(Format('%s!', [Wide])).ToBe(
      'd' + Char($00E9) + Char($4E2D) + '!');
    Text := Lone;
    Expect<string>(string(Text)).ToBe('d' + Char($FFFD) + 'x');
  finally
    RestoreProcessCodePages(Saved);
  end;
end;

{$IFDEF UNIX}
{ The child is this program again, under LC_ALL=C, so its code pages come from
  that locale as a shipped program's do: an ASCII locale used to make the
  system code page ASCII, and the Format result '64 3f 3f' }
procedure TProcessEncodingTests.TestAProgramUnderCHoldsTextAsUTF8;
var
  Child: TChildProcess;
  Buffer: array[0..255] of Byte;
  Count: LongInt;
  Output: RawByteString;
begin
  Output := '';
  Child := TChildProcess.Create(nil);
  try
    Child.Executable := LocaleParamStr(0);
    Child.Parameters.Add(CODE_PAGE_SWITCH);
    Child.Environment.Add('LC_ALL=C');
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
    Expect<Integer>(Child.ExitStatus).ToBe(0);
  finally
    Child.Free;
  end;
  Expect<string>(Trim(string(Output))).ToBe('65001 64 c3 a9 e4 b8 ad');
end;
{$ENDIF}

{ On Linux and macOS the command line and the environment are bytes in the
  locale's code page; elsewhere they reach the process as UTF-8 }
procedure TProcessEncodingTests.TestLocaleBytesAreReadInTheLocalesCodePage;
var
  Saved: TProcessCodePages;
begin
  Saved := UseProcessCodePage(CP_UTF8);
  try
    Expect<string>(TextFromLocaleBytes(Bytes([$64, $C3, $A9]))).ToBe('d' + Char($00E9));
  finally
    RestoreProcessCodePages(Saved);
  end;
  {$IFDEF UNIX}
  Saved := UseProcessCodePage(CP_LATIN1);
  try
    Expect<string>(TextFromLocaleBytes(Bytes([$64, $E9]))).ToBe('d' + Char($00E9));
    Expect<string>(TextFromLocaleBytes(Bytes([$64, $C3, $A9]))).ToBe(
      'd' + Char($00C3) + Char($00A9));
  finally
    RestoreProcessCodePages(Saved);
  end;
  Saved := UseProcessCodePage(CP_ASCII);
  try
    Expect<string>(TextFromLocaleBytes(Bytes([$64, $E9]))).ToBe('d' + Char($FFFD));
  finally
    RestoreProcessCodePages(Saved);
  end;
  {$ENDIF}
end;

begin
  if (ParamCount >= 1) and (ParamStr(1) = CODE_PAGE_SWITCH) then
  begin
    ReportCodePage;
    Halt(0);
  end;
  TestRunnerProgram.AddSuite(TProcessEncodingTests.Create('ProcessEncoding'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
