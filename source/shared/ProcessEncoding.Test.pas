program ProcessEncoding.Test;

{$I Shared.inc}

uses
  SysUtils,

  ProcessEncoding,
  TestingPascalLibrary;

type
  TProcessEncodingTests = class(TTestSuite)
  public
    procedure SetupTests; override;
    procedure TestTextIsUTF8WhateverTheLocale;
    procedure TestLocaleBytesAreReadInTheLocalesCodePage;
  end;

const
  CP_LATIN1 = 28591;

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
  Test('An AnsiString made from text holds UTF-8, whatever the locale',
    TestTextIsUTF8WhateverTheLocale);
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
  Wide := 'd';
  Wide := Wide + Char($00E9) + Char($4E2D);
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
  TestRunnerProgram.AddSuite(TProcessEncodingTests.Create('ProcessEncoding'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
