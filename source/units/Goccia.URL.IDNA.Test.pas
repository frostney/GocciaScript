program Goccia.URL.IDNA.Test;

{$I Goccia.inc}

uses
  SysUtils,

  TestingPascalLibrary,

  Goccia.URL.IDNA;

type
  TIDNATests = class(TTestSuite)
  private
    procedure TestPunycodeEncodesRFC3492Samples;
    procedure TestPunycodeDecodesRFC3492Samples;
    procedure TestPunycodeRefusesMalformedInput;
    procedure TestDomainToASCII;
    procedure TestDomainToASCIIRefusals;
  public
    procedure SetupTests; override;
  end;

  TCodePoints = TArray<Cardinal>;

const
  // RFC 3492 §7.1 sample strings (A), (B), (L) and (S)
  SAMPLE_ARABIC: array[0..16] of Cardinal = ($0644, $064A, $0647, $0645,
    $0627, $0628, $062A, $0643, $0644, $0645, $0648, $0634, $0639, $0631,
    $0628, $064A, $061F);
  SAMPLE_ARABIC_PUNYCODE = 'egbpdaj6bu4bxfgehfvwxn';
  SAMPLE_CHINESE: array[0..8] of Cardinal = ($4ED6, $4EEC, $4E3A, $4EC0,
    $4E48, $4E0D, $8BF4, $4E2D, $6587);
  SAMPLE_CHINESE_PUNYCODE = 'ihqwcrb4cv8a8dqg056pqjye';
  SAMPLE_MIXED: array[0..7] of Cardinal = ($0033, $5E74, $0042, $7D44, $91D1,
    $516B, $5148, $751F);
  SAMPLE_MIXED_PUNYCODE = '3B-ww4c5e180e575a65lsy2b';
  SAMPLE_ASCII: array[0..10] of Cardinal = ($002D, $003E, $0020, $0024, $0031,
    $002E, $0030, $0030, $0020, $003C, $002D);
  SAMPLE_ASCII_PUNYCODE = '-> $1.00 <--';

function CodePointsText(const ACodePoints: array of Cardinal): string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to High(ACodePoints) do
  begin
    if I > 0 then
      Result := Result + ' ';
    Result := Result + IntToHex(ACodePoints[I], 4);
  end;
end;

function Encoded(const ACodePoints: array of Cardinal): string;
begin
  if not TryPunycodeEncode(ACodePoints, Result) then
    Result := '(failure)';
end;

function Decoded(const AInput: string): string;
var
  CodePoints: TCodePoints;
begin
  if TryPunycodeDecode(AInput, CodePoints) then
    Result := CodePointsText(CodePoints)
  else
    Result := '(failure)';
end;

function ToASCII(const ADomain: string): string;
begin
  if not TryDomainToASCII(ADomain, Result) then
    Result := '(failure)';
end;

procedure TIDNATests.SetupTests;
begin
  Test('Punycode encodes the RFC 3492 sample strings',
    TestPunycodeEncodesRFC3492Samples);
  Test('Punycode decodes the RFC 3492 sample strings',
    TestPunycodeDecodesRFC3492Samples);
  Test('Punycode refuses a bad digit, an overflow and a surrogate',
    TestPunycodeRefusesMalformedInput);
  Test('ToASCII maps, normalizes and encodes a domain', TestDomainToASCII);
  Test('ToASCII refuses what the validity criteria refuse',
    TestDomainToASCIIRefusals);
end;

procedure TIDNATests.TestPunycodeEncodesRFC3492Samples;
begin
  Expect<string>(Encoded(SAMPLE_ARABIC)).ToBe(SAMPLE_ARABIC_PUNYCODE);
  Expect<string>(Encoded(SAMPLE_CHINESE)).ToBe(SAMPLE_CHINESE_PUNYCODE);
  Expect<string>(Encoded(SAMPLE_MIXED)).ToBe(SAMPLE_MIXED_PUNYCODE);
  Expect<string>(Encoded(SAMPLE_ASCII)).ToBe(SAMPLE_ASCII_PUNYCODE);
end;

procedure TIDNATests.TestPunycodeDecodesRFC3492Samples;
begin
  Expect<string>(Decoded(SAMPLE_ARABIC_PUNYCODE))
    .ToBe(CodePointsText(SAMPLE_ARABIC));
  Expect<string>(Decoded(SAMPLE_CHINESE_PUNYCODE))
    .ToBe(CodePointsText(SAMPLE_CHINESE));
  Expect<string>(Decoded(SAMPLE_MIXED_PUNYCODE))
    .ToBe(CodePointsText(SAMPLE_MIXED));
  Expect<string>(Decoded(SAMPLE_ASCII_PUNYCODE))
    .ToBe(CodePointsText(SAMPLE_ASCII));
  // Digits are case-insensitive.
  Expect<string>(Decoded('IHQWCRB4CV8A8DQG056PQJYE'))
    .ToBe(CodePointsText(SAMPLE_CHINESE));
end;

procedure TIDNATests.TestPunycodeRefusesMalformedInput;
begin
  Expect<string>(Decoded('a!b')).ToBe('(failure)');
  Expect<string>(Decoded('abc-' + WideChar($00E9))).ToBe('(failure)');
  // A delta past 2^31 - 1
  Expect<string>(Decoded('99999999999a')).ToBe('(failure)');
  // A truncated delta: its last digit is not below its threshold.
  Expect<string>(Decoded('9')).ToBe('(failure)');
  // "8b9b" decodes to U+D81A, which is no scalar value.
  Expect<string>(Decoded('8b9b')).ToBe('(failure)');
  // A delimiter with no basic code points before it is read as a digit.
  Expect<string>(Decoded('-9ca')).ToBe('(failure)');
  Expect<string>(Decoded('9ca')).ToBe('00E9');
  Expect<string>(Decoded('a-9ca')).ToBe('0061 00B4');
end;

procedure TIDNATests.TestDomainToASCII;
begin
  Expect<string>(ToASCII('B' + WideChar($00FC) + 'cher.de'))
    .ToBe('xn--bcher-kva.de');
  // Nontransitional: U+00DF is kept, not mapped to "ss".
  Expect<string>(ToASCII('fa' + WideChar($00DF) + '.de')).ToBe('xn--fa-hia.de');
  // A fullwidth letter is mapped, U+3002 is a label separator and U+00AD
  // is ignored.
  Expect<string>(ToASCII(WideChar($FF27) + 'o' + WideChar($3002) + 'c' +
    WideChar($00AD) + 'om')).ToBe('go.com');
  // NFC composes "<" and U+0338 into U+226E.
  Expect<string>(ToASCII('<' + WideChar($0338))).ToBe('xn--gdh');
  // A Punycode label is decoded, validated and kept.
  Expect<string>(ToASCII('xn--bcher-kva.' + WideChar($00E9)))
    .ToBe('xn--bcher-kva.xn--9ca');
  // A ZERO WIDTH NON-JOINER between a dual- and a right-joining letter
  Expect<string>(ToASCII(WideChar($0646) + WideChar($0627) + WideChar($0645) +
    WideChar($0647) + WideChar($200C) + WideChar($0627) + WideChar($06CC)))
    .ToBe('xn--mgba3gch31f060k');
  // A root label, kept without VerifyDnsLength
  Expect<string>(ToASCII(WideChar($00E9) + '.')).ToBe('xn--9ca.');
end;

procedure TIDNATests.TestDomainToASCIIRefusals;
begin
  // Disallowed code points
  Expect<string>(ToASCII(WideChar($FFFD) + '.com')).ToBe('(failure)');
  Expect<string>(ToASCII('a' + WideChar($0378))).ToBe('(failure)');
  // CheckJoiners: ZWNJ and ZWJ need their context.
  Expect<string>(ToASCII('a' + WideChar($200C) + 'b')).ToBe('(failure)');
  Expect<string>(ToASCII(WideChar($200D) + '.example')).ToBe('(failure)');
  // CheckBidi: an RTL label ends in R, AL, EN or AN.
  Expect<string>(ToASCII(WideChar($064A) + 'a')).ToBe('(failure)');
  // A label beginning with a combining mark
  Expect<string>(ToASCII(WideChar($0300) + 'a')).ToBe('(failure)');
  // Invalid Punycode, Punycode decoding to ASCII, and a non-ASCII ACE label
  Expect<string>(ToASCII('xn--a.' + WideChar($00DF))).ToBe('(failure)');
  Expect<string>(ToASCII('xn--abc-.' + WideChar($00DF))).ToBe('(failure)');
  Expect<string>(ToASCII('xn--te' + WideChar($0161) + 'la')).ToBe('(failure)');
  // A decoded label that is not in NFC: "a" followed by U+0301 is a-xbb.
  Expect<string>(ToASCII('xn--a-xbb.' + WideChar($00E9))).ToBe('(failure)');
end;

begin
  TestRunnerProgram.AddSuite(TIDNATests.Create('IDNA'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
