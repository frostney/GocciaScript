program Goccia.URL.Parser.Test;

{$I Goccia.inc}

uses
  SysUtils,

  AllocationCounter,
  TestingPascalLibrary,

  Goccia.URL.Parser;

const
  REPEAT_COUNT = 2000;
  FORM_VALUE_LENGTH = 4000;
  MAX_COMPONENT_ALLOCATIONS = 128;
  MAX_BYTE_MULTIPLIER = 16;
  FIXED_OVERHEAD_BYTES = 4096;
  MAX_SERIALIZE_PATH_ALLOCATIONS = 4;
  EURO_CHAR = WideChar($20AC);
  ENCODED_EURO = '%E2%82%AC';

type
  TURLParserTests = class(TTestSuite)
  private
    procedure ExpectLinearAllocations(const ALabel: string;
      const AAllocations, ABytes, AOutputChars: Int64;
      const AMaxAllocations: Int64 = MAX_COMPONENT_ALLOCATIONS);
    procedure TestLongPathPercentEncodingDoesNotAllocatePerCharacter;
    procedure TestLongASCIIPathDoesNotAllocatePerCharacter;
    procedure TestLongQueryAndFragmentDoNotAllocatePerCharacter;
    procedure TestLongOpaquePathDoesNotAllocatePerCharacter;
    procedure TestLongUserinfoDoesNotAllocatePerCharacter;
    procedure TestManyTabsAndNewlinesRemoveInLinearWork;
    procedure TestSerializeManyPathSegmentsAllocatesOnce;
    procedure TestParseFormEncodedLongValueDoesNotAllocatePerCharacter;
  public
    procedure SetupTests; override;
  end;

function RepeatedText(const AUnit: string; const ACount: Integer): string;
var
  I, UnitLength, Offset: Integer;
begin
  UnitLength := Length(AUnit);
  SetLength(Result, UnitLength * ACount);
  Offset := 1;
  for I := 1 to ACount do
  begin
    Move(AUnit[1], Result[Offset], UnitLength * SizeOf(Char));
    Inc(Offset, UnitLength);
  end;
end;

procedure TURLParserTests.ExpectLinearAllocations(const ALabel: string;
  const AAllocations, ABytes, AOutputChars: Int64;
  const AMaxAllocations: Int64);
var
  MaxBytes: Int64;
begin
  if AAllocations > AMaxAllocations then
    Fail(Format('%s: %d allocations, expected at most %d',
      [ALabel, AAllocations, AMaxAllocations]));
  MaxBytes := AOutputChars * SizeOf(Char) * MAX_BYTE_MULTIPLIER +
    FIXED_OVERHEAD_BYTES;
  if ABytes > MaxBytes then
    Fail(Format('%s: %d bytes requested for %d output chars (max %d)',
      [ALabel, ABytes, AOutputChars, MaxBytes]));
end;

procedure TURLParserTests.SetupTests;
begin
  Test('long non-ASCII path percent-encodes with logarithmic allocations and linear bytes',
    TestLongPathPercentEncodingDoesNotAllocatePerCharacter);
  Test('long ASCII path parses with logarithmic allocations and linear bytes',
    TestLongASCIIPathDoesNotAllocatePerCharacter);
  Test('long query and fragment percent-encode with logarithmic allocations',
    TestLongQueryAndFragmentDoNotAllocatePerCharacter);
  Test('long opaque path percent-encodes with logarithmic allocations',
    TestLongOpaquePathDoesNotAllocatePerCharacter);
  Test('long userinfo percent-encodes with logarithmic allocations',
    TestLongUserinfoDoesNotAllocatePerCharacter);
  Test('removing many tabs and newlines stays linear in allocations and bytes',
    TestManyTabsAndNewlinesRemoveInLinearWork);
  Test('SerializePath over many segments allocates the result string once',
    TestSerializeManyPathSegmentsAllocatesOnce);
  Test('ParseFormEncoded on a long value does not allocate per character',
    TestParseFormEncodedLongValueDoesNotAllocatePerCharacter);
end;

procedure TURLParserTests.TestLongPathPercentEncodingDoesNotAllocatePerCharacter;
var
  Input, Expected, Serialized: string;
  Parsed: TGocciaURLRecord;
  Allocations, Bytes: Int64;
begin
  Input := 'http://127.0.0.1:8080/' + StringOfChar(EURO_CHAR, REPEAT_COUNT);
  Expected := 'http://127.0.0.1:8080/' + RepeatedText(ENCODED_EURO, REPEAT_COUNT);

  StartCountingAllocations;
  try
    Parsed := ParseURL(Input);
    Serialized := SerializeURL(Parsed);
  finally
    Allocations := StopCountingAllocations;
    Bytes := CountedAllocationBytes;
  end;

  Expect<Boolean>(Parsed.IsValid).ToBe(True);
  Expect<string>(Serialized).ToBe(Expected);
  ExpectLinearAllocations('long non-ASCII path', Allocations, Bytes,
    Length(Serialized));
end;

procedure TURLParserTests.TestLongASCIIPathDoesNotAllocatePerCharacter;
var
  Input, Serialized: string;
  Parsed: TGocciaURLRecord;
  Allocations, Bytes: Int64;
begin
  Input := 'http://127.0.0.1:8080/' + StringOfChar('a', REPEAT_COUNT);

  StartCountingAllocations;
  try
    Parsed := ParseURL(Input);
    Serialized := SerializeURL(Parsed);
  finally
    Allocations := StopCountingAllocations;
    Bytes := CountedAllocationBytes;
  end;

  Expect<Boolean>(Parsed.IsValid).ToBe(True);
  Expect<string>(Serialized).ToBe(Input);
  ExpectLinearAllocations('long ASCII path', Allocations, Bytes,
    Length(Serialized));
end;

procedure TURLParserTests.TestLongQueryAndFragmentDoNotAllocatePerCharacter;
var
  Input, Expected, Serialized: string;
  Parsed: TGocciaURLRecord;
  Allocations, Bytes: Int64;
begin
  Input := 'http://example.com/?' + StringOfChar(EURO_CHAR, REPEAT_COUNT) +
    '#' + StringOfChar(EURO_CHAR, REPEAT_COUNT);
  Expected := 'http://example.com/?' + RepeatedText(ENCODED_EURO, REPEAT_COUNT) +
    '#' + RepeatedText(ENCODED_EURO, REPEAT_COUNT);

  StartCountingAllocations;
  try
    Parsed := ParseURL(Input);
    Serialized := SerializeURL(Parsed);
  finally
    Allocations := StopCountingAllocations;
    Bytes := CountedAllocationBytes;
  end;

  Expect<Boolean>(Parsed.IsValid).ToBe(True);
  Expect<string>(Serialized).ToBe(Expected);
  ExpectLinearAllocations('long query and fragment', Allocations, Bytes,
    Length(Serialized));
end;

procedure TURLParserTests.TestLongOpaquePathDoesNotAllocatePerCharacter;
var
  Input, Expected, Serialized: string;
  Parsed: TGocciaURLRecord;
  Allocations, Bytes: Int64;
begin
  Input := 'data:text/plain,' + StringOfChar(EURO_CHAR, REPEAT_COUNT);
  Expected := 'data:text/plain,' + RepeatedText(ENCODED_EURO, REPEAT_COUNT);

  StartCountingAllocations;
  try
    Parsed := ParseURL(Input);
    Serialized := SerializeURL(Parsed);
  finally
    Allocations := StopCountingAllocations;
    Bytes := CountedAllocationBytes;
  end;

  Expect<Boolean>(Parsed.IsValid).ToBe(True);
  Expect<string>(Serialized).ToBe(Expected);
  ExpectLinearAllocations('long opaque path', Allocations, Bytes,
    Length(Serialized));
end;

procedure TURLParserTests.TestLongUserinfoDoesNotAllocatePerCharacter;
var
  Input, ExpectedUser, ExpectedPass: string;
  Parsed: TGocciaURLRecord;
  Allocations, Bytes: Int64;
begin
  Input := 'http://' + StringOfChar(EURO_CHAR, REPEAT_COUNT) + ':' +
    StringOfChar(EURO_CHAR, REPEAT_COUNT) + '@example.com/';
  ExpectedUser := RepeatedText(ENCODED_EURO, REPEAT_COUNT);
  ExpectedPass := ExpectedUser;

  StartCountingAllocations;
  try
    Parsed := ParseURL(Input);
  finally
    Allocations := StopCountingAllocations;
    Bytes := CountedAllocationBytes;
  end;

  Expect<Boolean>(Parsed.IsValid).ToBe(True);
  Expect<string>(Parsed.Username).ToBe(ExpectedUser);
  Expect<string>(Parsed.Password).ToBe(ExpectedPass);
  ExpectLinearAllocations('long userinfo', Allocations, Bytes,
    Length(Parsed.Username) + Length(Parsed.Password));
end;

procedure TURLParserTests.TestManyTabsAndNewlinesRemoveInLinearWork;
var
  Input, Expected, Serialized: string;
  Parsed: TGocciaURLRecord;
  Allocations, Bytes: Int64;
begin
  Input := 'http://example.com/' + RepeatedText(#9'a'#10'b'#13, REPEAT_COUNT);
  Expected := 'http://example.com/' + RepeatedText('ab', REPEAT_COUNT);

  StartCountingAllocations;
  try
    Parsed := ParseURL(Input);
    Serialized := SerializeURL(Parsed);
  finally
    Allocations := StopCountingAllocations;
    Bytes := CountedAllocationBytes;
  end;

  Expect<Boolean>(Parsed.IsValid).ToBe(True);
  Expect<string>(Serialized).ToBe(Expected);
  ExpectLinearAllocations('many tabs and newlines', Allocations, Bytes,
    Length(Serialized));
end;

procedure TURLParserTests.TestSerializeManyPathSegmentsAllocatesOnce;
var
  Input, Expected, PathText: string;
  Parsed: TGocciaURLRecord;
  Allocations, Bytes: Int64;
begin
  Expected := RepeatedText('/a', REPEAT_COUNT);
  Input := 'http://example.com' + Expected;
  Parsed := ParseURL(Input);
  Expect<Boolean>(Parsed.IsValid).ToBe(True);

  StartCountingAllocations;
  try
    PathText := SerializePath(Parsed);
  finally
    Allocations := StopCountingAllocations;
    Bytes := CountedAllocationBytes;
  end;

  Expect<string>(PathText).ToBe(Expected);
  ExpectLinearAllocations('SerializePath many segments', Allocations, Bytes,
    Length(PathText), MAX_SERIALIZE_PATH_ALLOCATIONS);
end;

procedure TURLParserTests.TestParseFormEncodedLongValueDoesNotAllocatePerCharacter;
var
  Input, ExpectedValue: string;
  Names, Values: TArray<string>;
  Allocations, Bytes: Int64;
begin
  ExpectedValue := StringOfChar('v', FORM_VALUE_LENGTH);
  Input := 'k=' + ExpectedValue;

  StartCountingAllocations;
  try
    Expect<Boolean>(ParseFormEncoded(Input, Names, Values)).ToBe(True);
  finally
    Allocations := StopCountingAllocations;
    Bytes := CountedAllocationBytes;
  end;

  Expect<Integer>(Length(Names)).ToBe(1);
  Expect<string>(Names[0]).ToBe('k');
  Expect<string>(Values[0]).ToBe(ExpectedValue);
  ExpectLinearAllocations('ParseFormEncoded long value', Allocations, Bytes,
    Length(ExpectedValue));
end;

begin
  TestRunnerProgram.AddSuite(TURLParserTests.Create('URL parser'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
