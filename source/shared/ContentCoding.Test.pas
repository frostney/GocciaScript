program ContentCoding.Test;

{ The content codings and their decoders, on streams made by Node.js's zlib
  and Brotli. }

{$I Shared.inc}

uses
  SysUtils,

  BrotliDecoder,
  CompressedData,
  ContentCoding,
  Inflate,
  SHA256,
  TestingPascalLibrary;

const
  MAXIMUM = 1024 * 1024;
  TEXT = 'The world of information: a fetch reads a fetch reads a fetch.';
  TEXT_GZIP =
    '1f8b08000000000000030bc9485528cf2fca4951c84f53c8cc4bcb2fca4d2cc9' +
    'cccfb3524854484b2d49ce50284a4d4c29c6ced30300d6554e573e000000';
  TEXT_ZLIB =
    '789c0bc9485528cf2fca4951c84f53c8cc4bcb2fca4d2cc9cccfb3524854484b' +
    '2d49ce50284a4d4c29c6ced30300bdb215ec';
  TEXT_DEFLATE =
    '0bc9485528cf2fca4951c84f53c8cc4bcb2fca4d2cc9cccfb3524854484b2d49' +
    'ce50284a4d4c29c6ced30300';
  TEXT_BROTLI =
    '1b3d00f8454f96ea43b2aeb58f9b66431fa208364cc90744c887153a850e0ea2' +
    'f4d158318f06';
  { TEXT_GZIP, coded again as Brotli }
  TEXT_GZIP_BROTLI =
    '8b1e801f8b08000000000000030bc9485528cf2fca4951c84f53c8cc4bcb2fca' +
    '4d2cc9cccfb3524854484b2d49ce50284a4d4c29c6ced30300d6554e573e0000' +
    '0003';
  { DEFLATE data with a block of dynamic codes }
  DYNAMIC =
    '7552490ec3200cfc0a4fc00964790e55a3f690483de4ffaaf08c098eda0bd6cc' +
    '18ef65ffbc4b0eaf721c4572786c6719f59dc90da15497ce565586f0dcf6b383' +
    'd52c20177c1d1921a936415b61b2217a6aec992984b1b3a90a99291a528d71c4' +
    '12d3a00d448b8aac5e43282dc20ecd151613588198301aa2a91e778908b1a50d' +
    '55693fd5ab4594aaec8c0eff684a4eca25800429217da244ce6f946dfa7295b4' +
    '4e0868e8e82400b7a2a9add88ea55fceb52b37de0bded41becd696497232ec67' +
    'fd592d5c843ffc0dd9f8fba9b4a3d10f0b0f99801e1ef5a45f8f48f802';
  ONE_GZIP = '1f8b0800000000000003cbcf4b5500004961ac2304000000';
  { 100,000 zero bytes }
  ZEROS_BROTLI = '5b9f86817f02201e0b04b2fc0200';
  ZERO_COUNT = 100000;

type
  TDecoder = function(const AData: TBytes; const AMaximumOutput: Integer;
    const ACheck: TCompressedDataCheck = nil): TBytes;

  EStopped = class(Exception);

  TStopper = class
  public
    Calls: Integer;

    procedure Stop;
  end;

  TDecoderTests = class(TTestSuite)
  private
    procedure TestGzip;
    procedure TestGzipHeaderFields;
    procedure TestGzipMembers;
    procedure TestGzipChecks;
    procedure TestDeflate;
    procedure TestDynamicCodes;
    procedure TestBrotli;
    procedure TestBrotliDictionary;
    procedure TestTruncation;
    procedure TestDamage;
    procedure TestOutputLimit;
    procedure TestCheckStopsTheWork;
  public
    procedure SetupTests; override;
  end;

  TContentCodingTests = class(TTestSuite)
  private
    procedure TestEachCoding;
    procedure TestCodingsAreUndoneInReverse;
    procedure TestUnknownCodingLeavesTheBody;
    procedure TestEmptyBody;
    procedure TestTooManyCodings;
  public
    procedure SetupTests; override;
  end;

function FromHex(const AHex: string): TBytes;
var
  Index: Integer;
begin
  SetLength(Result, Length(AHex) div 2);
  for Index := 0 to High(Result) do
    Result[Index] := StrToInt('$' + Copy(AHex, Index * 2 + 1, 2));
end;

function AsText(const ABytes: TBytes): string;
var
  Index: Integer;
begin
  SetLength(Result, Length(ABytes));
  for Index := 0 to High(ABytes) do
    Result[Index + 1] := Chr(ABytes[Index]);
end;

{ The decoded text, or 'refused' for an ECompressedData. }
function Outcome(const ADecoder: TDecoder; const AData: TBytes): string;
begin
  try
    Result := AsText(ADecoder(AData, MAXIMUM));
  except
    on ECompressedData do
      Result := 'refused';
  end;
end;

procedure TStopper.Stop;
begin
  Inc(Calls);
  raise EStopped.Create('stopped');
end;

procedure TDecoderTests.SetupTests;
begin
  Test('gzip decodes', TestGzip);
  Test('gzip skips its header''s optional fields', TestGzipHeaderFields);
  Test('gzip decodes every member and ignores what follows the last',
    TestGzipMembers);
  Test('gzip and zlib refuse a wrong checksum or length', TestGzipChecks);
  Test('deflate decodes a zlib stream and bare DEFLATE data', TestDeflate);
  Test('DEFLATE decodes stored data and dynamic codes', TestDynamicCodes);
  Test('Brotli decodes', TestBrotli);
  Test('Brotli decodes words of its dictionary', TestBrotliDictionary);
  Test('data that ends early is refused, wherever it ends', TestTruncation);
  Test('data with any one bit changed decodes or is refused', TestDamage);
  Test('output past the limit is refused', TestOutputLimit);
  Test('the check stops a decoder at work', TestCheckStopsTheWork);
end;

procedure TDecoderTests.TestGzip;
begin
  Expect<string>(Outcome(DecodeGzip, FromHex(TEXT_GZIP))).ToBe(TEXT);
  Expect<string>(Outcome(DecodeGzip, FromHex(TEXT_ZLIB))).ToBe('refused');
end;

procedure TDecoderTests.TestGzipHeaderFields;
const
  { extra data, a name, a comment and a header checksum }
  ALL_FIELDS = '1f8b081f000000000003020041426e616d65006e6f74650013be' +
    'ab00008316dc8c01000000';
  WRONG_HEADER_CHECKSUM = '1f8b081f000000000003020041426e616d65006e6f74650014be' +
    'ab00008316dc8c01000000';
begin
  Expect<string>(Outcome(DecodeGzip, FromHex(ALL_FIELDS))).ToBe('x');
  Expect<string>(Outcome(DecodeGzip, FromHex(WRONG_HEADER_CHECKSUM)))
    .ToBe('refused');
end;

procedure TDecoderTests.TestGzipMembers;
begin
  Expect<string>(Outcome(DecodeGzip, FromHex(ONE_GZIP + TEXT_GZIP)))
    .ToBe('one ' + TEXT);
  Expect<string>(Outcome(DecodeGzip, FromHex(ONE_GZIP + '000000')))
    .ToBe('one ');
end;

procedure TDecoderTests.TestGzipChecks;
var
  Data: TBytes;
  FromEnd: Integer;
begin
  // the CRC-32, then the length
  for FromEnd := 1 to 8 do
  begin
    Data := FromHex(TEXT_GZIP);
    Data[Length(Data) - FromEnd] := Data[Length(Data) - FromEnd] xor 1;
    Expect<string>(Outcome(DecodeGzip, Data)).ToBe('refused');
  end;
  // the Adler-32
  for FromEnd := 1 to 4 do
  begin
    Data := FromHex(TEXT_ZLIB);
    Data[Length(Data) - FromEnd] := Data[Length(Data) - FromEnd] xor 1;
    Expect<string>(Outcome(DecodeDeflate, Data)).ToBe('refused');
  end;
end;

procedure TDecoderTests.TestDeflate;
begin
  Expect<string>(Outcome(DecodeDeflate, FromHex(TEXT_ZLIB))).ToBe(TEXT);
  Expect<string>(Outcome(DecodeDeflate, FromHex(TEXT_DEFLATE))).ToBe(TEXT);
end;

procedure TDecoderTests.TestDynamicCodes;
const
  STORED = '010600f9ff73746f726564';
  DYNAMIC_TEXT_SHA256 = 'fa38ef5744007c3d9e35147209f7e84f47d2f43dd15d658637a005f7186bcee4';
begin
  Expect<string>(Outcome(DecodeDeflate, FromHex(STORED))).ToBe('stored');
  Expect<string>(SHA256Hex(DecodeDeflate(FromHex(DYNAMIC), MAXIMUM)))
    .ToBe(DYNAMIC_TEXT_SHA256);
end;

procedure TDecoderTests.TestBrotli;
const
  EMPTY = '3b';
  { a meta-block of plain bytes }
  UNCOMPRESSED = '8b0580010203fafbfcfd0908076fde03';
  { compressed at quality 1 }
  FAST =
    '8b1e000080aaaaaaeaff74e5c349e1ae97b31e2e022a222002a02a02202a000a' +
    '07701f7ea489c40170265ccb043feb3052e1a15997da3326082abd0d25c46fd0' +
    '31';
var
  Data: TBytes;
  Index: Integer;
begin
  Expect<string>(Outcome(DecodeBrotli, FromHex(TEXT_BROTLI))).ToBe(TEXT);
  Expect<string>(Outcome(DecodeBrotli, FromHex(FAST))).ToBe(TEXT);
  Expect<string>(Outcome(DecodeBrotli, FromHex(EMPTY))).ToBe('');
  Expect<string>(Outcome(DecodeBrotli, FromHex(UNCOMPRESSED)))
    .ToBe(AsText(FromHex('010203fafbfcfd0908076fde')));
  Data := DecodeBrotli(FromHex(ZEROS_BROTLI), MAXIMUM);
  Expect<Integer>(Length(Data)).ToBe(ZERO_COUNT);
  for Index := 0 to High(Data) do
    if Data[Index] <> 0 then
      Fail('a byte is not zero');
end;

procedure TDecoderTests.TestBrotliDictionary;
begin
  Expect<string>(Outcome(DecodeBrotli,
    FromHex('1b4300f8a5417ca8d03430c20c238efec3137726928e19bc741b01')))
    .ToBe('<!DOCTYPE html><html lang="en"> The information about the ' +
      'government');
end;

procedure TDecoderTests.TestTruncation;

  procedure RefusedWhereverItEnds(const ADecoder: TDecoder;
    const AHex: string);
  var
    Data: TBytes;
    Kept: Integer;
  begin
    Data := FromHex(AHex);
    for Kept := 0 to High(Data) do
      Expect<string>(Outcome(ADecoder, Copy(Data, 0, Kept))).ToBe('refused');
  end;

begin
  RefusedWhereverItEnds(DecodeGzip, TEXT_GZIP);
  RefusedWhereverItEnds(DecodeDeflate, TEXT_ZLIB);
  RefusedWhereverItEnds(DecodeDeflate, TEXT_DEFLATE);
  RefusedWhereverItEnds(DecodeBrotli, TEXT_BROTLI);
end;

{ Any other exception, such as a range error in this build, fails the test. }
procedure TDecoderTests.TestDamage;

  procedure DecodesOrIsRefused(const ADecoder: TDecoder; const AHex: string);
  var
    Data: TBytes;
    Bit, Index: Integer;
  begin
    Data := FromHex(AHex);
    for Index := 0 to High(Data) do
      for Bit := 0 to 7 do
      begin
        Data[Index] := Data[Index] xor (1 shl Bit);
        Outcome(ADecoder, Data);
        Data[Index] := Data[Index] xor (1 shl Bit);
      end;
    Expect<Boolean>(Outcome(ADecoder, Data) <> 'refused').ToBe(True);
  end;

begin
  DecodesOrIsRefused(DecodeGzip, TEXT_GZIP);
  DecodesOrIsRefused(DecodeDeflate, TEXT_DEFLATE);
  DecodesOrIsRefused(DecodeDeflate, DYNAMIC);
  DecodesOrIsRefused(DecodeBrotli, TEXT_BROTLI);
  DecodesOrIsRefused(DecodeBrotli, TEXT_GZIP_BROTLI);
end;

procedure TDecoderTests.TestOutputLimit;

  procedure RefusedPast(const ADecoder: TDecoder; const AHex: string;
    const ALength: Integer);
  var
    Refused: Boolean;
  begin
    Expect<Integer>(Length(ADecoder(FromHex(AHex), ALength))).ToBe(ALength);
    Refused := False;
    try
      ADecoder(FromHex(AHex), ALength - 1);
    except
      on ECompressedDataTooLarge do
        Refused := True;
    end;
    Expect<Boolean>(Refused).ToBe(True);
  end;

begin
  RefusedPast(DecodeGzip, TEXT_GZIP, Length(TEXT));
  RefusedPast(DecodeDeflate, TEXT_ZLIB, Length(TEXT));
  RefusedPast(DecodeBrotli, TEXT_BROTLI, Length(TEXT));
  RefusedPast(DecodeBrotli, ZEROS_BROTLI, ZERO_COUNT);
end;

procedure TDecoderTests.TestCheckStopsTheWork;
const
  { 3,000,000 zero bytes: more than one COMPRESSED_DATA_WORK_SLICE }
  LONG_WORK = '9bbfc62df82700e2b14020cfb705';
var
  Stopped: Boolean;
  Stopper: TStopper;
begin
  Stopper := TStopper.Create;
  try
    Stopped := False;
    try
      DecodeBrotli(FromHex(LONG_WORK), High(Integer), Stopper.Stop);
    except
      on EStopped do
        Stopped := True;
    end;
    Expect<Boolean>(Stopped).ToBe(True);
    Expect<Integer>(Stopper.Calls).ToBe(1);
  finally
    Stopper.Free;
  end;
end;

procedure TContentCodingTests.SetupTests;
begin
  Test('gzip, x-gzip, deflate and br are undone, in any case',
    TestEachCoding);
  Test('a list of codings is undone from its end',
    TestCodingsAreUndoneInReverse);
  Test('a list with an unknown coding leaves the body as it came',
    TestUnknownCodingLeavesTheBody);
  Test('an empty body stays empty', TestEmptyBody);
  Test('more than five codings are refused', TestTooManyCodings);
end;

procedure TContentCodingTests.TestEachCoding;
begin
  Expect<string>(AsText(DecodeContentCodings('gzip', FromHex(TEXT_GZIP),
    MAXIMUM))).ToBe(TEXT);
  Expect<string>(AsText(DecodeContentCodings(' X-GZip ', FromHex(TEXT_GZIP),
    MAXIMUM))).ToBe(TEXT);
  Expect<string>(AsText(DecodeContentCodings('Deflate', FromHex(TEXT_ZLIB),
    MAXIMUM))).ToBe(TEXT);
  Expect<string>(AsText(DecodeContentCodings('br', FromHex(TEXT_BROTLI),
    MAXIMUM))).ToBe(TEXT);
  Expect<string>(AsText(DecodeContentCodings('', FromHex('6162'), MAXIMUM)))
    .ToBe('ab');
  Expect<string>(AsText(DecodeContentCodings('identity', FromHex('6162'),
    MAXIMUM))).ToBe('ab');
end;

procedure TContentCodingTests.TestCodingsAreUndoneInReverse;
var
  Refused: Boolean;
begin
  Expect<string>(AsText(DecodeContentCodings('gzip, ,br',
    FromHex(TEXT_GZIP_BROTLI), MAXIMUM))).ToBe(TEXT);
  Refused := False;
  try
    DecodeContentCodings('br, gzip', FromHex(TEXT_GZIP_BROTLI), MAXIMUM);
  except
    on ECompressedData do
      Refused := True;
  end;
  Expect<Boolean>(Refused).ToBe(True);
end;

procedure TContentCodingTests.TestUnknownCodingLeavesTheBody;
begin
  Expect<string>(AsText(DecodeContentCodings('zstd', FromHex('6162'),
    MAXIMUM))).ToBe('ab');
  Expect<string>(AsText(DecodeContentCodings('gzip, zstd', FromHex('6162'),
    MAXIMUM))).ToBe('ab');
end;

procedure TContentCodingTests.TestEmptyBody;
begin
  Expect<Integer>(Length(DecodeContentCodings('gzip', nil, MAXIMUM))).ToBe(0);
end;

procedure TContentCodingTests.TestTooManyCodings;
var
  Refused: Boolean;
begin
  Expect<string>(AsText(DecodeContentCodings(
    'gzip,identity,identity,identity,identity', FromHex(TEXT_GZIP),
    MAXIMUM))).ToBe(TEXT);
  Refused := False;
  try
    DecodeContentCodings('gzip,identity,identity,identity,identity,identity',
      FromHex(TEXT_GZIP), MAXIMUM);
  except
    on ECompressedData do
      Refused := True;
  end;
  Expect<Boolean>(Refused).ToBe(True);
end;

begin
  TestRunnerProgram.AddSuite(TDecoderTests.Create('Compressed data'));
  TestRunnerProgram.AddSuite(TContentCodingTests.Create('Content codings'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
