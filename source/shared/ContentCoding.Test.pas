program ContentCoding.Test;

{ The content codings and their decoders, on streams made by Node.js's zlib
  and Brotli. }

{$I Goccia.inc}

uses
  SysUtils,

  BrotliDecoder,
  CompressedData,
  ContentCoding,
  Inflate,
  TestingPascalLibrary,

  Goccia.SHA256;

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
  { gzip data with extra data, a name, a comment and a header checksum }
  GZIP_ALL_FIELDS = '1f8b081f000000000003020041426e616d65006e6f74650013be' +
    'ab00008316dc8c01000000';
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
    procedure TestFixedCodesAreBuiltOnce;
    procedure TestWrongDeflateData;
    procedure TestBrotli;
    procedure TestBrotliDictionary;
    procedure TestBrotliBlocks;
    procedure TestWrongBrotliData;
    procedure TestTruncation;
    procedure TestDamage;
    procedure TestOutputLimit;
    procedure TestCheckStopsTheWork;
    procedure TestEmptyBlocksAreWork;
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

{ Expects ADecoder to refuse the bytes AHex writes, and to say why. }
procedure RefusedFor(const ADecoder: TDecoder; const AHex, AReason: string);
var
  Reason: string;
begin
  Reason := 'decoded';
  try
    ADecoder(FromHex(AHex), MAXIMUM);
  except
    on E: ECompressedData do
      Reason := E.Message;
  end;
  Expect<string>(Reason).ToBe(AReason);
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
  Test('many short blocks of fixed codes are little work',
    TestFixedCodesAreBuiltOnce);
  Test('DEFLATE and gzip data that breaks a rule is refused for it',
    TestWrongDeflateData);
  Test('Brotli decodes', TestBrotli);
  Test('Brotli decodes words of its dictionary', TestBrotliDictionary);
  Test('Brotli decodes blocks of several kinds past its window',
    TestBrotliBlocks);
  Test('Brotli data that breaks a rule is refused for it',
    TestWrongBrotliData);
  Test('data that ends early is refused, wherever it ends', TestTruncation);
  Test('data with any one bit changed decodes or is refused', TestDamage);
  Test('output past the limit is refused', TestOutputLimit);
  Test('the check stops a decoder at work', TestCheckStopsTheWork);
  Test('the check stops a decoder that only reads empty blocks',
    TestEmptyBlocksAreWork);
end;

procedure TDecoderTests.TestGzip;
begin
  Expect<string>(Outcome(DecodeGzip, FromHex(TEXT_GZIP))).ToBe(TEXT);
  Expect<string>(Outcome(DecodeGzip, FromHex(TEXT_ZLIB))).ToBe('refused');
end;

procedure TDecoderTests.TestGzipHeaderFields;
const
  WRONG_HEADER_CHECKSUM = '1f8b081f000000000003020041426e616d65006e6f74650014be' +
    'ab00008316dc8c01000000';
begin
  Expect<string>(Outcome(DecodeGzip, FromHex(GZIP_ALL_FIELDS))).ToBe('x');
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

{ The check of a decoder at work is never due: a table built for every block
  would take a hundred times the work after which it is. }
procedure TDecoderTests.TestFixedCodesAreBuiltOnce;
const
  { four empty blocks of ten bits, then an empty last one }
  EMPTY_BLOCKS = '0208208000';
  EMPTY_LAST_BLOCK = '0300';
  REPEATS = 50000;
  { blocks of fixed, dynamic, fixed and again fixed codes }
  FIXED_AND_DYNAMIC =
    '4acbac484d51c8cf4bd55300000000ffff2cd1390ac4501043c12bf5bedcc7b9' +
    'c1c95c7fa0a5c40207c5e7f5effd1eb9efeade8ecf6d67df56d76d6e62356ec3' +
    'fdd6d36eadf556179e0a3c03b7016e0a5c0fb8167065e032c04581f301674b4e' +
    'e1a9c34b70dbe066c18d826b0757092e1b5c0cb810706ee02ce069d103076ccd' +
    'f813589730d132d1305133513151325130113c55780e6e539868998897105ec2' +
    '78894826e2e38697105ec2f40f0000ffff52480347714979be1e000000ffff1a' +
    '8de16119c38a00000000ffff0300';
  FIXED_AND_DYNAMIC_SHA256 =
    '27873f8c185904b4c62c13940fc4c26cc64dc1d526ad1e00f9407d9f09758210';
var
  Blocks, Data: TBytes;
  Index: Integer;
  Stopper: TStopper;
begin
  Blocks := FromHex(EMPTY_BLOCKS);
  Data := nil;
  SetLength(Data, REPEATS * Length(Blocks));
  for Index := 0 to High(Data) do
    Data[Index] := Blocks[Index mod Length(Blocks)];
  Data := Concat(Data, FromHex(EMPTY_LAST_BLOCK));
  Stopper := TStopper.Create;
  try
    Expect<Integer>(Length(DecodeDeflate(Data, MAXIMUM, Stopper.Stop)))
      .ToBe(0);
  finally
    Stopper.Free;
  end;
  Expect<string>(SHA256Hex(DecodeDeflate(FromHex(FIXED_AND_DYNAMIC),
    MAXIMUM))).ToBe(FIXED_AND_DYNAMIC_SHA256);
end;

{ Node.js's zlib refuses each for the same reason. }
procedure TDecoderTests.TestWrongDeflateData;
begin
  { 287 literal codes }
  RefusedFor(DecodeDeflate, 'f5e00509000000002000',
    'a block has too many codes');
  { 31 distance codes }
  RefusedFor(DecodeDeflate, '05fe0509000000002000',
    'a block has too many codes');
  { three codes of one bit }
  RefusedFor(DecodeDeflate, '05e00104000000401000',
    'a prefix code is malformed');
  { a code length code that is not whole }
  RefusedFor(DecodeDeflate, '05e00108000000002000',
    'a prefix code is malformed');
  { a repeat before any length }
  RefusedFor(DecodeDeflate, '05e00509000000002004',
    'a repeated code length has nothing to repeat');
  { 276 lengths of 258 }
  RefusedFor(DecodeDeflate, '05e005090000000020fcff0f',
    'a block has too many code lengths');
  { a code without its end }
  RefusedFor(DecodeDeflate, '05e005090000000020e8ffd500',
    'a block''s code has no end');
  { three literals of one bit }
  RefusedFor(DecodeDeflate, '05e005090000000020e8ffd302',
    'a prefix code is malformed');
  { literals that leave codes over }
  RefusedFor(DecodeDeflate, '05e001090000008020f47fb500',
    'a prefix code is malformed');
  { a distance without a code }
  RefusedFor(DecodeDeflate, '0de001090000008020f47fb5d901',
    'a code has no symbol');
  { length code 286 }
  RefusedFor(DecodeDeflate, '4b1c03',
    'a length code is out of range');
  { distance code 30 }
  RefusedFor(DecodeDeflate, '4b043e',
    'a distance code is out of range');
  { a distance of 2 after one byte }
  RefusedFor(DecodeDeflate, '4b044200',
    'a distance reaches back past the start');
  { a stored length and its complement differ }
  RefusedFor(DecodeDeflate, '010100ffff61',
    'a stored block''s length is malformed');
  { block type 3 }
  RefusedFor(DecodeDeflate, '07',
    'a block''s type is unknown');
  { a preset dictionary }
  RefusedFor(DecodeDeflate, '78200000000000000000',
    'the data needs a preset dictionary');
  { a reserved flag }
  RefusedFor(DecodeGzip, '1f8b08200000000000004b040043beb7e801000000',
    'the gzip header is malformed');
  { an extra field past the end }
  RefusedFor(DecodeGzip, '1f8b0804000000000000ffff4b040043beb7e801000000',
    'the data ends too early');
  { a distance into the member before }
  RefusedFor(DecodeGzip, '1f8b08000000000000004b040043beb7e8010000001f8b0800000000000000' +
    '0302002d7307f003000000',
    'a distance reaches back past the start');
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

{ Text of five kinds in turns, coded with a window of 1,008 bytes: four codes
  for its literals and two for its commands, chosen by block, contexts that
  share codes, and dictionary words past the window. }
procedure TDecoderTests.TestBrotliBlocks;
const
  BLOCKS =
    'a110f6981914360e9032eb5194cc4111a03a17ec580953977ccc0bba4245017a' +
    '38aef7a4b08d485358591d26064235d02c9a397b9b942f2d0ae96a641c467732' +
    'cb170abf43e99be54fe057a5aeb2188bf2680bf0cf779fea1f4b17a162d1429c' +
    '39f3bb6f1ed1dc7feecb4aad68b1142fcba66b281ddaf163b7422088bf7e5305' +
    '89248a2aa55228815509cd6abdb059ad518e00a252aac1a6f3078dba93441c13' +
    'ddf06103719a539af69254d2a8c8113602ec48e8238da0be9b7549969254d6c9' +
    'a37c79eedc29b9fb68192198a0c310071ef14c65349e9b14ca18060e0daef010' +
    '6a06430f24a841fcb9c82d8b3da9f3fbecea715835c65ba03edf87e072908aaa' +
    '41403f804e376c84c8c72e739a0cf2c365e3c3df80e3b13200df2d6d2cefd1f0' +
    'a1aefe00e787d3ce439d12ce0649490a85106e6bf013319a804713a29f2fb11f' +
    'd0f4f9bba3bf8d7d365c506a1bfc0798fbc6393edbafdb758e776dd6751e6bad' +
    '6f7efff1ee8d75cce19e73afefb9ded671fda36bdef37be7f9b87e5868b0811e' +
    'e2c035ec212abe38260844c5011bf8fb57cf7e5cf7beadb5bd1b2ef420aac307' +
    '047c808ba67217eba571d326ce35ecd59ca96b88d28bfd4162ce6890b80e6013' +
    'f3496bd1cdbd92b972535890b9ae07f249e746d5533a1f794e55ad287fd0531c' +
    '16b6ae622cc51fd7aafee69a6b358616cf6b5c37b089d7363a9aca979aef14cb' +
    '5dab8e967273f3aa7cc7b122efe019dbc473a07c180ec44a6bc8f98bf318d7a5' +
    'b2475fd85a82283ecc512ab88e6b1a71a3ab3ed738629ef11a337af40d3e717c' +
    'aaa9dca9da9daba8bcc7b58e6b851b73fb9e8aa42e275b51870f43d47395f614' +
    '49ddda5767ed752f4a309f1617edec4c1eb93dc4b25df7715769e8b3c18f0a0a' +
    '84a93b35ce015c623613eb7e3dd2fab77169a5f7aa8d8c760de4ea5c6bde7ab4' +
    '4bb44a2b3e20cb1bf2044a0da507435d6deb1c5a916c7ba6ddeeaf2cd73b3fae' +
    'acbd37a0a0d85e2774d629de59f6af114670a029156140fb4bc1c04785756e1f' +
    'e27f6687dc218ce0f3e66c2c2d503ba0ca1ef1df7e877d3c81594f09b6308276' +
    '13ed750b22df3567cb0effd29880d59dc957aacc7307edaa102219b71dedb5ac' +
    'e217dba574be4c526a7d8e092c17d9e780f6b39b0ad543dc9a48368e09d4b409' +
    '23e0e46b524607fde3cbb1d53b676a19e990b87067d5eaaf35512a4fb06c1afd' +
    'b875a1da2b825652a358fb56c967e6742ed297c4758f9170333d131d76528d56' +
    '72cf22ab48549b0414976b4904479ce8490b633dd082b0f6ed2a698f2939b875' +
    '2290c4b8780ce5baf589332ef16beb1eeae2ac61df79cd97a2e56d3fb02f146d' +
    '24ba2f449fa4c4e9c3d67f4a826aae7c0b01c87592242ac0bd6e7d1a1de044c5' +
    '6bbe7e175fac35d8d4a3b6f9a5fa514921aeb627485fb210b56b66c5b575afc2' +
    '851c10b851f6378e049185ac360edf86aaccf1f2feb055777d4edb65a2cd745a' +
    '21d533ea85e28f835494dc38cb7615e25a7c8721140f7c4ee101030a86c70276' +
    '189a124da064d85ddb6f11368b88787483afd500f7e5e45e950696bb35b4609a' +
    'a2041d30e0901ebc354d4ba2a9ea1232c695e83fa36cb23d277ea0a3992c247f' +
    '27f672f63f8482ff16fa7727';
  BLOCKS_LENGTH = 7875;
  BLOCKS_SHA256 =
    '7b3efa3713efedae6ae3cae09d868a17fab8a41812539a8f59aed4e372448825';
var
  Data: TBytes;
begin
  Data := DecodeBrotli(FromHex(BLOCKS), MAXIMUM);
  Expect<Integer>(Length(Data)).ToBe(BLOCKS_LENGTH);
  Expect<string>(SHA256Hex(Data)).ToBe(BLOCKS_SHA256);
end;

{ Node.js's Brotli refuses each for the same reason. }
procedure TDecoderTests.TestWrongBrotliData;
begin
  { a window of the large format }
  RefusedFor(DecodeBrotli, '9101',
    'the window size is not one the format has');
  { bits set after the end }
  RefusedFor(DecodeBrotli, 'fe',
    'a reserved bit is set');
  { metadata with its reserved bit }
  RefusedFor(DecodeBrotli, '1c',
    'a reserved bit is set');
  { metadata with a needless length byte }
  RefusedFor(DecodeBrotli, '4c0000',
    'a length has a needless byte');
  { metadata with bits set before it }
  RefusedFor(DecodeBrotli, '8c03',
    'a reserved bit is set');
  { a needless digit }
  RefusedFor(DecodeBrotli, '140000',
    'a length has a needless digit');
  { uncompressed data with bits set before it }
  RefusedFor(DecodeBrotli, '0000f061',
    'a reserved bit is set');
  { command 704 in a simple code }
  RefusedFor(DecodeBrotli, '020000004458000b',
    'a simple code names a wrong symbol');
  { a symbol twice in a simple code }
  RefusedFor(DecodeBrotli, '02000000545818',
    'a simple code names a wrong symbol');
  { zeros past the alphabet }
  RefusedFor(DecodeBrotli, '020000000000070000fcffff03',
    'a code has too many code lengths');
  { a code that leaves codes over }
  RefusedFor(DecodeBrotli, '0200000070009cea04',
    'a prefix code is malformed');
  { a context map of 65 entries }
  RefusedFor(DecodeBrotli, '02000000b1c201',
    'a context map is too long');
  { a distance of 0 }
  RefusedFor(DecodeBrotli, '02010000445820520412',
    'a distance is not positive');
  { a dictionary word of 2 bytes }
  RefusedFor(DecodeBrotli, '020100004458201224000000',
    'the dictionary has no words of that length');
  { a dictionary transform that is none }
  RefusedFor(DecodeBrotli, '0201000044582812ffffff3f',
    'a dictionary word is out of range');
  { two literals in a meta-block of one byte }
  RefusedFor(DecodeBrotli, '020000004458401000',
    'a meta-block is longer than it says');
  { a copy past its meta-block }
  RefusedFor(DecodeBrotli, '220000004458201208',
    'a meta-block is longer than it says');
  { a dictionary word past its meta-block }
  RefusedFor(DecodeBrotli, '420000004458281250',
    'a meta-block is longer than it says');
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
  RefusedWhereverItEnds(DecodeGzip, GZIP_ALL_FIELDS);
  RefusedWhereverItEnds(DecodeDeflate, TEXT_ZLIB);
  RefusedWhereverItEnds(DecodeDeflate, TEXT_DEFLATE);
  RefusedWhereverItEnds(DecodeBrotli, TEXT_BROTLI);
end;

{ Any other exception fails the test, such as the range error a wrong index
  raises in a development build. }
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

procedure TDecoderTests.TestEmptyBlocksAreWork;
const
  EMPTY_STORED_BLOCK: array[0..4] of Byte = (0, 0, 0, $FF, $FF);
var
  Data: TBytes;
  Index: Integer;
  Stopped: Boolean;
  Stopper: TStopper;
begin
  Data := nil;
  SetLength(Data, COMPRESSED_DATA_WORK_SLICE * Length(EMPTY_STORED_BLOCK));
  for Index := 0 to High(Data) do
    Data[Index] := EMPTY_STORED_BLOCK[Index mod Length(EMPTY_STORED_BLOCK)];
  Stopped := False;
  Stopper := TStopper.Create;
  try
    try
      DecodeDeflate(Data, MAXIMUM, Stopper.Stop);
    except
      on EStopped do
        Stopped := True;
    end;
  finally
    Stopper.Free;
  end;
  Expect<Boolean>(Stopped).ToBe(True);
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
