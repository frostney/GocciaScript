program HPACK.Test;

{ Header compression for HTTP/2, on the examples of RFC 7541 Appendix C and on
  blocks a server must not send. }

{$I Goccia.inc}

uses
  SysUtils,

  TestingPascalLibrary,

  HPACK,
  HTTPTypes;

const
  MAXIMUM = 64 * 1024;
  { SETTINGS_HEADER_TABLE_SIZE is 256 in Appendix C.5 and C.6: the same limit
    as a change of the table size. }
  LIMIT_TABLE_TO_256 = '3fe101';
  FIRST_RESPONSE = ':status: 302|cache-control: private|' +
    'date: Mon, 21 Oct 2013 20:13:21 GMT|location: https://www.example.com|';
  SECOND_RESPONSE = ':status: 307|cache-control: private|' +
    'date: Mon, 21 Oct 2013 20:13:21 GMT|location: https://www.example.com|';
  THIRD_RESPONSE = ':status: 200|cache-control: private|' +
    'date: Mon, 21 Oct 2013 20:13:22 GMT|location: https://www.example.com|' +
    'content-encoding: gzip|set-cookie: foo=ASDJKHQKBZXOQWEOPIUAXQWEOIU; ' +
    'max-age=3600; version=1|';
  REQUEST_START = ':method: GET|:scheme: http|:path: /|' +
    ':authority: www.example.com|';
  { A literal field named a whose Huffman value is every byte from 0 to 255,
    coded with the codes of RFC 7541 Appendix B }
  EVERY_BYTE =
    '000161ffc803' +
    'ffc7fffd8fffffe2fffffe3fffffe4fffffe5fffffe6fffffe7fffffe8ffffea' +
    'fffffff3fffffa7fffffabffffffdfffffebfffffecfffffedfffffeefffffef' +
    'ffffff0ffffff1ffffff2fffffffbfffffcffffffd3fffffd7fffffdbfffffdf' +
    'fffffe3fffffe7fffffebfffffed4fe3f9ffaffcabf1febfafefe7fdfd2cbb00' +
    '089969b71d79fb9f7fff20ffbff3ff50ddbd7f061c58f265cd9f469d5af66ddd' +
    'bf871e5f9cff7ff7fffc3ff9ffe45fff4719242cb34e6e9d68a6a3d7dac426de' +
    'fe3cfaf7fffbfe7ffbffdffffffcfffe6ffff4bfff9ffffa3fffd3ffff53fffd' +
    '5ffffb3fffeb7fffdaffffb7ffff73fffeeffffdeffffebffffbfffffd9ffffd' +
    'bfffebffffe0ffffeeffffc3ffff8bffff1ffffe4fffee7fffb1ffff97fffd9f' +
    'fffcdffff9fffffbffffdafffeeffff4ffffb7fffee7fffe8ffffd3fffdeffff' +
    'd5fffeeffffbdffffe1fffdfffff7fffff5ffffecffff07fff87fffe0ffff17f' +
    'ffedffff87ffff77fffeffffeaffff8bfffe3ffff93ffff87fffcbffff37ffff' +
    '1fffff83ffffe1fffebfffe3ffff3fffff2ffffa3ffffd9fffff17ffffc7ffff' +
    'f27ffffdefffffbffffff2fffff8fffffb7fff97fff8fffffe6fffffc1fffff8' +
    '7ffffe7fffffc5ffffe5fffe4ffff2fffffd1fffff4ffffffefffffe3fffffc9' +
    'fffff97fffb3ffffcffffb7fffcdffff4ffff9ffffd1ffffcffffeaffffaffff' +
    'fddffffeffffff4fffff5fffffabffffa7ffffd7fffff9bffffecfffffb7ffff' +
    'f3fffffe8fffffd3fffffabfffff5fffffff7ffffecfffffdbfffffbbfffff7f' +
    'fffff0fffffbbf';

type
  TDecoderTests = class(TTestSuite)
  private
    procedure TestLiterals;
    procedure TestRequests;
    procedure TestHuffmanRequests;
    procedure TestResponses;
    procedure TestHuffmanResponses;
    procedure TestEveryHuffmanCode;
    procedure TestHuffmanPadding;
    procedure TestTableSizes;
    procedure TestLargeEntryEmptiesTheTable;
    procedure TestTableHoldsManySmallEntries;
    procedure TestTableOrder;
    procedure TestWrongIndexes;
    procedure TestLongNumbers;
    procedure TestTruncation;
    procedure TestSizeLimit;
    procedure TestDamage;
  public
    procedure SetupTests; override;
  end;

  TEncoderTests = class(TTestSuite)
  private
    procedure TestStaticFields;
    procedure TestCredentials;
    procedure TestRoundTrip;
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

function ToHex(const ABytes: TBytes): string;
var
  Value: Byte;
begin
  Result := '';
  for Value in ABytes do
    Result := Result + LowerCase(IntToHex(Value, 2));
end;

function AsText(const AHeaders: THTTPHeaders): string;
var
  Header: THTTPHeader;
begin
  Result := '';
  for Header in AHeaders do
    Result := Result + Header.Name + ': ' + Header.Value + '|';
end;

{ The decoded fields, 'too large' or, for an EHPACKError, 'refused'. }
function Outcome(const ADecoder: THPACKDecoder; const ABlock: string;
  const AMaximumBytes: Integer = MAXIMUM): string;
var
  Headers: THTTPHeaders;
begin
  try
    if ADecoder.Decode(FromHex(ABlock), AMaximumBytes, Headers) then
      Result := AsText(Headers)
    else
      Result := AsText(Headers) + 'too large';
  except
    on EHPACKError do
      Result := 'refused';
  end;
end;

{ Outcome on a connection of its own. }
function OutcomeAlone(const ABlock: string;
  const AMaximumBytes: Integer = MAXIMUM): string;
var
  Decoder: THPACKDecoder;
begin
  Decoder := THPACKDecoder.Create;
  try
    Result := Outcome(Decoder, ABlock, AMaximumBytes);
  finally
    Decoder.Free;
  end;
end;

{ TDecoderTests }

procedure TDecoderTests.SetupTests;
begin
  Test('each literal field decodes (Appendix C.2)', TestLiterals);
  Test('one connection''s requests decode (Appendix C.3)', TestRequests);
  Test('its Huffman requests decode (Appendix C.4)', TestHuffmanRequests);
  Test('responses evict entries (Appendix C.5)', TestResponses);
  Test('Huffman responses evict entries (Appendix C.6)', TestHuffmanResponses);
  Test('every Huffman code decodes', TestEveryHuffmanCode);
  Test('wrong Huffman padding is refused', TestHuffmanPadding);
  Test('the table size changes only within its bounds', TestTableSizes);
  Test('an entry larger than the table empties it',
    TestLargeEntryEmptiesTheTable);
  Test('the table holds as many of the smallest entries as fit',
    TestTableHoldsManySmallEntries);
  Test('the table keeps its entries in order', TestTableOrder);
  Test('an index outside the tables is refused', TestWrongIndexes);
  Test('a number that never ends is refused', TestLongNumbers);
  Test('a block that ends early is refused, wherever it ends',
    TestTruncation);
  Test('fields past the size limit are left out', TestSizeLimit);
  Test('a block with any one bit changed decodes or is refused', TestDamage);
end;

procedure TDecoderTests.TestLiterals;
begin
  Expect<string>(OutcomeAlone(
    '400a637573746f6d2d6b65790d637573746f6d2d686561646572'))
    .ToBe('custom-key: custom-header|');
  Expect<string>(OutcomeAlone('040c2f73616d706c652f70617468'))
    .ToBe(':path: /sample/path|');
  Expect<string>(OutcomeAlone('100870617373776f726406736563726574'))
    .ToBe('password: secret|');
  Expect<string>(OutcomeAlone('82')).ToBe(':method: GET|');
end;

procedure TDecoderTests.TestRequests;
var
  Decoder: THPACKDecoder;
begin
  Decoder := THPACKDecoder.Create;
  try
    Expect<string>(Outcome(Decoder,
      '828684410f7777772e6578616d706c652e636f6d')).ToBe(REQUEST_START);
    Expect<string>(Outcome(Decoder, '828684be58086e6f2d6361636865'))
      .ToBe(REQUEST_START + 'cache-control: no-cache|');
    Expect<string>(Outcome(Decoder,
      '828785bf400a637573746f6d2d6b65790c637573746f6d2d76616c7565'))
      .ToBe(':method: GET|:scheme: https|:path: /index.html|' +
        ':authority: www.example.com|custom-key: custom-value|');
  finally
    Decoder.Free;
  end;
end;

procedure TDecoderTests.TestHuffmanRequests;
var
  Decoder: THPACKDecoder;
begin
  Decoder := THPACKDecoder.Create;
  try
    Expect<string>(Outcome(Decoder, '828684418cf1e3c2e5f23a6ba0ab90f4ff'))
      .ToBe(REQUEST_START);
    Expect<string>(Outcome(Decoder, '828684be5886a8eb10649cbf'))
      .ToBe(REQUEST_START + 'cache-control: no-cache|');
    Expect<string>(Outcome(Decoder,
      '828785bf408825a849e95ba97d7f8925a849e95bb8e8b4bf'))
      .ToBe(':method: GET|:scheme: https|:path: /index.html|' +
        ':authority: www.example.com|custom-key: custom-value|');
  finally
    Decoder.Free;
  end;
end;

procedure TDecoderTests.TestResponses;
var
  Decoder: THPACKDecoder;
begin
  Decoder := THPACKDecoder.Create;
  try
    Expect<string>(Outcome(Decoder, LIMIT_TABLE_TO_256 +
      '4803333032580770726976617465611d4d6f6e2c203231204f63742032303133' +
      '2032303a31333a323120474d546e1768747470733a2f2f7777772e6578616d70' +
      '6c652e636f6d')).ToBe(FIRST_RESPONSE);
    Expect<string>(Outcome(Decoder, '4803333037c1c0bf'))
      .ToBe(SECOND_RESPONSE);
    Expect<string>(Outcome(Decoder,
      '88c1611d4d6f6e2c203231204f637420323031332032303a31333a323220474d' +
      '54c05a04677a69707738666f6f3d4153444a4b48514b425a584f5157454f5049' +
      '5541585157454f49553b206d61782d6167653d333630303b2076657273696f6e' +
      '3d31')).ToBe(THIRD_RESPONSE);
    { The third response left three entries. }
    Expect<string>(Outcome(Decoder, 'c0'))
      .ToBe('date: Mon, 21 Oct 2013 20:13:22 GMT|');
    Expect<string>(Outcome(Decoder, 'c1')).ToBe('refused');
  finally
    Decoder.Free;
  end;
end;

procedure TDecoderTests.TestHuffmanResponses;
var
  Decoder: THPACKDecoder;
begin
  Decoder := THPACKDecoder.Create;
  try
    Expect<string>(Outcome(Decoder, LIMIT_TABLE_TO_256 +
      '488264025885aec3771a4b6196d07abe941054d444a8200595040b8166e082a6' +
      '2d1bff6e919d29ad171863c78f0b97c8e9ae82ae43d3')).ToBe(FIRST_RESPONSE);
    Expect<string>(Outcome(Decoder, '4883640effc1c0bf'))
      .ToBe(SECOND_RESPONSE);
    Expect<string>(Outcome(Decoder,
      '88c16196d07abe941054d444a8200595040b8166e084a62d1bffc05a839bd9ab' +
      '77ad94e7821dd7f2e6c7b335dfdfcd5b3960d5af27087f3672c1ab270fb5291f' +
      '9587316065c003ed4ee5b1063d5007')).ToBe(THIRD_RESPONSE);
  finally
    Decoder.Free;
  end;
end;

procedure TDecoderTests.TestEveryHuffmanCode;
var
  Code: Integer;
  Expected: string;
begin
  Expected := '';
  for Code := 0 to 255 do
    Expected := Expected + Char(Code);
  Expect<string>(OutcomeAlone(EVERY_BYTE)).ToBe('a: ' + Expected + '|');
end;

procedure TDecoderTests.TestHuffmanPadding;
begin
  { 0 is 00000, then 111 }
  Expect<string>(OutcomeAlone('0001618107')).ToBe('a: 0|');
  { padding with a zero in it }
  Expect<string>(OutcomeAlone('0001618106')).ToBe('refused');
  { eight bits of padding }
  Expect<string>(OutcomeAlone('0001618207ff')).ToBe('refused');
  { the end-of-string code itself, 30 ones }
  Expect<string>(OutcomeAlone('00016184ffffffff')).ToBe('refused');
  Expect<string>(OutcomeAlone('00016180')).ToBe('a: |');
end;

procedure TDecoderTests.TestTableSizes;
var
  Decoder: THPACKDecoder;
begin
  { 4096, the size the client allows, and 4097 }
  Expect<string>(OutcomeAlone('3fe11f82')).ToBe(':method: GET|');
  Expect<string>(OutcomeAlone('3fe21f82')).ToBe('refused');
  { a change after a field }
  Expect<string>(OutcomeAlone('8220')).ToBe('refused');
  Decoder := THPACKDecoder.Create;
  try
    Expect<string>(Outcome(Decoder, '4001610162')).ToBe('a: b|');
    Expect<string>(Outcome(Decoder, 'be')).ToBe('a: b|');
    { 0 empties the table; two changes may come together }
    Expect<string>(Outcome(Decoder, '203fe11f82')).ToBe(':method: GET|');
    Expect<string>(Outcome(Decoder, 'be')).ToBe('refused');
  finally
    Decoder.Free;
  end;
end;

procedure TDecoderTests.TestLargeEntryEmptiesTheTable;
var
  Decoder: THPACKDecoder;
begin
  Decoder := THPACKDecoder.Create;
  try
    { A limit of 34: a field of one-letter name and value fits exactly. }
    Expect<string>(Outcome(Decoder, '3f034001610162')).ToBe('a: b|');
    Expect<string>(Outcome(Decoder, 'be')).ToBe('a: b|');
    Expect<string>(Outcome(Decoder, '400161026263')).ToBe('a: bc|');
    Expect<string>(Outcome(Decoder, 'be')).ToBe('refused');
  finally
    Decoder.Free;
  end;
end;

procedure TDecoderTests.TestTableHoldsManySmallEntries;
const
  { Fields with an empty name and value count 32 bytes each. }
  EMPTY_FIELD = '400000';
var
  Block: string;
  Index: Integer;
begin
  Block := '';
  for Index := 1 to 200 do
    Block := Block + EMPTY_FIELD;
  { the 128 that fit are entries 62 to 189 }
  Expect<Boolean>(OutcomeAlone(Block + 'ff3e') <> 'refused').ToBe(True);
  Expect<string>(OutcomeAlone(Block + 'ff3f')).ToBe('refused');
end;

{ 200 entries of 33 bytes, whose values count up from 1. }
procedure TDecoderTests.TestTableOrder;
var
  Block: string;
  Decoder: THPACKDecoder;
  Index: Integer;
begin
  Block := '';
  for Index := 1 to 200 do
    Block := Block + '400001' + LowerCase(IntToHex(Index, 2));
  Decoder := THPACKDecoder.Create;
  try
    Outcome(Decoder, Block);
    { the 124 that fit are entries 62, the last one, to 185 }
    Expect<string>(Outcome(Decoder, 'be')).ToBe(': ' + Char(200) + '|');
    Expect<string>(Outcome(Decoder, 'ff00')).ToBe(': ' + Char(135) + '|');
    Expect<string>(Outcome(Decoder, 'ff3a')).ToBe(': ' + Char(77) + '|');
    Expect<string>(Outcome(Decoder, 'ff3b')).ToBe('refused');
  finally
    Decoder.Free;
  end;
end;

procedure TDecoderTests.TestWrongIndexes;
begin
  Expect<string>(OutcomeAlone('80')).ToBe('refused');
  Expect<string>(OutcomeAlone('bd')).ToBe('www-authenticate: |');
  Expect<string>(OutcomeAlone('be')).ToBe('refused');
  { a literal whose name is entry 62 }
  Expect<string>(OutcomeAlone('7e0162')).ToBe('refused');
  Expect<string>(OutcomeAlone('0f2f0162')).ToBe('refused');
end;

procedure TDecoderTests.TestLongNumbers;
begin
  { a table size of 31 with four bytes after the first, and with five }
  Expect<string>(OutcomeAlone('3f8080800082')).ToBe(':method: GET|');
  Expect<string>(OutcomeAlone('3f808080800082')).ToBe('refused');
  Expect<string>(OutcomeAlone('ff8080808080808000')).ToBe('refused');
  Expect<string>(OutcomeAlone('ffffffffffffffffffff7f')).ToBe('refused');
  { a string longer than the block }
  Expect<string>(OutcomeAlone('0001617fffffff7f62')).ToBe('refused');
end;

procedure TDecoderTests.TestTruncation;
const
  BLOCK = '400a637573746f6d2d6b65790d637573746f6d2d686561646572';
var
  Size: Integer;
begin
  for Size := 1 to Length(BLOCK) div 2 - 1 do
    Expect<string>(OutcomeAlone(Copy(BLOCK, 1, Size * 2))).ToBe('refused');
end;

procedure TDecoderTests.TestSizeLimit;
var
  Decoder: THPACKDecoder;
begin
  { :method: GET counts 42 }
  Expect<string>(OutcomeAlone('8282', 84))
    .ToBe(':method: GET|:method: GET|');
  Expect<string>(OutcomeAlone('8282', 83)).ToBe('too large');
  { what comes after it is still read: entries, and what breaks the format }
  Decoder := THPACKDecoder.Create;
  try
    Expect<string>(Outcome(Decoder, '828240016101624001630164', 83))
      .ToBe('too large');
    Expect<string>(Outcome(Decoder, 'bebf')).ToBe('c: d|a: b|');
    Expect<string>(Outcome(Decoder, '828280', 83)).ToBe('refused');
  finally
    Decoder.Free;
  end;
end;

procedure TDecoderTests.TestDamage;
const
  BLOCK =
    '488264025885aec3771a4b6196d07abe941054d444a8200595040b8166e082a6' +
    '2d1bff6e919d29ad171863c78f0b97c8e9ae82ae43d3';
var
  Bit, Finished: Integer;
  Damaged: TBytes;
begin
  Finished := 0;
  for Bit := 0 to Length(BLOCK) * 4 - 1 do
  begin
    Damaged := FromHex(BLOCK);
    Damaged[Bit div 8] := Damaged[Bit div 8] xor (1 shl (Bit mod 8));
    if OutcomeAlone(ToHex(Damaged)) <> '' then
      Inc(Finished);
  end;
  Expect<Integer>(Finished).ToBe(Length(BLOCK) * 4);
end;

{ TEncoderTests }

procedure TEncoderTests.SetupTests;
begin
  Test('a field of the static table takes one byte', TestStaticFields);
  Test('a credential is marked never to be indexed', TestCredentials);
  Test('what is encoded decodes to the same fields', TestRoundTrip);
end;

function Header(const AName, AValue: string): THTTPHeader;
begin
  Result.Name := AName;
  Result.Value := AValue;
end;

procedure TEncoderTests.TestStaticFields;
begin
  Expect<string>(ToHex(EncodeHPACK(THTTPHeaders.Create(
    Header(':method', 'GET'), Header(':scheme', 'https'),
    Header(':path', '/'), Header(':authority', 'a')))))
    .ToBe('828784010161');
end;

procedure TEncoderTests.TestCredentials;
begin
  { authorization is entry 23, cookie 32, x-a none }
  Expect<string>(ToHex(EncodeHPACK(THTTPHeaders.Create(
    Header('authorization', 'b'), Header('cookie', 'c'),
    Header('x-a', 'd'))))).ToBe('1f0801621f1101630003782d610164');
end;

procedure TEncoderTests.TestRoundTrip;
var
  Headers: THTTPHeaders;
  Size: Integer;
begin
  Headers := THTTPHeaders.Create(Header(':method', 'PATCH'),
    Header(':path', '/a?b=c'), Header('content-type', 'text/plain'),
    Header('x-empty', ''), Header('x-byte', #$FF#$80));
  Expect<string>(OutcomeAlone(ToHex(EncodeHPACK(Headers))))
    .ToBe(AsText(Headers));
  { lengths on both sides of where a number takes another byte }
  for Size := 125 to 129 do
  begin
    Headers := THTTPHeaders.Create(Header('x-long', StringOfChar('v', Size)));
    Expect<string>(OutcomeAlone(ToHex(EncodeHPACK(Headers))))
      .ToBe(AsText(Headers));
  end;
  Headers := THTTPHeaders.Create(Header('x-long', StringOfChar('v', 20000)));
  Expect<string>(OutcomeAlone(ToHex(EncodeHPACK(Headers))))
    .ToBe(AsText(Headers));
end;

begin
  TestRunnerProgram.AddSuite(TDecoderTests.Create('HPACK decoder'));
  TestRunnerProgram.AddSuite(TEncoderTests.Create('HPACK encoder'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
