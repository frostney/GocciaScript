unit HTTPClient.HPACK;

{ Header compression for HTTP/2 (RFC 7541). Header names and values hold one
  byte per character, as HTTPClient.Types' do. The blocks come from a server: every
  length is checked before it is used, and both the decoder's table and a
  block's decoded size are bounded. }

{$I Shared.inc}

interface

uses
  SysUtils,

  HTTPClient.Types;

const
  { SETTINGS_HEADER_TABLE_SIZE's initial value, which the client keeps. }
  HPACK_TABLE_BYTES = 4096;
  { What an entry counts for beyond its name and value (RFC 7541 section 4.1),
    in the table and in a header list's size alike. }
  HPACK_ENTRY_OVERHEAD = 32;

type
  { The block breaks the format. What it did to the table is unknown, so the
    connection cannot go on. }
  EHPACKError = class(Exception);

  { Undoes one connection's header blocks, in the order they came. }
  THPACKDecoder = class
  private const
    ENTRIES_MAXIMUM = HPACK_TABLE_BYTES div HPACK_ENTRY_OVERHEAD;
  private
    { A ring: FNewest is the last entry added. }
    FEntries: array[0..ENTRIES_MAXIMUM - 1] of THTTPHeader;
    FNewest, FCount: Integer;
    FBytes, FLimit: Integer;
    FBlock: TBytes;
    FPosition: Integer;
    procedure Evict(const ALimit: Integer);
    procedure Add(const AHeader: THTTPHeader);
    function Entry(const AIndex: Integer): THTTPHeader;
    function ReadInteger(const APrefixBits: Integer): Integer;
    function ReadString: string;
    function ReadLiteral(const APrefixBits: Integer): THTTPHeader;
  public
    constructor Create;

    { AHeaders: the block's fields in order. False, and no fields, when the
      sum of every field's name, value and HPACK_ENTRY_OVERHEAD is more than
      AMaximumBytes; the table is right for the next block all the same. }
    function Decode(const ABlock: TBytes; const AMaximumBytes: Integer;
      out AHeaders: THTTPHeaders): Boolean;
  end;

{ AHeaders, whose names are lower case, as one block that adds nothing to the
  peer's table, so an encoder has no state and no field of one request can be
  guessed from another's size. A credential is marked never to be indexed by a
  proxy either (RFC 7541 section 7.1.3). }
function EncodeHPACK(const AHeaders: THTTPHeaders): TBytes;

implementation

const
  // RFC 7541 section 6: how a field's first byte starts, and the bits of the
  // number it holds
  INDEXED_FLAG = $80;
  INDEXED_PREFIX_BITS = 7;
  ADDED_FLAG = $40;
  ADDED_PREFIX_BITS = 6;
  TABLE_SIZE_FLAG = $20;
  TABLE_SIZE_PREFIX_BITS = 5;
  NEVER_INDEXED_FLAG = $10;
  LITERAL_PREFIX_BITS = 4;
  // section 5
  HUFFMAN_FLAG = $80;
  LENGTH_PREFIX_BITS = 7;
  CONTINUATION_FLAG = $80;
  CONTINUATION_BITS = 7;
  CONTINUATION_MASK = $7F;

type
  TStaticEntry = record
    Name: string;
    Value: string;
  end;

const
  STATIC_ENTRY_COUNT = 61;

  // RFC 7541 Appendix A
  STATIC_TABLE: array[1..STATIC_ENTRY_COUNT] of TStaticEntry = (
    (Name: ':authority'; Value: ''),
    (Name: ':method'; Value: 'GET'),
    (Name: ':method'; Value: 'POST'),
    (Name: ':path'; Value: '/'),
    (Name: ':path'; Value: '/index.html'),
    (Name: ':scheme'; Value: 'http'),
    (Name: ':scheme'; Value: 'https'),
    (Name: ':status'; Value: '200'),
    (Name: ':status'; Value: '204'),
    (Name: ':status'; Value: '206'),
    (Name: ':status'; Value: '304'),
    (Name: ':status'; Value: '400'),
    (Name: ':status'; Value: '404'),
    (Name: ':status'; Value: '500'),
    (Name: 'accept-charset'; Value: ''),
    (Name: 'accept-encoding'; Value: 'gzip, deflate'),
    (Name: 'accept-language'; Value: ''),
    (Name: 'accept-ranges'; Value: ''),
    (Name: 'accept'; Value: ''),
    (Name: 'access-control-allow-origin'; Value: ''),
    (Name: 'age'; Value: ''),
    (Name: 'allow'; Value: ''),
    (Name: 'authorization'; Value: ''),
    (Name: 'cache-control'; Value: ''),
    (Name: 'content-disposition'; Value: ''),
    (Name: 'content-encoding'; Value: ''),
    (Name: 'content-language'; Value: ''),
    (Name: 'content-length'; Value: ''),
    (Name: 'content-location'; Value: ''),
    (Name: 'content-range'; Value: ''),
    (Name: 'content-type'; Value: ''),
    (Name: 'cookie'; Value: ''),
    (Name: 'date'; Value: ''),
    (Name: 'etag'; Value: ''),
    (Name: 'expect'; Value: ''),
    (Name: 'expires'; Value: ''),
    (Name: 'from'; Value: ''),
    (Name: 'host'; Value: ''),
    (Name: 'if-match'; Value: ''),
    (Name: 'if-modified-since'; Value: ''),
    (Name: 'if-none-match'; Value: ''),
    (Name: 'if-range'; Value: ''),
    (Name: 'if-unmodified-since'; Value: ''),
    (Name: 'last-modified'; Value: ''),
    (Name: 'link'; Value: ''),
    (Name: 'location'; Value: ''),
    (Name: 'max-forwards'; Value: ''),
    (Name: 'proxy-authenticate'; Value: ''),
    (Name: 'proxy-authorization'; Value: ''),
    (Name: 'range'; Value: ''),
    (Name: 'referer'; Value: ''),
    (Name: 'refresh'; Value: ''),
    (Name: 'retry-after'; Value: ''),
    (Name: 'server'; Value: ''),
    (Name: 'set-cookie'; Value: ''),
    (Name: 'strict-transport-security'; Value: ''),
    (Name: 'transfer-encoding'; Value: ''),
    (Name: 'user-agent'; Value: ''),
    (Name: 'vary'; Value: ''),
    (Name: 'via'; Value: ''),
    (Name: 'www-authenticate'; Value: '')
  );

  HUFFMAN_END_OF_STRING = 256;
  HUFFMAN_SHORTEST = 5;
  HUFFMAN_LONGEST = 30;
  { Padding is the first bits of the end-of-string code, all ones, and at most
    seven of them. }
  HUFFMAN_PADDING_MAXIMUM = 7;

  { RFC 7541 Appendix B: each symbol's code length. The code is canonical, so
    the lengths give every code. }
  HUFFMAN_LENGTHS: array[0..HUFFMAN_END_OF_STRING] of Byte = (
    13, 23, 28, 28, 28, 28, 28, 28, 28, 24, 30, 28, 28, 30, 28, 28, 28, 28,
    28, 28, 28, 28, 30, 28, 28, 28, 28, 28, 28, 28, 28, 28, 6, 10, 10, 12,
    13, 6, 8, 11, 10, 10, 8, 11, 8, 6, 6, 6, 5, 5, 5, 6, 6, 6,
    6, 6, 6, 6, 7, 8, 15, 6, 12, 10, 13, 6, 7, 7, 7, 7, 7, 7,
    7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 8, 7,
    8, 13, 19, 13, 14, 6, 15, 5, 6, 5, 6, 5, 6, 6, 6, 5, 7, 7,
    6, 6, 6, 5, 6, 7, 6, 5, 5, 6, 7, 7, 7, 7, 7, 15, 11, 14,
    13, 28, 20, 22, 20, 20, 22, 22, 22, 23, 22, 23, 23, 23, 23, 23, 24, 23,
    24, 24, 22, 23, 24, 23, 23, 23, 23, 21, 22, 23, 22, 23, 23, 24, 22, 21,
    20, 22, 22, 23, 23, 21, 23, 22, 22, 24, 21, 22, 23, 23, 21, 21, 22, 21,
    23, 22, 23, 23, 20, 22, 22, 22, 23, 22, 22, 23, 26, 26, 20, 19, 22, 23,
    22, 25, 26, 26, 26, 27, 27, 26, 24, 25, 19, 21, 26, 27, 27, 26, 27, 24,
    21, 21, 26, 26, 28, 27, 27, 27, 20, 24, 20, 21, 22, 21, 21, 23, 22, 22,
    25, 25, 24, 24, 26, 23, 26, 27, 26, 26, 27, 27, 27, 27, 27, 28, 27, 27,
    27, 27, 27, 26, 30
  );

  INTEGER_MALFORMED_ERROR = 'a number in the header block is too large';
  BLOCK_ENDS_EARLY_ERROR = 'the header block ends too early';

type
  { Canonical decoding: the codes of each length are consecutive numbers. }
  THuffmanTables = record
    FirstCode, FirstIndex, Count: array[0..HUFFMAN_LONGEST] of Integer;
    Symbols: array[0..HUFFMAN_END_OF_STRING] of Word;
  end;

var
  { Built when the unit starts, so that threads only read them. }
  Huffman: THuffmanTables;

procedure BuildHuffmanTables;
var
  Code, CodeLength, Filled, Symbol: Integer;
begin
  Code := 0;
  Filled := 0;
  for CodeLength := 1 to HUFFMAN_LONGEST do
  begin
    Code := Code shl 1;
    Huffman.FirstCode[CodeLength] := Code;
    Huffman.FirstIndex[CodeLength] := Filled;
    Huffman.Count[CodeLength] := 0;
    for Symbol := 0 to HUFFMAN_END_OF_STRING do
      if HUFFMAN_LENGTHS[Symbol] = CodeLength then
      begin
        Huffman.Symbols[Filled] := Symbol;
        Inc(Filled);
        Inc(Huffman.Count[CodeLength]);
        Inc(Code);
      end;
  end;
end;

procedure Fail(const AMessage: string);
begin
  raise EHPACKError.Create(AMessage);
end;

function EntrySize(const AHeader: THTTPHeader): Integer;
begin
  Result := Length(AHeader.Name) + Length(AHeader.Value) +
    HPACK_ENTRY_OVERHEAD;
end;

// RFC 7541 section 5.2
function DecodeHuffman(const ABytes: TBytes; const AStart,
  ALength: Integer): string;
var
  Bit, Code, CodeLength, Filled, Index, Offset, Symbol: Integer;
begin
  Result := '';
  { The shortest code has five bits. }
  SetLength(Result, Int64(ALength) * 8 div HUFFMAN_SHORTEST);
  Filled := 0;
  Code := 0;
  CodeLength := 0;
  for Index := AStart to AStart + ALength - 1 do
    for Bit := 7 downto 0 do
    begin
      Code := Code shl 1 or (ABytes[Index] shr Bit and 1);
      Inc(CodeLength);
      Offset := Code - Huffman.FirstCode[CodeLength];
      if (Offset < 0) or (Offset >= Huffman.Count[CodeLength]) then
        Continue;
      Symbol := Huffman.Symbols[Huffman.FirstIndex[CodeLength] + Offset];
      { The only code of the longest length that starts with 30 ones. }
      if Symbol = HUFFMAN_END_OF_STRING then
        Fail('a Huffman string holds its end mark');
      Inc(Filled);
      Result[Filled] := Char(Symbol);
      Code := 0;
      CodeLength := 0;
    end;
  if (CodeLength > HUFFMAN_PADDING_MAXIMUM) or
     (Code <> 1 shl CodeLength - 1) then
    Fail('a Huffman string has wrong padding');
  SetLength(Result, Filled);
end;

{ THPACKDecoder }

constructor THPACKDecoder.Create;
begin
  inherited Create;
  FLimit := HPACK_TABLE_BYTES;
end;

{ Drops the oldest entries until the table holds at most ALimit bytes. }
procedure THPACKDecoder.Evict(const ALimit: Integer);
var
  Oldest: Integer;
begin
  while FBytes > ALimit do
  begin
    Oldest := (FNewest - FCount + 1 + ENTRIES_MAXIMUM) mod ENTRIES_MAXIMUM;
    Dec(FBytes, EntrySize(FEntries[Oldest]));
    FEntries[Oldest].Name := '';
    FEntries[Oldest].Value := '';
    Dec(FCount);
  end;
end;

// RFC 7541 section 4.4: an entry larger than the table empties it
procedure THPACKDecoder.Add(const AHeader: THTTPHeader);
var
  Size: Integer;
begin
  Size := EntrySize(AHeader);
  if Size > FLimit then
  begin
    Evict(0);
    Exit;
  end;
  Evict(FLimit - Size);
  FNewest := (FNewest + 1) mod ENTRIES_MAXIMUM;
  FEntries[FNewest] := AHeader;
  Inc(FCount);
  Inc(FBytes, Size);
end;

// RFC 7541 section 2.3.3
function THPACKDecoder.Entry(const AIndex: Integer): THTTPHeader;
begin
  if (AIndex < 1) or (AIndex > STATIC_ENTRY_COUNT + FCount) then
    Fail('a header field names an entry the table does not have');
  if AIndex <= STATIC_ENTRY_COUNT then
  begin
    Result.Name := STATIC_TABLE[AIndex].Name;
    Result.Value := STATIC_TABLE[AIndex].Value;
  end
  else
    Result := FEntries[(FNewest - (AIndex - STATIC_ENTRY_COUNT - 1) +
      ENTRIES_MAXIMUM) mod ENTRIES_MAXIMUM];
end;

{ The number in the low APrefixBits of the byte at hand and the bytes after it
  (RFC 7541 section 5.1). No number a block may hold is near 2^28. }
function THPACKDecoder.ReadInteger(const APrefixBits: Integer): Integer;
const
  SHIFT_MAXIMUM = 21;
var
  Mask, Shift, Value: Integer;
begin
  if FPosition >= Length(FBlock) then
    Fail(BLOCK_ENDS_EARLY_ERROR);
  Mask := 1 shl APrefixBits - 1;
  Result := FBlock[FPosition] and Mask;
  Inc(FPosition);
  if Result < Mask then
    Exit;
  Shift := 0;
  repeat
    if FPosition >= Length(FBlock) then
      Fail(BLOCK_ENDS_EARLY_ERROR);
    if Shift > SHIFT_MAXIMUM then
      Fail(INTEGER_MALFORMED_ERROR);
    Value := FBlock[FPosition];
    Inc(FPosition);
    Inc(Result, (Value and CONTINUATION_MASK) shl Shift);
    Inc(Shift, CONTINUATION_BITS);
  until Value and CONTINUATION_FLAG = 0;
end;

function THPACKDecoder.ReadString: string;
var
  Index, Size: Integer;
  IsHuffman: Boolean;
begin
  IsHuffman := (FPosition < Length(FBlock)) and
    (FBlock[FPosition] and HUFFMAN_FLAG <> 0);
  Size := ReadInteger(LENGTH_PREFIX_BITS);
  if Size > Length(FBlock) - FPosition then
    Fail(BLOCK_ENDS_EARLY_ERROR);
  if IsHuffman then
    Result := DecodeHuffman(FBlock, FPosition, Size)
  else
  begin
    Result := '';
    SetLength(Result, Size);
    for Index := 1 to Size do
      Result[Index] := Char(FBlock[FPosition + Index - 1]);
  end;
  Inc(FPosition, Size);
end;

function THPACKDecoder.ReadLiteral(const APrefixBits: Integer): THTTPHeader;
var
  Index: Integer;
begin
  Index := ReadInteger(APrefixBits);
  if Index = 0 then
    Result.Name := ReadString
  else
    Result.Name := Entry(Index).Name;
  Result.Value := ReadString;
end;

// RFC 7541 section 6
function THPACKDecoder.Decode(const ABlock: TBytes;
  const AMaximumBytes: Integer; out AHeaders: THTTPHeaders): Boolean;
const
  FIRST_CAPACITY = 16;
var
  Count, First, Limit, Total: Integer;
  Header: THTTPHeader;
begin
  FBlock := ABlock;
  FPosition := 0;
  AHeaders := nil;
  Result := True;
  Count := 0;
  Total := 0;
  while FPosition < Length(FBlock) do
  begin
    First := FBlock[FPosition];
    if First and INDEXED_FLAG <> 0 then
      Header := Entry(ReadInteger(INDEXED_PREFIX_BITS))
    else if First and ADDED_FLAG <> 0 then
    begin
      Header := ReadLiteral(ADDED_PREFIX_BITS);
      Add(Header);
    end
    else if First and TABLE_SIZE_FLAG <> 0 then
    begin
      { A change of size comes before the block's first field (section 4.2). }
      Limit := ReadInteger(TABLE_SIZE_PREFIX_BITS);
      if (Count > 0) or (Limit > HPACK_TABLE_BYTES) then
        Fail('a change of the table size is not allowed there');
      FLimit := Limit;
      Evict(FLimit);
      Continue;
    end
    else
      Header := ReadLiteral(LITERAL_PREFIX_BITS);
    Inc(Count);
    Result := Result and (EntrySize(Header) <= AMaximumBytes - Total);
    if not Result then
    begin
      AHeaders := nil;
      Continue;
    end;
    Inc(Total, EntrySize(Header));
    if Count > Length(AHeaders) then
      SetLength(AHeaders, Count * 2 + FIRST_CAPACITY);
    AHeaders[Count - 1] := Header;
  end;
  FBlock := nil;
  if Result then
    SetLength(AHeaders, Count);
end;

{ Encoding }

procedure AppendByte(var ABytes: TBytes; const AValue: Integer);
begin
  SetLength(ABytes, Length(ABytes) + 1);
  ABytes[High(ABytes)] := Byte(AValue);
end;

{ The fields whose values an attacker gains by guessing. }
function IsSensitive(const AName: string): Boolean;
begin
  Result := (AName = 'authorization') or (AName = 'cookie') or
    (AName = 'proxy-authorization');
end;

procedure AppendInteger(var ABytes: TBytes; const AFlags, APrefixBits,
  AValue: Integer);
var
  Mask, Rest: Integer;
begin
  Mask := 1 shl APrefixBits - 1;
  if AValue < Mask then
  begin
    AppendByte(ABytes, AFlags or AValue);
    Exit;
  end;
  AppendByte(ABytes, AFlags or Mask);
  Rest := AValue - Mask;
  while Rest > CONTINUATION_MASK do
  begin
    AppendByte(ABytes, CONTINUATION_FLAG or (Rest and CONTINUATION_MASK));
    Rest := Rest shr CONTINUATION_BITS;
  end;
  AppendByte(ABytes, Rest);
end;

procedure AppendString(var ABytes: TBytes; const AText: string);
var
  Index, Start: Integer;
begin
  AppendInteger(ABytes, 0, LENGTH_PREFIX_BITS, Length(AText));
  Start := Length(ABytes);
  SetLength(ABytes, Start + Length(AText));
  for Index := 1 to Length(AText) do
    ABytes[Start + Index - 1] := Byte(Ord(AText[Index]));
end;

function EncodeHPACK(const AHeaders: THTTPHeaders): TBytes;
var
  Flags, Index, NameIndex: Integer;
  Header: THTTPHeader;
  IsWhole: Boolean;
begin
  Result := nil;
  for Header in AHeaders do
  begin
    NameIndex := 0;
    IsWhole := False;
    for Index := 1 to STATIC_ENTRY_COUNT do
      if STATIC_TABLE[Index].Name = Header.Name then
      begin
        if NameIndex = 0 then
          NameIndex := Index;
        if (STATIC_TABLE[Index].Value <> '') and
           (STATIC_TABLE[Index].Value = Header.Value) then
        begin
          NameIndex := Index;
          IsWhole := True;
          Break;
        end;
      end;
    if IsWhole then
    begin
      AppendInteger(Result, INDEXED_FLAG, INDEXED_PREFIX_BITS, NameIndex);
      Continue;
    end;
    Flags := 0;
    if IsSensitive(Header.Name) then
      Flags := NEVER_INDEXED_FLAG;
    AppendInteger(Result, Flags, LITERAL_PREFIX_BITS, NameIndex);
    if NameIndex = 0 then
      AppendString(Result, Header.Name);
    AppendString(Result, Header.Value);
  end;
end;

initialization
  BuildHuffmanTables;

end.
