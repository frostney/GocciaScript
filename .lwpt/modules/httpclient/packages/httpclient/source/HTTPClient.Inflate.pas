unit HTTPClient.Inflate;

{ Decodes DEFLATE (RFC 1951) in its two containers: gzip (RFC 1952) and zlib
  (RFC 1950). See HTTPClient.CompressedData for how hostile input is bounded. }

{$I Shared.inc}

interface

uses
  SysUtils,

  HTTPClient.CompressedData;

{ Decodes gzip data: every member, one after another. Bytes after the last
  member that do not start another one are ignored, as gzip and browsers
  ignore them; a damaged further member is an error. Raises ECompressedData;
  at most AMaximumOutput bytes come out. }
function DecodeGzip(const AData: TBytes; const AMaximumOutput: Integer;
  const ACheck: TCompressedDataCheck = nil): TBytes;

{ Decodes what HTTP calls "deflate": a zlib stream, or the bare DEFLATE data
  some servers send under that name, which every browser accepts. Bytes after
  the stream are ignored. }
function DecodeDeflate(const AData: TBytes; const AMaximumOutput: Integer;
  const ACheck: TCompressedDataCheck = nil): TBytes;

implementation

const
  LITERAL_ROOT_BITS = 10;
  DISTANCE_ROOT_BITS = 9;
  CODE_LENGTH_ROOT_BITS = 7;
  { A length code, a distance code and their extra bits (RFC 1951 section
    3.2.5): 15 + 5 + 15 + 13. FillBits makes more than that ready. }
  LITERAL_CODE_COUNT = 288;
  { Codes 30 and 31 never occur in valid data (ReadCodedBlock refuses them). }
  FIXED_DISTANCE_CODE_COUNT = 32;
  { The fixed literal code's lengths (section 3.2.6): 8 for the first 144
    symbols, 9 for the next 112, 7 for the next 24 and 8 for the rest. }
  FIXED_LITERAL_LENGTH = 8;
  FIXED_LONG_START = 144;
  FIXED_LONG_LENGTH = 9;
  FIXED_SHORT_START = 256;
  FIXED_SHORT_LENGTH = 7;
  FIXED_REST_START = 280;
  FIXED_DISTANCE_LENGTH = 5;
  LITERAL_CODE_MAXIMUM = 286;
  DISTANCE_CODE_COUNT = 30;
  CODE_LENGTH_CODE_COUNT = 19;
  END_OF_BLOCK = 256;
  FIRST_LENGTH_CODE = 257;
  LAST_LENGTH_CODE = 285;
  STORED_LENGTH_BITS = 16;
  STORED_LENGTH_MASK = $FFFF;
  BLOCK_STORED = 0;
  BLOCK_FIXED = 1;
  BLOCK_DYNAMIC = 2;
  REPEAT_PREVIOUS = 16;
  REPEAT_ZERO_SHORT = 17;
  { How often each of them repeats: the least, and the bits that add to it. }
  REPEAT_PREVIOUS_MINIMUM = 3;
  REPEAT_PREVIOUS_BITS = 2;
  REPEAT_ZERO_SHORT_MINIMUM = 3;
  REPEAT_ZERO_SHORT_BITS = 3;
  REPEAT_ZERO_LONG_MINIMUM = 11;
  REPEAT_ZERO_LONG_BITS = 7;
  { The counts and lengths that open a dynamic block (section 3.2.7). }
  LITERAL_COUNT_BITS = 5;
  DISTANCE_COUNT_BITS = 5;
  ORDER_COUNT_BITS = 4;
  ORDER_COUNT_MINIMUM = 4;
  CODE_LENGTH_BITS = 3;

  LENGTH_BASE: array[FIRST_LENGTH_CODE..LAST_LENGTH_CODE] of Word = (
    3, 4, 5, 6, 7, 8, 9, 10, 11, 13, 15, 17, 19, 23, 27, 31, 35, 43, 51, 59,
    67, 83, 99, 115, 131, 163, 195, 227, 258);
  LENGTH_EXTRA: array[FIRST_LENGTH_CODE..LAST_LENGTH_CODE] of Byte = (
    0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 2, 2, 3, 3, 3, 3, 4, 4, 4, 4,
    5, 5, 5, 5, 0);
  DISTANCE_BASE: array[0..DISTANCE_CODE_COUNT - 1] of Word = (
    1, 2, 3, 4, 5, 7, 9, 13, 17, 25, 33, 49, 65, 97, 129, 193, 257, 385, 513,
    769, 1025, 1537, 2049, 3073, 4097, 6145, 8193, 12289, 16385, 24577);
  DISTANCE_EXTRA: array[0..DISTANCE_CODE_COUNT - 1] of Byte = (
    0, 0, 0, 0, 1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 6, 7, 7, 8, 8, 9, 9, 10, 10,
    11, 11, 12, 12, 13, 13);
  CODE_LENGTH_ORDER: array[0..CODE_LENGTH_CODE_COUNT - 1] of Byte = (
    16, 17, 18, 0, 8, 7, 9, 6, 10, 5, 11, 4, 12, 3, 13, 2, 14, 1, 15);

  GZIP_MAGIC_FIRST = $1F;
  GZIP_MAGIC_SECOND = $8B;
  GZIP_HEADER_LENGTH = 10;
  GZIP_FLAGS_OFFSET = 3;
  GZIP_FLAG_HEADER_CRC = $02;
  GZIP_FLAG_EXTRA = $04;
  GZIP_FLAG_NAME = $08;
  GZIP_FLAG_COMMENT = $10;
  GZIP_FLAGS_RESERVED = $E0;
  GZIP_EXTRA_LENGTH_BYTES = 2;
  GZIP_HEADER_CRC_BYTES = 2;
  GZIP_HEADER_CRC_MASK = $FFFF;
  GZIP_TRAILER_LENGTH = 8;
  METHOD_DEFLATE = 8;
  ZLIB_HEADER_LENGTH = 2;
  ZLIB_TRAILER_LENGTH = 4;
  ZLIB_METHOD_MASK = $0F;
  ZLIB_WINDOW_MAXIMUM = 7;
  ZLIB_CHECK_MODULUS = 31;
  ZLIB_FLAG_DICTIONARY = $20;

  CRC32_POLYNOMIAL = UInt32($EDB88320);
  CRC32_START = UInt32($FFFFFFFF);
  CRC32_SLICES = 8;
  ADLER_MODULUS = 65521;
  { The most bytes whose sums stay within 32 bits. }
  ADLER_RUN = 5552;

type
  TInflateDecoder = class(TCompressedDataDecoder)
  private
    { A dynamic block's codes, and the fixed ones once a block uses them. }
    FLiterals, FDistances: TPrefixTables;
    FFixedLiterals, FFixedDistances: TPrefixTables;
    procedure ReadStoredBlock;
    procedure PrepareFixedCodes;
    procedure ReadDynamicCodes;
    procedure ReadCodedBlock(const ALiterals, ADistances: TPrefixTables);
    procedure ReadBlocks;
    procedure ReadGzipMember;
  public
    function DecodeGzipData: TBytes;
    function DecodeDeflateData: TBytes;
  end;

var
  { Built when the unit starts, so that threads only read them. }
  CRC32Tables: array[0..CRC32_SLICES - 1, Byte] of UInt32;

procedure BuildCRC32Tables;
var
  Bit, Index, Slice: Integer;
  Value: UInt32;
begin
  for Index := 0 to 255 do
  begin
    Value := Index;
    for Bit := 0 to 7 do
      if (Value and 1) <> 0 then
        Value := (Value shr 1) xor CRC32_POLYNOMIAL
      else
        Value := Value shr 1;
    CRC32Tables[0, Index] := Value;
  end;
  for Slice := 1 to CRC32_SLICES - 1 do
    for Index := 0 to 255 do
    begin
      Value := CRC32Tables[Slice - 1, Index];
      CRC32Tables[Slice, Index] := (Value shr 8) xor
        CRC32Tables[0, Value and $FF];
    end;
end;

function CRC32(const AData: TBytes; const AStart, ALength: Integer): UInt32;
var
  Current, Finish: PByte;
begin
  Result := CRC32_START;
  if ALength <= 0 then
    Exit(0);
  Current := @AData[AStart];
  Finish := Current + ALength;
  while Finish - Current >= CRC32_SLICES do
  begin
    Result := Result xor (UInt32(Current[0]) or (UInt32(Current[1]) shl 8) or
      (UInt32(Current[2]) shl 16) or (UInt32(Current[3]) shl 24));
    Result := CRC32Tables[7, Result and $FF] xor
      CRC32Tables[6, (Result shr 8) and $FF] xor
      CRC32Tables[5, (Result shr 16) and $FF] xor
      CRC32Tables[4, Result shr 24] xor CRC32Tables[3, Current[4]] xor
      CRC32Tables[2, Current[5]] xor CRC32Tables[1, Current[6]] xor
      CRC32Tables[0, Current[7]];
    Inc(Current, CRC32_SLICES);
  end;
  while Current < Finish do
  begin
    Result := (Result shr 8) xor CRC32Tables[0, (Result xor Current^) and $FF];
    Inc(Current);
  end;
  Result := Result xor CRC32_START;
end;

function Adler32(const AData: TBytes; const ALength: Integer): UInt32;
var
  First, Second: UInt32;
  Index, RunEnd: Integer;
begin
  First := 1;
  Second := 0;
  Index := 0;
  while Index < ALength do
  begin
    RunEnd := ALength;
    if RunEnd - Index > ADLER_RUN then
      RunEnd := Index + ADLER_RUN;
    while Index < RunEnd do
    begin
      Inc(First, AData[Index]);
      Inc(Second, First);
      Inc(Index);
    end;
    First := First mod ADLER_MODULUS;
    Second := Second mod ADLER_MODULUS;
  end;
  Result := (Second shl 16) or First;
end;

// RFC 1951 section 3.2.4
procedure TInflateDecoder.ReadStoredBlock;
var
  Complement, Position, Size: Integer;
begin
  AlignToByte;
  Size := ReadBits(STORED_LENGTH_BITS);
  Complement := ReadBits(STORED_LENGTH_BITS);
  if Size <> (Complement xor STORED_LENGTH_MASK) then
    Fail('a stored block''s length is malformed');
  RequireBytes(Size);
  Position := BytePosition;
  if Size > 0 then
    WriteBytes(@FInput[Position], Size);
  SeekByte(Position + Size);
end;

{ RFC 1951 section 3.2.6. Built once: a fixed block may be ten bits long, so
  building them for each would be far more work than the data is worth. }
procedure TInflateDecoder.PrepareFixedCodes;
var
  Lengths: array[0..LITERAL_CODE_COUNT - 1] of Byte;
begin
  if FFixedLiterals.Used > 0 then
    Exit;
  FillChar(Lengths[0], LITERAL_CODE_COUNT, FIXED_LITERAL_LENGTH);
  FillChar(Lengths[FIXED_LONG_START], FIXED_SHORT_START - FIXED_LONG_START,
    FIXED_LONG_LENGTH);
  FillChar(Lengths[FIXED_SHORT_START], FIXED_REST_START - FIXED_SHORT_START,
    FIXED_SHORT_LENGTH);
  AddPrefixTable(FFixedLiterals, Lengths, LITERAL_CODE_COUNT,
    LITERAL_ROOT_BITS, False);
  FillChar(Lengths[0], FIXED_DISTANCE_CODE_COUNT, FIXED_DISTANCE_LENGTH);
  AddPrefixTable(FFixedDistances, Lengths, FIXED_DISTANCE_CODE_COUNT,
    DISTANCE_ROOT_BITS, False);
end;

// RFC 1951 section 3.2.7
procedure TInflateDecoder.ReadDynamicCodes;
var
  CodeLengths: TPrefixTables;
  Lengths: array[0..LITERAL_CODE_COUNT + 31] of Byte;
  DistanceCount, Filled, Index, LiteralCount, OrderCount: Integer;
  Repeats, Symbol, Total: Integer;
  Value: Byte;

  { zlib's rule: a code may be incomplete only when it is a single code of
    one bit, and only the distance code may be empty. }
  function MayBeIncomplete(const ACount: Integer;
    const AMayBeEmpty: Boolean): Boolean;
  var
    Code, Used: Integer;
  begin
    Used := 0;
    for Code := 0 to ACount - 1 do
      if Lengths[Code] <> 0 then
      begin
        Inc(Used);
        if Lengths[Code] <> 1 then
          Exit(False);
      end;
    Result := (Used = 1) or ((Used = 0) and AMayBeEmpty);
  end;

begin
  LiteralCount := ReadBits(LITERAL_COUNT_BITS) + FIRST_LENGTH_CODE;
  DistanceCount := ReadBits(DISTANCE_COUNT_BITS) + 1;
  OrderCount := ReadBits(ORDER_COUNT_BITS) + ORDER_COUNT_MINIMUM;
  if (LiteralCount > LITERAL_CODE_MAXIMUM) or
     (DistanceCount > DISTANCE_CODE_COUNT) then
    Fail('a block has too many codes');
  FillChar(Lengths, SizeOf(Lengths), 0);
  for Index := 0 to OrderCount - 1 do
    Lengths[CODE_LENGTH_ORDER[Index]] := ReadBits(CODE_LENGTH_BITS);
  CodeLengths.Entries := nil;
  CodeLengths.Used := 0;
  AddPrefixTable(CodeLengths, Lengths, CODE_LENGTH_CODE_COUNT,
    CODE_LENGTH_ROOT_BITS, False);

  FillChar(Lengths, SizeOf(Lengths), 0);
  Total := LiteralCount + DistanceCount;
  Filled := 0;
  while Filled < Total do
  begin
    FillBits;
    Symbol := DecodeSymbol(CodeLengths, 0, CODE_LENGTH_ROOT_BITS);
    if Symbol < REPEAT_PREVIOUS then
    begin
      Lengths[Filled] := Symbol;
      Inc(Filled);
      Continue;
    end;
    Value := 0;
    if Symbol = REPEAT_PREVIOUS then
    begin
      if Filled = 0 then
        Fail('a repeated code length has nothing to repeat');
      Value := Lengths[Filled - 1];
      Repeats := ReadBits(REPEAT_PREVIOUS_BITS) + REPEAT_PREVIOUS_MINIMUM;
    end
    else if Symbol = REPEAT_ZERO_SHORT then
      Repeats := ReadBits(REPEAT_ZERO_SHORT_BITS) + REPEAT_ZERO_SHORT_MINIMUM
    else
      Repeats := ReadBits(REPEAT_ZERO_LONG_BITS) + REPEAT_ZERO_LONG_MINIMUM;
    if Repeats > Total - Filled then
      Fail('a block has too many code lengths');
    FillChar(Lengths[Filled], Repeats, Value);
    Inc(Filled, Repeats);
  end;
  if Lengths[END_OF_BLOCK] = 0 then
    Fail('a block''s code has no end');

  FLiterals.Used := 0;
  AddPrefixTable(FLiterals, Lengths, LiteralCount, LITERAL_ROOT_BITS,
    MayBeIncomplete(LiteralCount, False));
  Move(Lengths[LiteralCount], Lengths[0], DistanceCount);
  FDistances.Used := 0;
  AddPrefixTable(FDistances, Lengths, DistanceCount, DISTANCE_ROOT_BITS,
    MayBeIncomplete(DistanceCount, True));
end;

// RFC 1951 section 3.2.3
procedure TInflateDecoder.ReadCodedBlock(const ALiterals,
  ADistances: TPrefixTables);
var
  Count, Distance, Symbol: Integer;
begin
  repeat
    FillBits;
    Symbol := DecodeSymbol(ALiterals, 0, LITERAL_ROOT_BITS);
    { Two more literals fit in the bits one FillBits made ready. }
    if Symbol < END_OF_BLOCK then
    begin
      WriteByte(Symbol);
      Symbol := DecodeSymbol(ALiterals, 0, LITERAL_ROOT_BITS);
      if Symbol < END_OF_BLOCK then
      begin
        WriteByte(Symbol);
        Work(2);
        Continue;
      end;
      FillBits;
    end;
    if Symbol = END_OF_BLOCK then
      Exit;
    if Symbol > LAST_LENGTH_CODE then
      Fail('a length code is out of range');
    Count := LENGTH_BASE[Symbol] + ReadBits(LENGTH_EXTRA[Symbol]);
    Symbol := DecodeSymbol(ADistances, 0, DISTANCE_ROOT_BITS);
    if Symbol >= DISTANCE_CODE_COUNT then
      Fail('a distance code is out of range');
    Distance := DISTANCE_BASE[Symbol] + ReadBits(DISTANCE_EXTRA[Symbol]);
    CopyBack(Distance, Count);
  until False;
end;

procedure TInflateDecoder.ReadBlocks;
var
  Last: Boolean;
begin
  repeat
    Work(1);
    Last := ReadBits(1) = 1;
    case ReadBits(2) of
      BLOCK_STORED:
        ReadStoredBlock;
      BLOCK_FIXED:
        begin
          PrepareFixedCodes;
          ReadCodedBlock(FFixedLiterals, FFixedDistances);
        end;
      BLOCK_DYNAMIC:
        begin
          ReadDynamicCodes;
          ReadCodedBlock(FLiterals, FDistances);
        end;
    else
      Fail('a block''s type is unknown');
    end;
  until Last;
  AlignToByte;
end;

// RFC 1952 section 2.3, from SeekByte's position
procedure TInflateDecoder.ReadGzipMember;
var
  ExtraLength, Flags, MemberOutput, Position, Start: Integer;

  { The input may be as long as an Integer counts, so a length read from it is
    compared with what is left, never added first. }
  procedure RequireHeaderBytes(const ACount: Integer);
  begin
    if ACount > Length(FInput) - Position then
      FailTruncated;
  end;

  procedure SkipText;
  begin
    while (Position < Length(FInput)) and (FInput[Position] <> 0) do
      Inc(Position);
    RequireHeaderBytes(1);
    Inc(Position);
  end;

begin
  Start := BytePosition;
  RequireBytes(GZIP_HEADER_LENGTH);
  if (FInput[Start] <> GZIP_MAGIC_FIRST) or
     (FInput[Start + 1] <> GZIP_MAGIC_SECOND) or
     (FInput[Start + 2] <> METHOD_DEFLATE) then
    Fail('the gzip header is malformed');
  Flags := FInput[Start + GZIP_FLAGS_OFFSET];
  if (Flags and GZIP_FLAGS_RESERVED) <> 0 then
    Fail('the gzip header is malformed');
  Position := Start + GZIP_HEADER_LENGTH;
  if (Flags and GZIP_FLAG_EXTRA) <> 0 then
  begin
    RequireHeaderBytes(GZIP_EXTRA_LENGTH_BYTES);
    ExtraLength := FInput[Position] or (FInput[Position + 1] shl 8);
    Inc(Position, GZIP_EXTRA_LENGTH_BYTES);
    RequireHeaderBytes(ExtraLength);
    Inc(Position, ExtraLength);
  end;
  if (Flags and GZIP_FLAG_NAME) <> 0 then
    SkipText;
  if (Flags and GZIP_FLAG_COMMENT) <> 0 then
    SkipText;
  if (Flags and GZIP_FLAG_HEADER_CRC) <> 0 then
  begin
    RequireHeaderBytes(GZIP_HEADER_CRC_BYTES);
    if (CRC32(FInput, Start, Position - Start) and GZIP_HEADER_CRC_MASK) <>
       UInt32(FInput[Position] or (FInput[Position + 1] shl 8)) then
      Fail('the gzip header does not match its checksum');
    Inc(Position, GZIP_HEADER_CRC_BYTES);
  end;

  MemberOutput := FOutputLength;
  FWindowStart := MemberOutput;
  SeekByte(Position);
  ReadBlocks;

  RequireBytes(GZIP_TRAILER_LENGTH);
  Position := BytePosition;
  if CRC32(FOutput, MemberOutput, FOutputLength - MemberOutput) <>
     (UInt32(FInput[Position]) or (UInt32(FInput[Position + 1]) shl 8) or
      (UInt32(FInput[Position + 2]) shl 16) or
      (UInt32(FInput[Position + 3]) shl 24)) then
    Fail('the data does not match its checksum');
  if UInt32(FOutputLength - MemberOutput) <>
     (UInt32(FInput[Position + 4]) or (UInt32(FInput[Position + 5]) shl 8) or
      (UInt32(FInput[Position + 6]) shl 16) or
      (UInt32(FInput[Position + 7]) shl 24)) then
    Fail('the data does not match its length');
  Work(FOutputLength - MemberOutput);
  SeekByte(Position + GZIP_TRAILER_LENGTH);
end;

function TInflateDecoder.DecodeGzipData: TBytes;
begin
  repeat
    ReadGzipMember;
  until (Length(FInput) - BytePosition < 2) or
    (FInput[BytePosition] <> GZIP_MAGIC_FIRST) or
    (FInput[BytePosition + 1] <> GZIP_MAGIC_SECOND);
  Result := TakeOutput;
end;

function TInflateDecoder.DecodeDeflateData: TBytes;
var
  Position: Integer;
  Zlib: Boolean;
begin
  // RFC 1950 section 2.2
  Zlib := (Length(FInput) >= ZLIB_HEADER_LENGTH) and
    ((FInput[0] and ZLIB_METHOD_MASK) = METHOD_DEFLATE) and
    ((FInput[0] shr 4) <= ZLIB_WINDOW_MAXIMUM) and
    ((FInput[0] shl 8 + FInput[1]) mod ZLIB_CHECK_MODULUS = 0);
  if Zlib then
  begin
    if (FInput[1] and ZLIB_FLAG_DICTIONARY) <> 0 then
      Fail('the data needs a preset dictionary');
    SeekByte(ZLIB_HEADER_LENGTH);
  end;
  ReadBlocks;
  if Zlib then
  begin
    RequireBytes(ZLIB_TRAILER_LENGTH);
    Position := BytePosition;
    if Adler32(FOutput, FOutputLength) <>
       ((UInt32(FInput[Position]) shl 24) or
        (UInt32(FInput[Position + 1]) shl 16) or
        (UInt32(FInput[Position + 2]) shl 8) or
        UInt32(FInput[Position + 3])) then
      Fail('the data does not match its checksum');
  end;
  Result := TakeOutput;
end;

function DecodeGzip(const AData: TBytes; const AMaximumOutput: Integer;
  const ACheck: TCompressedDataCheck): TBytes;
var
  Decoder: TInflateDecoder;
begin
  Decoder := TInflateDecoder.Create(AData, AMaximumOutput, ACheck);
  try
    Result := Decoder.DecodeGzipData;
  finally
    Decoder.Free;
  end;
end;

function DecodeDeflate(const AData: TBytes; const AMaximumOutput: Integer;
  const ACheck: TCompressedDataCheck): TBytes;
var
  Decoder: TInflateDecoder;
begin
  Decoder := TInflateDecoder.Create(AData, AMaximumOutput, ACheck);
  try
    Result := Decoder.DecodeDeflateData;
  finally
    Decoder.Free;
  end;
end;

initialization
  BuildCRC32Tables;

end.
