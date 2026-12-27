unit HTTPClient.BrotliDecoder;

{ Decodes Brotli data (RFC 7932). See HTTPClient.CompressedData for how hostile input is
  bounded. The whole output is kept, so it is its own sliding window. }

{$I Shared.inc}

interface

uses
  SysUtils,

  HTTPClient.CompressedData;

{ Decodes one Brotli stream; bytes after it are ignored. Raises
  ECompressedData; at most AMaximumOutput bytes come out. }
function DecodeBrotli(const AData: TBytes; const AMaximumOutput: Integer;
  const ACheck: TCompressedDataCheck = nil): TBytes;

implementation

uses
  HTTPClient.BrotliData;

const
  LITERAL_ALPHABET = 256;
  COMMAND_ALPHABET = 704;
  BLOCK_COUNT_ALPHABET = 26;
  CODE_LENGTH_ALPHABET = 18;
  BLOCK_TYPES_MAXIMUM = 256;

  ROOT_BITS = 8;
  CODE_LENGTH_ROOT_BITS = 5;

  LITERAL_CONTEXTS_BITS = 6;
  DISTANCE_CONTEXTS_BITS = 2;
  WINDOW_GAP = 16;
  { The window sizes as section 9.1 codes them: one of its own, then the ones
    that follow WINDOW_BITS_LONG, then the ones that follow WINDOW_BITS_SHORT. }
  WINDOW_BITS_DEFAULT = 16;
  WINDOW_BITS_LONG = 17;
  WINDOW_BITS_SHORT = 8;
  { The distances before the first one, the last used one last (section 4). }
  INITIAL_DISTANCES: array[0..3] of Integer = (16, 15, 11, 4);
  BLOCK_COUNT_ENDLESS = 1 shl 24;
  { Commands below this one use the last distance and name no other. }
  FIRST_COMMAND_WITH_DISTANCE = 128;
  DISTANCE_SHORT_CODES = 16;
  { The distances with extra bits, for each value of their postfix. }
  DISTANCE_LONG_CODES = 48;
  INITIAL_REPEATED_LENGTH = 8;
  REPEAT_PREVIOUS = 16;

  WORD_LENGTH_MINIMUM = 4;
  WORD_LENGTH_MAXIMUM = 24;

  RESERVED_ERROR = 'a reserved bit is set';

  // RFC 7932 section 3.5
  CODE_LENGTH_ORDER: array[0..CODE_LENGTH_ALPHABET - 1] of Byte = (
    1, 2, 3, 4, 0, 5, 17, 6, 16, 7, 8, 9, 10, 11, 12, 13, 14, 15);
  { The code of the code length code's own lengths, indexed by the next four
    bits: how many of them it takes, and the length it stands for. }
  LENGTH_CODE_BITS: array[0..15] of Byte = (
    2, 2, 2, 3, 2, 2, 2, 4, 2, 2, 2, 3, 2, 2, 2, 4);
  LENGTH_CODE_VALUES: array[0..15] of Byte = (
    0, 4, 3, 2, 0, 4, 3, 1, 0, 4, 3, 2, 0, 4, 3, 5);

  // RFC 7932 section 6
  BLOCK_COUNT_BASE: array[0..BLOCK_COUNT_ALPHABET - 1] of Word = (
    1, 5, 9, 13, 17, 25, 33, 41, 49, 65, 81, 97, 113, 145, 177, 209, 241, 305,
    369, 497, 753, 1265, 2289, 4337, 8433, 16625);
  BLOCK_COUNT_EXTRA: array[0..BLOCK_COUNT_ALPHABET - 1] of Byte = (
    2, 2, 2, 2, 3, 3, 3, 3, 4, 4, 4, 4, 5, 5, 5, 5, 6, 6, 7, 8, 9, 10, 11, 12,
    13, 24);

  // RFC 7932 section 5
  INSERT_BASE: array[0..23] of Word = (
    0, 1, 2, 3, 4, 5, 6, 8, 10, 14, 18, 26, 34, 50, 66, 98, 130, 194, 322,
    578, 1090, 2114, 6210, 22594);
  INSERT_EXTRA: array[0..23] of Byte = (
    0, 0, 0, 0, 0, 0, 1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 7, 8, 9, 10, 12, 14,
    24);
  COPY_BASE: array[0..23] of Word = (
    2, 3, 4, 5, 6, 7, 8, 9, 10, 12, 14, 18, 22, 30, 38, 54, 70, 102, 134, 198,
    326, 582, 1094, 2118);
  COPY_EXTRA: array[0..23] of Byte = (
    0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 7, 8, 9, 10, 24);
  { The first insert and copy length code of each group of 64 commands. }
  COMMAND_INSERT_CODE: array[0..10] of Byte = (
    0, 0, 0, 0, 8, 8, 0, 16, 8, 16, 16);
  COMMAND_COPY_CODE: array[0..10] of Byte = (
    0, 8, 0, 8, 0, 8, 16, 0, 16, 8, 16);

  // RFC 7932 section 4: which of the last four distances a short code takes,
  // and what it adds
  SHORT_DISTANCE_INDEX: array[0..DISTANCE_SHORT_CODES - 1] of Byte = (
    0, 1, 2, 3, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 1, 1);
  SHORT_DISTANCE_DELTA: array[0..DISTANCE_SHORT_CODES - 1] of ShortInt = (
    0, 0, 0, 0, -1, 1, -2, 2, -3, 3, -1, 1, -2, 2, -3, 3);

  // RFC 7932 Appendix A: words of each length, as a power of two
  DICTIONARY_SIZE_BITS: array[0..WORD_LENGTH_MAXIMUM] of Byte = (
    0, 0, 0, 0, 10, 10, 11, 11, 10, 10, 10, 10, 10, 9, 9, 8, 7, 7, 8, 7, 7, 6,
    6, 5, 5);

  // RFC 7932 section 7.1
  CONTEXT_LSB6 = 0;
  CONTEXT_MSB6 = 1;
  CONTEXT_UTF8 = 2;

type
  TContextTable = array[Byte] of Byte;
  TContextMap = array of Byte;

  { The blocks of one kind of symbol (literals, commands or distances). }
  TBlockKind = (bkLiteral, bkCommand, bkDistance);
  TBlockState = record
    TypeCount: Integer;
    CurrentType, PreviousType: Integer;
    { Symbols left before the next block. }
    Left: Integer;
    Tables: TPrefixTables;
    TypeTable, CountTable: Integer;
  end;

  TBrotliDecoder = class(TCompressedDataDecoder)
  private
    FWindowLimit: Integer;
    FBlocks: array[TBlockKind] of TBlockState;
    FDistances: array[0..3] of Integer;
    FNextDistance: Integer;
    FContextModes: array[0..BLOCK_TYPES_MAXIMUM - 1] of Byte;
    FLiteralMap, FDistanceMap: TContextMap;
    { The tables of the block's codes, and each code's first index. }
    FCodes: array[TBlockKind] of TPrefixTables;
    FCodeStarts: array[TBlockKind] of array of Integer;
    FPostfixBits, FDirectDistances: Integer;
    procedure ReadWindowBits;
    function ReadCountUpTo256: Integer;
    function AddCode(var ATables: TPrefixTables;
      const AAlphabet: Integer): Integer;
    procedure ReadBlockHeader(var ABlock: TBlockState);
    function ReadBlockCount(const ABlock: TBlockState): Integer;
    procedure NextBlock(var ABlock: TBlockState);
    function ReadContextMap(out AMap: TContextMap;
      const ASize: Integer): Integer;
    procedure ReadCodes(const AKind: TBlockKind;
      const ACount, AAlphabet: Integer);
    procedure SkipMetadata;
    procedure CopyUncompressed(const ALength: Integer);
    procedure ReadCompressed(const ALength: Integer);
    procedure ReadLiterals(const ACount: Integer);
    function ReadDistance(const ACopyLength: Integer;
      out ARepeatsLast: Boolean): Int64;
    procedure WriteDictionaryWord(const ALength: Integer;
      const AReference: Int64);
  public
    function Decode: TBytes;
  end;

var
  { The UTF-8 and signed contexts' parts from the last byte and the one before
    it. Built when the unit starts, so that threads only read them. }
  UTF8Last, UTF8Before, SignedPart: TContextTable;
  DictionaryOffsets: array[0..WORD_LENGTH_MAXIMUM] of Integer;

procedure BuildTables;
const
  { 32 to 127 of RFC 7932's Lut0. }
  ASCII_CLASSES: array[32..127] of Byte = (
    8, 12, 16, 12, 12, 20, 12, 16, 24, 28, 12, 12, 32, 12, 36, 12,
    44, 44, 44, 44, 44, 44, 44, 44, 44, 44, 32, 32, 24, 40, 28, 12,
    12, 48, 52, 52, 52, 48, 52, 52, 52, 48, 52, 52, 52, 52, 52, 48,
    52, 52, 52, 52, 52, 48, 52, 52, 52, 52, 52, 24, 12, 28, 12, 12,
    12, 56, 60, 60, 60, 56, 60, 60, 60, 56, 60, 60, 60, 60, 60, 56,
    60, 60, 60, 60, 60, 56, 60, 60, 60, 60, 60, 24, 12, 28, 12, 0);
  TAB = 9;
  LINE_FEED = 10;
  CARRIAGE_RETURN = 13;
  WHITE_SPACE_CLASS = 4;
var
  Value, WordLength: Integer;
begin
  for Value := 0 to 255 do
  begin
    case Value of
      TAB, LINE_FEED, CARRIAGE_RETURN:
        UTF8Last[Value] := WHITE_SPACE_CLASS;
      32..127:
        UTF8Last[Value] := ASCII_CLASSES[Value];
      128..191:
        UTF8Last[Value] := Value and 1;
      192..255:
        UTF8Last[Value] := 2 + Value and 1;
    else
      UTF8Last[Value] := 0;
    end;
    case Value of
      Ord('0')..Ord('9'), Ord('A')..Ord('Z'), 224..255:
        UTF8Before[Value] := 2;
      Ord('a')..Ord('z'):
        UTF8Before[Value] := 3;
      0..32, 127..223:
        UTF8Before[Value] := 0;
    else
      UTF8Before[Value] := 1;
    end;
    case Value of
      0:
        SignedPart[Value] := 0;
      1..15:
        SignedPart[Value] := 1;
      16..63:
        SignedPart[Value] := 2;
      64..127:
        SignedPart[Value] := 3;
      128..191:
        SignedPart[Value] := 4;
      192..239:
        SignedPart[Value] := 5;
      240..254:
        SignedPart[Value] := 6;
    else
      SignedPart[Value] := 7;
    end;
  end;
  DictionaryOffsets[0] := 0;
  for WordLength := 1 to WORD_LENGTH_MAXIMUM do
  begin
    DictionaryOffsets[WordLength] := DictionaryOffsets[WordLength - 1];
    if WordLength > WORD_LENGTH_MINIMUM then
      Inc(DictionaryOffsets[WordLength],
        (WordLength - 1) shl DICTIONARY_SIZE_BITS[WordLength - 1]);
  end;
end;

// RFC 7932 section 9.1
procedure TBrotliDecoder.ReadWindowBits;
var
  Bits, Value: Integer;
begin
  Bits := WINDOW_BITS_DEFAULT;
  if ReadBits(1) = 1 then
  begin
    Value := ReadBits(3);
    if Value <> 0 then
      Bits := WINDOW_BITS_LONG + Value
    else
    begin
      Value := ReadBits(3);
      if Value = 1 then
        Fail('the window size is not one the format has');
      if Value = 0 then
        Bits := WINDOW_BITS_LONG
      else
        Bits := WINDOW_BITS_SHORT + Value;
    end;
  end;
  FWindowLimit := 1 shl Bits - WINDOW_GAP;
end;

{ 1 to 256 in a variable number of bits (RFC 7932 section 9.2, NBLTYPES). }
function TBrotliDecoder.ReadCountUpTo256: Integer;
var
  Bits: Integer;
begin
  if ReadBits(1) = 0 then
    Exit(1);
  Bits := ReadBits(3);
  Result := 1 + 1 shl Bits + ReadBits(Bits);
end;

// RFC 7932 sections 3.2 to 3.5
function TBrotliDecoder.AddCode(var ATables: TPrefixTables;
  const AAlphabet: Integer): Integer;
const
  FULL_CODE_LENGTH_SPACE = 32;
var
  Added, Bits, CodeCount, Index, Last, Previous, RepeatedLength: Integer;
  Run, Skip, Space, Symbol, SymbolBits, Value: Integer;
  CodeLengths: TPrefixTables;
  Lengths: array[0..COMMAND_ALPHABET - 1] of Byte;
  Symbols: array[0..3] of Integer;
begin
  FillChar(Lengths, SizeOf(Lengths), 0);
  Skip := ReadBits(2);
  if Skip = 1 then
  begin
    { A simple code: one to four symbols, named one by one. }
    SymbolBits := 0;
    while (AAlphabet - 1) shr SymbolBits <> 0 do
      Inc(SymbolBits);
    Last := ReadBits(2);
    for Index := 0 to Last do
    begin
      Symbols[Index] := ReadBits(SymbolBits);
      if (Symbols[Index] >= AAlphabet) or
         (Lengths[Symbols[Index]] <> 0) then
        Fail('a simple code names a wrong symbol');
      Lengths[Symbols[Index]] := 1;
    end;
    if Last = 0 then
      Exit(AddSingleSymbolTable(ATables, Symbols[0], ROOT_BITS));
    if (Last = 3) and (ReadBits(1) = 0) then
      for Index := 0 to 3 do
        Lengths[Symbols[Index]] := 2
    else
      for Index := 1 to Last do
        if Index = Last then
          Lengths[Symbols[Index]] := Index
        else
          Lengths[Symbols[Index]] := Index + 1;
    Exit(AddPrefixTable(ATables, Lengths, AAlphabet, ROOT_BITS, False));
  end;

  { The code of the code lengths. }
  Space := FULL_CODE_LENGTH_SPACE;
  CodeCount := 0;
  Last := 0;
  for Index := Skip to CODE_LENGTH_ALPHABET - 1 do
  begin
    FillBits;
    Value := Integer(FBitBuffer and 15);
    DropBits(LENGTH_CODE_BITS[Value]);
    Bits := LENGTH_CODE_VALUES[Value];
    if Bits = 0 then
      Continue;
    Last := CODE_LENGTH_ORDER[Index];
    Lengths[Last] := Bits;
    Inc(CodeCount);
    Dec(Space, FULL_CODE_LENGTH_SPACE shr Bits);
    if Space <= 0 then
      Break;
  end;
  CodeLengths.Entries := nil;
  CodeLengths.Used := 0;
  if CodeCount = 1 then
    AddSingleSymbolTable(CodeLengths, Last, CODE_LENGTH_ROOT_BITS)
  else
    AddPrefixTable(CodeLengths, Lengths, CODE_LENGTH_ALPHABET,
      CODE_LENGTH_ROOT_BITS, False);

  FillChar(Lengths, SizeOf(Lengths), 0);
  Space := 1 shl PREFIX_CODE_MAXIMUM_BITS;
  Previous := INITIAL_REPEATED_LENGTH;
  RepeatedLength := 0;
  Run := 0;
  Symbol := 0;
  while (Symbol < AAlphabet) and (Space > 0) do
  begin
    FillBits;
    Value := DecodeSymbol(CodeLengths, 0, CODE_LENGTH_ROOT_BITS);
    if Value < REPEAT_PREVIOUS then
    begin
      Run := 0;
      Lengths[Symbol] := Value;
      Inc(Symbol);
      if Value <> 0 then
      begin
        Previous := Value;
        Dec(Space, (1 shl PREFIX_CODE_MAXIMUM_BITS) shr Value);
      end;
      Continue;
    end;
    { Repeat codes one after another count as the digits of one longer run. }
    Bits := Value - REPEAT_PREVIOUS + 2;
    if Value = REPEAT_PREVIOUS then
      Value := Previous
    else
      Value := 0;
    if Value <> RepeatedLength then
    begin
      Run := 0;
      RepeatedLength := Value;
    end;
    Added := Run;
    if Run > 0 then
      Run := (Run - 2) shl Bits;
    Inc(Run, ReadBits(Bits) + 3);
    Added := Run - Added;
    if Added > AAlphabet - Symbol then
      Fail('a code has too many code lengths');
    if Value <> 0 then
    begin
      FillChar(Lengths[Symbol], Added, Value);
      Dec(Space, Added shl (PREFIX_CODE_MAXIMUM_BITS - Value));
    end;
    Inc(Symbol, Added);
  end;
  Result := AddPrefixTable(ATables, Lengths, AAlphabet, ROOT_BITS, False);
end;

function TBrotliDecoder.ReadBlockCount(const ABlock: TBlockState): Integer;
var
  Symbol: Integer;
begin
  FillBits;
  Symbol := DecodeSymbol(ABlock.Tables, ABlock.CountTable, ROOT_BITS);
  Result := BLOCK_COUNT_BASE[Symbol] + ReadBits(BLOCK_COUNT_EXTRA[Symbol]);
end;

procedure TBrotliDecoder.ReadBlockHeader(var ABlock: TBlockState);
begin
  ABlock.TypeCount := ReadCountUpTo256;
  ABlock.CurrentType := 0;
  ABlock.PreviousType := 1;
  ABlock.Left := BLOCK_COUNT_ENDLESS;
  if ABlock.TypeCount = 1 then
    Exit;
  ABlock.Tables.Used := 0;
  ABlock.TypeTable := AddCode(ABlock.Tables, ABlock.TypeCount + 2);
  ABlock.CountTable := AddCode(ABlock.Tables, BLOCK_COUNT_ALPHABET);
  ABlock.Left := ReadBlockCount(ABlock);
end;

// RFC 7932 section 6
procedure TBrotliDecoder.NextBlock(var ABlock: TBlockState);
var
  Code, NextType: Integer;
begin
  { A count that covers a whole meta-block never ends within one. }
  if ABlock.TypeCount = 1 then
    Fail('a block runs past its end');
  FillBits;
  Code := DecodeSymbol(ABlock.Tables, ABlock.TypeTable, ROOT_BITS);
  case Code of
    0:
      NextType := ABlock.PreviousType;
    1:
      NextType := ABlock.CurrentType + 1;
  else
    NextType := Code - 2;
  end;
  if NextType >= ABlock.TypeCount then
    Dec(NextType, ABlock.TypeCount);
  ABlock.PreviousType := ABlock.CurrentType;
  ABlock.CurrentType := NextType;
  ABlock.Left := ReadBlockCount(ABlock);
  Work(1);
end;

{ Answers how many codes the map names. RFC 7932 section 7.3. }
function TBrotliDecoder.ReadContextMap(out AMap: TContextMap;
  const ASize: Integer): Integer;
var
  Filled, Index, Position, RunMaximum, Runs, Value: Integer;
  Order: array[Byte] of Byte;
  Tables: TPrefixTables;
begin
  SetLength(AMap, 0);
  SetLength(AMap, ASize);
  Result := ReadCountUpTo256;
  if Result = 1 then
    Exit;
  RunMaximum := 0;
  if ReadBits(1) = 1 then
    RunMaximum := ReadBits(4) + 1;
  Tables.Entries := nil;
  Tables.Used := 0;
  AddCode(Tables, Result + RunMaximum);
  Filled := 0;
  while Filled < ASize do
  begin
    FillBits;
    Value := DecodeSymbol(Tables, 0, ROOT_BITS);
    if (Value > 0) and (Value <= RunMaximum) then
    begin
      Runs := 1 shl Value + ReadBits(Value);
      if Runs > ASize - Filled then
        Fail('a context map is too long');
      Inc(Filled, Runs);
      Continue;
    end;
    if Value > 0 then
      AMap[Filled] := Value - RunMaximum;
    Inc(Filled);
  end;
  Work(ASize);
  if ReadBits(1) = 0 then
    Exit;
  { Each value is a position in a list of the codes, most recent first. }
  for Index := 0 to 255 do
    Order[Index] := Index;
  for Index := 0 to ASize - 1 do
  begin
    Position := AMap[Index];
    Value := Order[Position];
    AMap[Index] := Value;
    if Position > 0 then
    begin
      Move(Order[0], Order[1], Position);
      Order[0] := Value;
      Work(Position);
    end;
  end;
end;

procedure TBrotliDecoder.ReadCodes(const AKind: TBlockKind;
  const ACount, AAlphabet: Integer);
var
  Index: Integer;
begin
  FCodes[AKind].Used := 0;
  SetLength(FCodeStarts[AKind], ACount);
  for Index := 0 to ACount - 1 do
    FCodeStarts[AKind][Index] := AddCode(FCodes[AKind], AAlphabet);
end;

procedure TBrotliDecoder.SkipMetadata;
var
  ByteCount, Index, Position, Size, Value: Integer;
begin
  if ReadBits(1) <> 0 then
    Fail(RESERVED_ERROR);
  ByteCount := ReadBits(2);
  Size := 0;
  for Index := 0 to ByteCount - 1 do
  begin
    Value := ReadBits(8);
    if (Value = 0) and (Index > 0) and (Index = ByteCount - 1) then
      Fail('a length has a needless byte');
    Size := Size or (Value shl (Index * 8));
  end;
  if ByteCount > 0 then
    Inc(Size);
  if AlignToByte <> 0 then
    Fail(RESERVED_ERROR);
  RequireBytes(Size);
  Position := BytePosition;
  SeekByte(Position + Size);
end;

procedure TBrotliDecoder.CopyUncompressed(const ALength: Integer);
var
  Position: Integer;
begin
  if AlignToByte <> 0 then
    Fail(RESERVED_ERROR);
  RequireBytes(ALength);
  Position := BytePosition;
  WriteBytes(@FInput[Position], ALength);
  SeekByte(Position + ALength);
end;

procedure TBrotliDecoder.ReadLiterals(const ACount: Integer);
var
  Before, Context, Last, Left, Map, Mode: Integer;
begin
  Last := 0;
  Before := 0;
  if FOutputLength > 0 then
    Last := FOutput[FOutputLength - 1];
  if FOutputLength > 1 then
    Before := FOutput[FOutputLength - 2];
  Left := ACount;
  while Left > 0 do
  begin
    if FBlocks[bkLiteral].Left = 0 then
      NextBlock(FBlocks[bkLiteral]);
    Dec(FBlocks[bkLiteral].Left);
    Map := FBlocks[bkLiteral].CurrentType shl LITERAL_CONTEXTS_BITS;
    Mode := FContextModes[FBlocks[bkLiteral].CurrentType];
    case Mode of
      CONTEXT_LSB6:
        Context := Last and $3F;
      CONTEXT_MSB6:
        Context := Last shr 2;
      CONTEXT_UTF8:
        Context := UTF8Last[Last] or UTF8Before[Before];
    else
      Context := SignedPart[Last] shl 3 or SignedPart[Before];
    end;
    FillBits;
    Before := Last;
    Last := DecodeSymbol(FCodes[bkLiteral],
      FCodeStarts[bkLiteral][FLiteralMap[Map or Context]], ROOT_BITS);
    WriteByte(Last);
    Dec(Left);
  end;
  Work(ACount);
end;

{ The distance, 1 or more. RFC 7932 section 4. }
function TBrotliDecoder.ReadDistance(const ACopyLength: Integer;
  out ARepeatsLast: Boolean): Int64;
var
  Bits, Code, Context, HighPart, LowPart: Integer;
begin
  if FBlocks[bkDistance].Left = 0 then
    NextBlock(FBlocks[bkDistance]);
  Dec(FBlocks[bkDistance].Left);
  Context := ACopyLength - 2;
  if Context > 3 then
    Context := 3;
  FillBits;
  Code := DecodeSymbol(FCodes[bkDistance], FCodeStarts[bkDistance][
    FDistanceMap[FBlocks[bkDistance].CurrentType shl DISTANCE_CONTEXTS_BITS or
      Context]], ROOT_BITS);
  ARepeatsLast := Code = 0;
  if Code < DISTANCE_SHORT_CODES then
  begin
    Result := Int64(FDistances[(FNextDistance - 1 -
      SHORT_DISTANCE_INDEX[Code]) and 3]) + SHORT_DISTANCE_DELTA[Code];
    if Result <= 0 then
      Fail('a distance is not positive');
    Exit;
  end;
  Dec(Code, DISTANCE_SHORT_CODES);
  if Code < FDirectDistances then
    Exit(Code + 1);
  Dec(Code, FDirectDistances);
  LowPart := Code and (1 shl FPostfixBits - 1);
  HighPart := Code shr FPostfixBits;
  Bits := 1 + HighPart shr 1;
  Result := (((Int64(2 + HighPart and 1) shl Bits) - 4 + ReadBits(Bits)) shl
    FPostfixBits) + LowPart + FDirectDistances + 1;
end;

{ Bytes of AWord that an upper-case step at APosition covers. RFC 7932
  section 8's model of UTF-8. }
function UppercaseStep(var AWord: array of Byte;
  const APosition, ALength: Integer): Integer;
const
  TWO_BYTE_LEAD = $C0;
  THREE_BYTE_LEAD = $E0;
  CASE_BIT = 32;
  THREE_BYTE_CHANGE = 5;
begin
  if AWord[APosition] < TWO_BYTE_LEAD then
  begin
    if (AWord[APosition] >= Ord('a')) and (AWord[APosition] <= Ord('z')) then
      AWord[APosition] := AWord[APosition] xor CASE_BIT;
    Exit(1);
  end;
  if AWord[APosition] < THREE_BYTE_LEAD then
  begin
    if APosition + 1 < ALength then
      AWord[APosition + 1] := AWord[APosition + 1] xor CASE_BIT;
    Exit(2);
  end;
  if APosition + 2 < ALength then
    AWord[APosition + 2] := AWord[APosition + 2] xor THREE_BYTE_CHANGE;
  Result := 3;
end;

{ AReference counts from 0 past the farthest distance. RFC 7932 section 8. }
procedure TBrotliDecoder.WriteDictionaryWord(const ALength: Integer;
  const AReference: Int64);
var
  Affix, First, Index, Kind, Last, SizeBits, Transform: Integer;
  Text: array[0..WORD_LENGTH_MAXIMUM - 1] of Byte;
begin
  if (ALength < WORD_LENGTH_MINIMUM) or (ALength > WORD_LENGTH_MAXIMUM) then
    Fail('the dictionary has no words of that length');
  SizeBits := DICTIONARY_SIZE_BITS[ALength];
  if AReference shr SizeBits >= BROTLI_TRANSFORM_COUNT then
    Fail('a dictionary word is out of range');
  Transform := Integer(AReference shr SizeBits) * 3;
  Index := Integer(AReference and (1 shl SizeBits - 1));
  Move(BROTLI_DICTIONARY[DictionaryOffsets[ALength] + Index * ALength],
    Text[0], ALength);
  First := 0;
  Last := ALength;
  Kind := BROTLI_TRANSFORMS[Transform + 1];
  if Kind >= BROTLI_OMIT_FIRST then
    First := Kind - BROTLI_OMIT_FIRST + 1
  else if Kind = BROTLI_UPPERCASE_FIRST then
    UppercaseStep(Text, 0, ALength)
  else if Kind = BROTLI_UPPERCASE_ALL then
  begin
    Index := 0;
    while Index < ALength do
      Inc(Index, UppercaseStep(Text, Index, ALength));
  end
  else
    Dec(Last, Kind - BROTLI_OMIT_LAST);

  Affix := BROTLI_TRANSFORMS[Transform];
  if BROTLI_AFFIXES[Affix] > 0 then
    WriteBytes(@BROTLI_AFFIXES[Affix + 1], BROTLI_AFFIXES[Affix]);
  if First < Last then
    WriteBytes(@Text[First], Last - First);
  Affix := BROTLI_TRANSFORMS[Transform + 2];
  if BROTLI_AFFIXES[Affix] > 0 then
    WriteBytes(@BROTLI_AFFIXES[Affix + 1], BROTLI_AFFIXES[Affix]);
  Work(1);
end;

// RFC 7932 sections 9.2 and 10
procedure TBrotliDecoder.ReadCompressed(const ALength: Integer);
var
  Code, Command, CopyLength, Finish, Group, Index, InsertLength: Integer;
  Reach: Integer;
  Distance: Int64;
  Kind: TBlockKind;
  LiteralCodes, DistanceCodes: Integer;
  RepeatsLast: Boolean;
begin
  for Kind := Low(TBlockKind) to High(TBlockKind) do
    ReadBlockHeader(FBlocks[Kind]);
  FPostfixBits := ReadBits(2);
  FDirectDistances := ReadBits(4) shl FPostfixBits;
  for Index := 0 to FBlocks[bkLiteral].TypeCount - 1 do
    FContextModes[Index] := ReadBits(2);
  LiteralCodes := ReadContextMap(FLiteralMap,
    FBlocks[bkLiteral].TypeCount shl LITERAL_CONTEXTS_BITS);
  DistanceCodes := ReadContextMap(FDistanceMap,
    FBlocks[bkDistance].TypeCount shl DISTANCE_CONTEXTS_BITS);
  ReadCodes(bkLiteral, LiteralCodes, LITERAL_ALPHABET);
  ReadCodes(bkCommand, FBlocks[bkCommand].TypeCount, COMMAND_ALPHABET);
  ReadCodes(bkDistance, DistanceCodes,
    DISTANCE_SHORT_CODES + FDirectDistances + DISTANCE_LONG_CODES shl FPostfixBits);

  { WriteByte refuses output past the caller's limit, far below High(Int64). }
  if ALength > High(Integer) - FOutputLength then
    raise ECompressedDataTooLarge.Create('the data decodes to too many bytes');
  Finish := FOutputLength + ALength;
  while FOutputLength < Finish do
  begin
    if FBlocks[bkCommand].Left = 0 then
      NextBlock(FBlocks[bkCommand]);
    Dec(FBlocks[bkCommand].Left);
    FillBits;
    Command := DecodeSymbol(FCodes[bkCommand],
      FCodeStarts[bkCommand][FBlocks[bkCommand].CurrentType], ROOT_BITS);
    Group := Command shr 6;
    Code := COMMAND_INSERT_CODE[Group] + (Command shr 3) and 7;
    InsertLength := INSERT_BASE[Code] + ReadBits(INSERT_EXTRA[Code]);
    Code := COMMAND_COPY_CODE[Group] + Command and 7;
    CopyLength := COPY_BASE[Code] + ReadBits(COPY_EXTRA[Code]);
    Work(1);

    if InsertLength > Finish - FOutputLength then
      Fail('a meta-block is longer than it says');
    ReadLiterals(InsertLength);
    if FOutputLength = Finish then
      Exit;

    if Command < FIRST_COMMAND_WITH_DISTANCE then
    begin
      Distance := FDistances[(FNextDistance - 1) and 3];
      RepeatsLast := True;
    end
    else
      Distance := ReadDistance(CopyLength, RepeatsLast);
    Reach := FOutputLength;
    if Reach > FWindowLimit then
      Reach := FWindowLimit;
    if Distance > Reach then
      WriteDictionaryWord(CopyLength, Distance - Reach - 1)
    else
    begin
      if CopyLength > Finish - FOutputLength then
        Fail('a meta-block is longer than it says');
      if not RepeatsLast then
      begin
        FDistances[FNextDistance and 3] := Integer(Distance);
        FNextDistance := (FNextDistance + 1) and 3;
      end;
      CopyBack(Integer(Distance), CopyLength);
    end;
    if FOutputLength > Finish then
      Fail('a meta-block is longer than it says');
  end;
end;

function TBrotliDecoder.Decode: TBytes;
var
  Index, Last, Nibbles, Size, Value: Integer;
begin
  for Index := 0 to High(INITIAL_DISTANCES) do
    FDistances[Index] := INITIAL_DISTANCES[Index];
  FNextDistance := 0;
  ReadWindowBits;
  repeat
    Work(1);
    Last := ReadBits(1);
    if (Last = 1) and (ReadBits(1) = 1) then
      Break;
    Nibbles := ReadBits(2);
    if Nibbles = 3 then
    begin
      SkipMetadata;
      Continue;
    end;
    Inc(Nibbles, 4);
    Size := 0;
    for Index := 0 to Nibbles - 1 do
    begin
      Value := ReadBits(4);
      if (Value = 0) and (Index >= 4) and (Index = Nibbles - 1) then
        Fail('a length has a needless digit');
      Size := Size or (Value shl (Index * 4));
    end;
    Inc(Size);
    if (Last = 0) and (ReadBits(1) = 1) then
      CopyUncompressed(Size)
    else
      ReadCompressed(Size);
  until Last = 1;
  if AlignToByte <> 0 then
    Fail(RESERVED_ERROR);
  Result := TakeOutput;
end;

function DecodeBrotli(const AData: TBytes; const AMaximumOutput: Integer;
  const ACheck: TCompressedDataCheck): TBytes;
var
  Decoder: TBrotliDecoder;
begin
  Decoder := TBrotliDecoder.Create(AData, AMaximumOutput, ACheck);
  try
    Result := Decoder.Decode;
  finally
    Decoder.Free;
  end;
end;

initialization
  BuildTables;

end.
