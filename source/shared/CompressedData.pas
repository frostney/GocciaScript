unit CompressedData;

{ What the decoders of compressed bytes share (Inflate, BrotliDecoder): the
  bit reader, the prefix code tables, the output they grow, and the limits
  that keep hostile input from taking unbounded memory or time.

  The input comes from a server. Every read is checked against its end, every
  copy against what was written, and every table entry is made before it is
  read, by explicit tests, since a production build has no range checks. The
  output stops at a limit the caller gives, and a check the caller may give
  runs once every COMPRESSED_DATA_WORK_SLICE units of work. }

{$I Goccia.inc}

interface

uses
  SysUtils;

type
  { The data breaks its format's rules, or ends before its end. }
  ECompressedData = class(Exception);
  { The data decodes to more bytes than the caller allows. }
  ECompressedDataTooLarge = class(ECompressedData);

  { Called while a decoder works, about every COMPRESSED_DATA_WORK_SLICE
    units; it raises to stop the decoder. }
  TCompressedDataCheck = procedure of object;

  { A prefix code's lookup tables, one after another: a decoder keeps the
    first index of each. An entry holds a code's length in its low byte and
    its symbol above. Codes longer than the root table's index lead to an
    entry with PREFIX_TABLE_LINK set, whose low bits are the width of a second
    table and whose upper bits are that table's first index. }
  TPrefixTables = record
    Entries: array of UInt32;
    Used: Integer;
  end;

  TCompressedDataDecoder = class
  private
    FMaximumOutput: Integer;
    FCheck: TCompressedDataCheck;
    FWorkLeft: Integer;
    procedure RunCheck;
    procedure GrowOutput(const ACount: Integer);
    procedure Refill; {$IFDEF FPC}inline;{$ENDIF}
    procedure RefillAtEnd;
    function DecodeLongSymbol(const ATables: TPrefixTables;
      const AEntry: UInt32; const ARootBits: Integer): Integer;
  protected
    FInput: TBytes;
    { The next byte to load into the bit buffer. }
    FInputPosition: Integer;
    FBitBuffer: UInt64;
    FBitCount: Integer;
    FOutput: TBytes;
    FOutputLength: Integer;
    { Where the output a distance may reach back to starts. }
    FWindowStart: Integer;
    { Counts AUnits (about a byte read or written, or a table entry made). }
    procedure Work(const AUnits: Integer); {$IFDEF FPC}inline;{$ENDIF}
    { Makes up to 56 bits ready, fewer only at the input's end. }
    procedure FillBits; {$IFDEF FPC}inline;{$ENDIF}
    { The next ACount (0 to 24) bits, the first one lowest. }
    function ReadBits(const ACount: Integer): Integer; {$IFDEF FPC}inline;{$ENDIF}
    { Drops ACount bits that FillBits made ready. }
    procedure DropBits(const ACount: Integer); {$IFDEF FPC}inline;{$ENDIF}
    { Drops the bits left of a started byte and returns them. }
    function AlignToByte: Integer;
    { After AlignToByte: the index of the next unread byte of FInput. }
    function BytePosition: Integer;
    procedure SeekByte(const APosition: Integer);
    procedure RequireBytes(const ACount: Integer);
    { Adds a table for the code with these lengths (0: no code; at most
      PREFIX_CODE_MAXIMUM_BITS) and returns its first index. An
      over-subscribed code is refused, and so is an incomplete one unless
      AAllowIncomplete: then its missing codes are refused when they come. }
    function AddPrefixTable(var ATables: TPrefixTables;
      const ALengths: array of Byte; const ACount, ARootBits: Integer;
      const AAllowIncomplete: Boolean): Integer;
    { Adds a table for a code of one symbol, which takes no bits. }
    function AddSingleSymbolTable(var ATables: TPrefixTables;
      const ASymbol, ARootBits: Integer): Integer;
    { The next symbol of the code at ATable. FillBits comes first. }
    function DecodeSymbol(const ATables: TPrefixTables;
      const ATable, ARootBits: Integer): Integer; {$IFDEF FPC}inline;{$ENDIF}
    procedure WriteByte(const AValue: Byte); {$IFDEF FPC}inline;{$ENDIF}
    procedure WriteBytes(const ASource: Pointer; const ACount: Integer);
    { Repeats the ACount bytes that start ADistance bytes back. }
    procedure CopyBack(const ADistance, ACount: Integer);
    procedure Fail(const AReason: string);
    procedure FailTruncated;
    function TakeOutput: TBytes;
  public
    { At most AMaximumOutput bytes come out. ACheck may be nil. }
    constructor Create(const AInput: TBytes; const AMaximumOutput: Integer;
      const ACheck: TCompressedDataCheck);
  end;

const
  COMPRESSED_DATA_WORK_SLICE = 1 shl 20;
  PREFIX_CODE_MAXIMUM_BITS = 15;
  PREFIX_TABLE_LINK = $80;
  PREFIX_TABLE_INVALID = $FF;

implementation

const
  BITS_PER_BYTE = 8;
  REFILLED_BITS = 56;
  INITIAL_OUTPUT_CAPACITY = 4096;
  ENTRY_SYMBOL_SHIFT = 8;
  ENTRY_BITS_MASK = $FF;
  LINK_WIDTH_MASK = $7F;
  TRUNCATED_ERROR = 'the data ends too early';

constructor TCompressedDataDecoder.Create(const AInput: TBytes;
  const AMaximumOutput: Integer; const ACheck: TCompressedDataCheck);
begin
  inherited Create;
  FInput := AInput;
  FMaximumOutput := AMaximumOutput;
  FCheck := ACheck;
  FWorkLeft := COMPRESSED_DATA_WORK_SLICE;
end;

procedure TCompressedDataDecoder.Fail(const AReason: string);
begin
  raise ECompressedData.Create(AReason);
end;

procedure TCompressedDataDecoder.FailTruncated;
begin
  Fail(TRUNCATED_ERROR);
end;

procedure TCompressedDataDecoder.RunCheck;
begin
  FWorkLeft := COMPRESSED_DATA_WORK_SLICE;
  if Assigned(FCheck) then
    FCheck;
end;

procedure TCompressedDataDecoder.Work(const AUnits: Integer);
begin
  Dec(FWorkLeft, AUnits);
  if FWorkLeft <= 0 then
    RunCheck;
end;

{ The last bytes of the input, one at a time. }
procedure TCompressedDataDecoder.RefillAtEnd;
begin
  while (FBitCount <= REFILLED_BITS) and (FInputPosition < Length(FInput)) do
  begin
    FBitBuffer := FBitBuffer or
      (UInt64(FInput[FInputPosition]) shl FBitCount);
    Inc(FInputPosition);
    Inc(FBitCount, BITS_PER_BYTE);
  end;
end;

{ Eight bytes are loaded and as many whole ones kept as the buffer has room
  for. The bits above FBitCount may hold the start of the next byte, which
  the next load repeats. }
procedure TCompressedDataDecoder.Refill;
var
  Loaded: Integer;
begin
  if Length(FInput) - FInputPosition >= SizeOf(UInt64) then
  begin
    FBitBuffer := FBitBuffer or
      ({$IFDEF FPC}LEtoN(Unaligned{$ENDIF}(PUInt64(
      @FInput[FInputPosition])^){$IFDEF FPC}){$ENDIF} shl FBitCount);
    Loaded := (63 - FBitCount) shr 3;
    Inc(FInputPosition, Loaded);
    Inc(FBitCount, Loaded shl 3);
  end
  else
    RefillAtEnd;
end;

procedure TCompressedDataDecoder.FillBits;
begin
  if FBitCount < REFILLED_BITS then
    Refill;
end;

procedure TCompressedDataDecoder.DropBits(const ACount: Integer);
begin
  if ACount > FBitCount then
    FailTruncated;
  FBitBuffer := FBitBuffer shr ACount;
  Dec(FBitCount, ACount);
end;

function TCompressedDataDecoder.ReadBits(const ACount: Integer): Integer;
begin
  if FBitCount < ACount then
    Refill;
  Result := Integer(FBitBuffer and ((UInt64(1) shl ACount) - 1));
  DropBits(ACount);
end;

function TCompressedDataDecoder.AlignToByte: Integer;
begin
  Result := ReadBits(FBitCount and (BITS_PER_BYTE - 1));
end;

function TCompressedDataDecoder.BytePosition: Integer;
begin
  Result := FInputPosition - FBitCount div BITS_PER_BYTE;
end;

procedure TCompressedDataDecoder.SeekByte(const APosition: Integer);
begin
  FInputPosition := APosition;
  FBitBuffer := 0;
  FBitCount := 0;
end;

procedure TCompressedDataDecoder.RequireBytes(const ACount: Integer);
begin
  if ACount > Length(FInput) - BytePosition then
    FailTruncated;
end;

procedure TCompressedDataDecoder.GrowOutput(const ACount: Integer);
var
  Capacity, Needed: Int64;
begin
  Needed := Int64(FOutputLength) + ACount;
  if Needed > FMaximumOutput then
    raise ECompressedDataTooLarge.CreateFmt(
      'the data decodes to more than %d bytes', [FMaximumOutput]);
  Capacity := Int64(Length(FOutput)) * 2;
  if Capacity < INITIAL_OUTPUT_CAPACITY then
    Capacity := INITIAL_OUTPUT_CAPACITY;
  if Capacity < Needed then
    Capacity := Needed;
  if Capacity > FMaximumOutput then
    Capacity := FMaximumOutput;
  SetLength(FOutput, Integer(Capacity));
end;

procedure TCompressedDataDecoder.WriteByte(const AValue: Byte);
begin
  if FOutputLength >= Length(FOutput) then
    GrowOutput(1);
  FOutput[FOutputLength] := AValue;
  Inc(FOutputLength);
end;

procedure TCompressedDataDecoder.WriteBytes(const ASource: Pointer;
  const ACount: Integer);
begin
  if ACount <= 0 then
    Exit;
  if ACount > Length(FOutput) - FOutputLength then
    GrowOutput(ACount);
  Move(ASource^, FOutput[FOutputLength], ACount);
  Inc(FOutputLength, ACount);
  Work(ACount);
end;

procedure TCompressedDataDecoder.CopyBack(const ADistance, ACount: Integer);
var
  Source, Target: PByte;
  Copied, Left: Integer;
begin
  if (ADistance <= 0) or (ADistance > FOutputLength - FWindowStart) then
    Fail('a distance reaches back past the start');
  if ACount <= 0 then
    Exit;
  if ACount > Length(FOutput) - FOutputLength then
    GrowOutput(ACount);
  Target := @FOutput[FOutputLength];
  Source := Target - ADistance;
  { A copy longer than its distance repeats what it writes: each pass copies
    all there is so far, which doubles it. }
  Left := ACount;
  Copied := ADistance;
  while Left > Copied do
  begin
    Move(Source^, Target^, Copied);
    Inc(Target, Copied);
    Dec(Left, Copied);
    Copied := Copied * 2;
  end;
  Move(Source^, Target^, Left);
  Inc(FOutputLength, ACount);
  Work(ACount);
end;

function TCompressedDataDecoder.TakeOutput: TBytes;
begin
  SetLength(FOutput, FOutputLength);
  Result := FOutput;
  FOutput := nil;
  FOutputLength := 0;
end;

procedure ReserveEntries(var ATables: TPrefixTables; const ACount: Integer);
begin
  if ATables.Used + ACount > Length(ATables.Entries) then
    SetLength(ATables.Entries, (ATables.Used + ACount) * 2);
end;

function TCompressedDataDecoder.AddSingleSymbolTable(
  var ATables: TPrefixTables; const ASymbol, ARootBits: Integer): Integer;
var
  Index, Size: Integer;
begin
  Size := 1 shl ARootBits;
  ReserveEntries(ATables, Size);
  Result := ATables.Used;
  for Index := Result to Result + Size - 1 do
    ATables.Entries[Index] := UInt32(ASymbol) shl ENTRY_SYMBOL_SHIFT;
  Inc(ATables.Used, Size);
  Work(Size);
end;

function TCompressedDataDecoder.AddPrefixTable(var ATables: TPrefixTables;
  const ALengths: array of Byte; const ACount, ARootBits: Integer;
  const AAllowIncomplete: Boolean): Integer;
var
  Counts, Offsets: array[0..PREFIX_CODE_MAXIMUM_BITS + 1] of Integer;
  Sorted: array[0..1023] of Word;
  Code, CodeLength, Entry, Free, Index, Link, Prefix, Root: Integer;
  Step, SubBits, SubTable, Symbol, Width: Integer;
  Value: UInt32;

  { Canonical codes count up from their highest bit, and the stream gives a
    code's highest bit first, so the reversed code counts from the top. }
  procedure NextCode;
  begin
    Step := 1 shl (CodeLength - 1);
    while (Code and Step) <> 0 do
      Step := Step shr 1;
    if Step = 0 then
      Code := 0
    else
      Code := (Code and (Step - 1)) + Step;
  end;

begin
  if ACount > Length(Sorted) then
    Fail('a code has too many symbols');
  FillChar(Counts, SizeOf(Counts), 0);
  for Symbol := 0 to ACount - 1 do
    Inc(Counts[ALengths[Symbol]]);
  Counts[0] := 0;
  Free := 1 shl PREFIX_CODE_MAXIMUM_BITS;
  Offsets[1] := 0;
  for CodeLength := 1 to PREFIX_CODE_MAXIMUM_BITS do
  begin
    Dec(Free, Counts[CodeLength] shl (PREFIX_CODE_MAXIMUM_BITS - CodeLength));
    Offsets[CodeLength + 1] := Offsets[CodeLength] + Counts[CodeLength];
  end;
  if (Free < 0) or ((Free > 0) and not AAllowIncomplete) then
    Fail('a prefix code is malformed');
  for Symbol := 0 to ACount - 1 do
    if ALengths[Symbol] <> 0 then
    begin
      Sorted[Offsets[ALengths[Symbol]]] := Symbol;
      Inc(Offsets[ALengths[Symbol]]);
    end;

  Root := 1 shl ARootBits;
  ReserveEntries(ATables, Root);
  Result := ATables.Used;
  Inc(ATables.Used, Root);
  for Index := Result to Result + Root - 1 do
    ATables.Entries[Index] := PREFIX_TABLE_INVALID;
  Work(Root + ACount);

  Code := 0;
  Index := 0;
  Link := -1;
  SubTable := 0;
  SubBits := 0;
  for CodeLength := 1 to PREFIX_CODE_MAXIMUM_BITS do
    while Counts[CodeLength] > 0 do
    begin
      Value := UInt32(Sorted[Index]) shl ENTRY_SYMBOL_SHIFT;
      Inc(Index);
      if CodeLength <= ARootBits then
      begin
        Value := Value or UInt32(CodeLength);
        Entry := Code;
        while Entry < Root do
        begin
          ATables.Entries[Result + Entry] := Value;
          Inc(Entry, 1 shl CodeLength);
        end;
      end
      else
      begin
        Prefix := Code and (Root - 1);
        if Prefix <> Link then
        begin
          { A second table is as wide as the codes left that can share this
            prefix need: it widens while they do not fill it. }
          Link := Prefix;
          Width := CodeLength;
          SubBits := Width - ARootBits;
          Free := (1 shl SubBits) - Counts[Width];
          while (Free > 0) and (Width < PREFIX_CODE_MAXIMUM_BITS) do
          begin
            Inc(Width);
            Inc(SubBits);
            Free := Free * 2 - Counts[Width];
          end;
          ReserveEntries(ATables, 1 shl SubBits);
          SubTable := ATables.Used;
          Inc(ATables.Used, 1 shl SubBits);
          for Entry := SubTable to ATables.Used - 1 do
            ATables.Entries[Entry] := PREFIX_TABLE_INVALID;
          Work(1 shl SubBits);
          ATables.Entries[Result + Prefix] :=
            (UInt32(SubTable) shl ENTRY_SYMBOL_SHIFT) or PREFIX_TABLE_LINK or
            UInt32(SubBits);
        end;
        Value := Value or UInt32(CodeLength - ARootBits);
        Entry := Code shr ARootBits;
        while Entry < 1 shl SubBits do
        begin
          ATables.Entries[SubTable + Entry] := Value;
          Inc(Entry, 1 shl (CodeLength - ARootBits));
        end;
      end;
      Dec(Counts[CodeLength]);
      NextCode;
    end;
end;

function TCompressedDataDecoder.DecodeLongSymbol(const ATables: TPrefixTables;
  const AEntry: UInt32; const ARootBits: Integer): Integer;
var
  Entry: UInt32;
begin
  if (AEntry and ENTRY_BITS_MASK) = PREFIX_TABLE_INVALID then
    Fail('a code has no symbol');
  DropBits(ARootBits);
  Entry := ATables.Entries[Integer(AEntry shr ENTRY_SYMBOL_SHIFT) +
    Integer(FBitBuffer and ((1 shl (AEntry and LINK_WIDTH_MASK)) - 1))];
  if (Entry and ENTRY_BITS_MASK) = PREFIX_TABLE_INVALID then
    Fail('a code has no symbol');
  DropBits(Entry and ENTRY_BITS_MASK);
  Result := Integer(Entry shr ENTRY_SYMBOL_SHIFT);
end;

function TCompressedDataDecoder.DecodeSymbol(const ATables: TPrefixTables;
  const ATable, ARootBits: Integer): Integer;
var
  Entry: UInt32;
begin
  Entry := ATables.Entries[ATable +
    Integer(FBitBuffer and ((1 shl ARootBits) - 1))];
  if (Entry and PREFIX_TABLE_LINK) <> 0 then
    Exit(DecodeLongSymbol(ATables, Entry, ARootBits));
  DropBits(Entry and ENTRY_BITS_MASK);
  Result := Integer(Entry shr ENTRY_SYMBOL_SHIFT);
end;

end.
