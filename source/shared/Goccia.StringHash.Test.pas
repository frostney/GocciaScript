program Goccia.StringHash.Test;

{$I Goccia.inc}

uses
  SysUtils,

  TestingPascalLibrary,

  Goccia.StringHash;

type
  TNames = array of UnicodeString;

  TStringHashTests = class(TTestSuite)
  private
    procedure TestTwoPassesGiveTheFoldedHash;
    procedure TestPiecesGiveTheHashOfTheWhole;
    procedure TestUnitsBelowU0100AreTakenAsTheyAre;
    procedure TestFinishAddsTheHighHalf;
    procedure TestHighBitsReachTheLowBits;
    procedure TestPairsOfUnits80ApartSpread;
    procedure TestBytesHashAsLatin1Units;
  public
    procedure SetupTests; override;
  end;

const
  TEXTS: array[0..7] of UnicodeString = ('', 'key0', 'caf'#$00E9, #$8041#$8042, 'a'#$0100'b', #$65E5#$672C,
    #$D83D#$DE00'x', 'a longer text of Latin-1 units, with '#$00E9' and '#$00FF' in it');

{$PUSH}{$R-}{$Q-}
{ the hash as Goccia.StringHash defines it, in one pass with every unit through StringHashUnit, then the finish }
function FoldedHash(const AText: UnicodeString): Cardinal;
var
  I: Integer;
begin
  Result := StringHashStart;
  for I := 1 to Length(AText) do
    Result := (Result xor StringHashUnit(Ord(AText[I]))) * STRING_HASH_PRIME;
  Result := StringHashFinish(Result);
end;
{$POP}

{ the hash of AText taken in two pieces, the first ACut units long, as Goccia.Core takes a long text }
function HashInTwoPieces(const AText: UnicodeString; ACut: Integer): Cardinal;
var
  P: PWideChar;
  Wide: Cardinal;
begin
  P := PWideChar(AText);
  Wide := 0;
  Result := HashUnitsFrom(StringHashStart, P, ACut, Wide);
  Result := HashUnitsFrom(Result, P + ACut, Length(AText) - ACut, Wide);
  if Wide > $FF then
  begin
    Result := HashFoldedUnitsFrom(StringHashStart, P, ACut);
    Result := HashFoldedUnitsFrom(Result, P + ACut, Length(AText) - ACut);
  end;
  Result := StringHashFinish(Result);
end;

{ 2^ABlocks names of ABlocks blocks, each AZero or AOne }
function BlockNames(const AZero, AOne: UnicodeString; ABlocks: Integer): TNames;
var
  I, B: Integer;
begin
  SetLength(Result, 1 shl ABlocks);
  for I := 0 to High(Result) do
  begin
    Result[I] := 'x';
    for B := 0 to ABlocks - 1 do
      if (I shr B) and 1 = 1 then
        Result[I] := Result[I] + AOne
      else
        Result[I] := Result[I] + AZero;
  end;
end;

{ how many of the 65,536 values the low 16 bits of the names' hashes take }
function DistinctLow16(const ANames: TNames): Integer;
var
  Seen: array of Boolean;
  I: Integer;
  Slot: Cardinal;
begin
  SetLength(Seen, 65536);
  Result := 0;
  for I := 0 to High(ANames) do
  begin
    Slot := HashUnicodeString(ANames[I]) and $FFFF;
    if not Seen[Slot] then
    begin
      Seen[Slot] := True;
      Inc(Result);
    end;
  end;
end;

procedure TStringHashTests.SetupTests;
begin
  Test('HashUnicodeString gives the folded hash, with and without a unit above U+00FF',
    TestTwoPassesGiveTheFoldedHash);
  Test('A text hashed in pieces gives the hash of the whole', TestPiecesGiveTheHashOfTheWhole);
  Test('A unit below U+0100 is taken as it is', TestUnitsBelowU0100AreTakenAsTheyAre);
  Test('The finish adds the high half to the low half', TestFinishAddsTheHighHalf);
  Test('Names that differ only in their units'' high bits do not share the low 16 bits',
    TestHighBitsReachTheLowBits);
  Test('Names built from pairs of units 0x80 apart do not share the low 16 bits', TestPairsOfUnits80ApartSpread);
  Test('Bytes hash as the Latin-1 units of the same values', TestBytesHashAsLatin1Units);
end;

procedure TStringHashTests.TestTwoPassesGiveTheFoldedHash;
var
  I: Integer;
begin
  for I := 0 to High(TEXTS) do
    Expect<Cardinal>(HashUnicodeString(TEXTS[I])).ToBe(FoldedHash(TEXTS[I]));
end;

procedure TStringHashTests.TestPiecesGiveTheHashOfTheWhole;
var
  I, Cut: Integer;
begin
  for I := 0 to High(TEXTS) do
    for Cut := 0 to Length(TEXTS[I]) do
      Expect<Cardinal>(HashInTwoPieces(TEXTS[I], Cut)).ToBe(HashUnicodeString(TEXTS[I]));
end;

procedure TStringHashTests.TestUnitsBelowU0100AreTakenAsTheyAre;
var
  U: Cardinal;
begin
  for U := 0 to $FF do
    Expect<Cardinal>(StringHashUnit(U)).ToBe(U);
end;

procedure TStringHashTests.TestFinishAddsTheHighHalf;
begin
  Expect<Cardinal>(StringHashFinish($12345678)).ToBe($123468AC);
  Expect<Cardinal>(StringHashFinish($FFFFFFFF)).ToBe($0000FFFE);
  Expect<Cardinal>(StringHashFinish(0)).ToBe(0);
end;

procedure TStringHashTests.TestHighBitsReachTheLowBits;
begin
  { "AB" and U+8041 U+8042 differ only in bit 15 of each unit, so FNV-1a without the fold gives every name of these
    blocks the same low 16 bits (#3661). With the fold and the finish, 1,024 names took at least 986 of 65,536 values
    under each of 8,000 seeds tried }
  Expect<Boolean>(DistinctLow16(BlockNames('AB', #$8041#$8042, 10)) > 900).ToBe(True);
end;

procedure TStringHashTests.TestPairsOfUnits80ApartSpread;
begin
  { "A" and U+00C1 differ only in bit 7, and each U+00C1 in place of an "A" flips bit 7 of FNV-1a's low 8 bits and
    leaves the rest, so FNV-1a without the finish gives the names of these blocks two values of the low 8 bits under
    any seed, and at most 512 values of the low 16. With the finish, 1,024 names took at least 979 values under each
    of 8,000 seeds tried }
  Expect<Boolean>(DistinctLow16(BlockNames('A', #$00C1, 10)) > 900).ToBe(True);
end;

procedure TStringHashTests.TestBytesHashAsLatin1Units;
var
  Bytes: RawByteString;
  Units: UnicodeString;
  I: Integer;
begin
  SetLength(Bytes, 256);
  SetLength(Units, 256);
  for I := 0 to 255 do
  begin
    Bytes[I + 1] := AnsiChar(I);
    Units[I + 1] := WideChar(I);
  end;
  Expect<Cardinal>(HashRawByteString(Bytes)).ToBe(HashUnicodeString(Units));
end;

begin
  TestRunnerProgram.AddSuite(TStringHashTests.Create('StringHash'));
  TestRunnerProgram.Run;
  ExitCode := TestResultToExitCode;
end.
