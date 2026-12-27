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
    procedure TestUnitsBelowU0100AreTakenAsTheyAre;
    procedure TestHighBitsReachTheLowBits;
    procedure TestBytesHashAsLatin1Units;
  public
    procedure SetupTests; override;
  end;

{$PUSH}{$R-}{$Q-}
{ the hash as Goccia.StringHash defines it, in one pass with every unit through StringHashUnit }
function FoldedHash(const AText: UnicodeString): Cardinal;
var
  I: Integer;
begin
  Result := StringHashStart;
  for I := 1 to Length(AText) do
    Result := (Result xor StringHashUnit(Ord(AText[I]))) * STRING_HASH_PRIME;
end;
{$POP}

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

procedure TStringHashTests.SetupTests;
begin
  Test('HashUnicodeString gives the folded hash, with and without a unit above U+00FF',
    TestTwoPassesGiveTheFoldedHash);
  Test('A unit below U+0100 is taken as it is', TestUnitsBelowU0100AreTakenAsTheyAre);
  Test('Names that differ only in their units'' high bits do not share the low 16 bits',
    TestHighBitsReachTheLowBits);
  Test('Bytes hash as the Latin-1 units of the same values', TestBytesHashAsLatin1Units);
end;

procedure TStringHashTests.TestTwoPassesGiveTheFoldedHash;
const
  TEXTS: array[0..6] of UnicodeString = ('', 'key0', 'caf'#$00E9, #$8041#$8042, 'a'#$0100'b', #$65E5#$672C,
    #$D83D#$DE00'x');
var
  I: Integer;
begin
  for I := 0 to High(TEXTS) do
    Expect<Cardinal>(HashUnicodeString(TEXTS[I])).ToBe(FoldedHash(TEXTS[I]));
end;

procedure TStringHashTests.TestUnitsBelowU0100AreTakenAsTheyAre;
var
  U: Cardinal;
begin
  for U := 0 to $FF do
    Expect<Cardinal>(StringHashUnit(U)).ToBe(U);
end;

procedure TStringHashTests.TestHighBitsReachTheLowBits;
var
  Names: TNames;
  Seen: array of Boolean;
  I, Distinct: Integer;
  Slot: Cardinal;
begin
  { "AB" and U+8041 U+8042 differ only in bit 15 of each unit, so FNV-1a without the fold gives every name of these
    blocks the same low 15 bits (#3661); with it, 1,024 names fall into about 1,016 of 65,536 values }
  Names := BlockNames('AB', #$8041#$8042, 10);
  SetLength(Seen, 65536);
  Distinct := 0;
  for I := 0 to High(Names) do
  begin
    Slot := HashUnicodeString(Names[I]) and $FFFF;
    if not Seen[Slot] then
    begin
      Seen[Slot] := True;
      Inc(Distinct);
    end;
  end;
  Expect<Boolean>(Distinct > 960).ToBe(True);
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
