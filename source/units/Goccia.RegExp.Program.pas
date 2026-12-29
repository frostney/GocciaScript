unit Goccia.RegExp.&Program;

{$I Goccia.inc}

interface

uses
  Goccia.UnicodeICU;

type
  TRegExpCodeArray = array of UInt32;

  TGocciaRegExpNamedGroup = record
    Name: string;
    Index: Integer;
  end;

  TGocciaRegExpNamedGroups = array of TGocciaRegExpNamedGroup;

  TRegExpStringSequence = record
    CodePoints: array of Cardinal;
  end;

  TRegExpStringSequenceArray = array of TRegExpStringSequence;

  TRegExpCharRange = TUnicodePropertyRange;
  TRegExpCharRangeArray = TUnicodePropertyRangeArray;

  TRegExpCharClass = record
    Ranges: TRegExpCharRangeArray;
    PageFirstRange: array of Integer;
  end;

  TRegExpCharClassArray = array of TRegExpCharClass;

  TRegExpStringSet = record
    CharClassIndex: Integer;
    Strings: TRegExpStringSequenceArray;
    // The set was compiled with the i flag (v and i together): its strings
    // are stored simple-case-folded, and each input code point is folded
    // before it is compared with them.
    IgnoreCase: Boolean;
  end;

  TRegExpStringSetArray = array of TRegExpStringSet;

const
  REGEXP_CHAR_CLASS_PAGE_BITS = 8;
  REGEXP_CHAR_CLASS_PAGE_COUNT =
    ($10FFFF shr REGEXP_CHAR_CLASS_PAGE_BITS) + 1;

type
  TRegExpStartCheck = record
    Enabled: Boolean;
    HasNonLatin1: Boolean;
    Latin1Bits: array[0..7] of UInt32;
  end;

  TRegExpProgram = record
    Code: TRegExpCodeArray;
    CharClasses: TRegExpCharClassArray;
    CaptureCount: Integer;
    FullUnicode: Boolean;
    StartCheck: TRegExpStartCheck;
    NamedGroups: TGocciaRegExpNamedGroups;
    StringSets: TRegExpStringSetArray;
    // The program reads a capture with RX_BACKREF, so whether a path fails at
    // an instruction and position also depends on the captures it carries.
    HasBackreferences: Boolean;
  end;

function RegExpProgramBytes(const AProgram: TRegExpProgram): Int64;
// Sorts the first ACount ranges and merges those that overlap or touch, in
// place. The ranges up to the first one out of order are not sorted again when
// they are at least half of them: the others are, in a copy that takes at most
// half the size of all. So adding a few ranges to a long sorted list and
// calling this again takes time linear in the list.
procedure NormalizeCharRanges(var ARanges: array of TRegExpCharRange;
  var ACount: Integer);

implementation

procedure SwapCharRanges(var ALeft, ARight: TRegExpCharRange); inline;
var
  Range: TRegExpCharRange;
begin
  Range := ALeft;
  ALeft := ARight;
  ARight := Range;
end;

// Moves the range at ARoot down the heap that ends at ALast.
procedure SiftCharRangeDown(var ARanges: array of TRegExpCharRange;
  ARoot: Integer; const ALast: Integer);
var
  Child: Integer;
begin
  while ARoot * 2 + 1 <= ALast do
  begin
    Child := ARoot * 2 + 1;
    if (Child < ALast) and (ARanges[Child].Lo < ARanges[Child + 1].Lo) then
      Inc(Child);
    if ARanges[ARoot].Lo >= ARanges[Child].Lo then
      Exit;
    SwapCharRanges(ARanges[ARoot], ARanges[Child]);
    ARoot := Child;
  end;
end;

procedure SortCharRanges(var ARanges: array of TRegExpCharRange;
  const ACount: Integer);
var
  I: Integer;
begin
  for I := (ACount - 2) div 2 downto 0 do
    SiftCharRangeDown(ARanges, I, ACount - 1);
  for I := ACount - 1 downto 1 do
  begin
    SwapCharRanges(ARanges[0], ARanges[I]);
    SiftCharRangeDown(ARanges, 0, I - 1);
  end;
end;

// Sorts the ranges from ASortedCount on and merges them with the sorted ones
// before them, from the last place down.
procedure SortCharRangesIntoPrefix(var ARanges: array of TRegExpCharRange;
  const ASortedCount, ACount: Integer);
var
  Added: TRegExpCharRangeArray;
  AddedIndex, I, SortedIndex: Integer;
begin
  SetLength(Added, ACount - ASortedCount);
  for I := 0 to High(Added) do
    Added[I] := ARanges[ASortedCount + I];
  SortCharRanges(Added, Length(Added));
  SortedIndex := ASortedCount - 1;
  AddedIndex := High(Added);
  I := ACount - 1;
  while AddedIndex >= 0 do
  begin
    if (SortedIndex >= 0) and
       (ARanges[SortedIndex].Lo > Added[AddedIndex].Lo) then
    begin
      ARanges[I] := ARanges[SortedIndex];
      Dec(SortedIndex);
    end
    else
    begin
      ARanges[I] := Added[AddedIndex];
      Dec(AddedIndex);
    end;
    Dec(I);
  end;
end;

procedure NormalizeCharRanges(var ARanges: array of TRegExpCharRange;
  var ACount: Integer);
var
  I, Last, SortedCount: Integer;
begin
  SortedCount := 1;
  while (SortedCount < ACount) and
        (ARanges[SortedCount - 1].Lo <= ARanges[SortedCount].Lo) do
    Inc(SortedCount);
  if SortedCount < ACount - SortedCount then
    SortCharRanges(ARanges, ACount)
  else if SortedCount < ACount then
    SortCharRangesIntoPrefix(ARanges, SortedCount, ACount);
  if ACount <= 1 then
    Exit;
  Last := 0;
  for I := 1 to ACount - 1 do
    if ARanges[I].Lo <= ARanges[Last].Hi + 1 then
    begin
      if ARanges[I].Hi > ARanges[Last].Hi then
        ARanges[Last].Hi := ARanges[I].Hi;
    end
    else
    begin
      Inc(Last);
      ARanges[Last] := ARanges[I];
    end;
  ACount := Last + 1;
end;

function RegExpProgramBytes(const AProgram: TRegExpProgram): Int64;
var
  CharacterClass: TRegExpCharClass;
  Group: TGocciaRegExpNamedGroup;
  StringSet: TRegExpStringSet;
  Sequence: TRegExpStringSequence;
begin
  Result := Int64(Length(AProgram.Code)) * SizeOf(UInt32) +
    Int64(Length(AProgram.CharClasses)) * SizeOf(TRegExpCharClass) +
    Int64(Length(AProgram.NamedGroups)) * SizeOf(TGocciaRegExpNamedGroup) +
    Int64(Length(AProgram.StringSets)) * SizeOf(TRegExpStringSet);
  for CharacterClass in AProgram.CharClasses do
    Inc(Result, Int64(Length(CharacterClass.Ranges)) * SizeOf(TRegExpCharRange) +
      Int64(Length(CharacterClass.PageFirstRange)) * SizeOf(Integer));
  for Group in AProgram.NamedGroups do
    Inc(Result, Int64(Length(Group.Name)) * SizeOf(Char));
  for StringSet in AProgram.StringSets do
  begin
    Inc(Result, Int64(Length(StringSet.Strings)) * SizeOf(TRegExpStringSequence));
    for Sequence in StringSet.Strings do
      Inc(Result, Int64(Length(Sequence.CodePoints)) * SizeOf(Cardinal));
  end;
end;

end.
