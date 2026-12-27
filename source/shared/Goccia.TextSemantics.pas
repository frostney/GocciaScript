unit Goccia.TextSemantics;

{$I Goccia.inc}

interface

uses
  Classes,
  StrUtils,
  SysUtils;

type
  TReplacementCapture = record
    Text: string;
    Matched: Boolean;
  end;

  TReplacementNamedCapture = record
    Name: string;
    Text: string;
    Matched: Boolean;
  end;

const
  MAX_UNICODE_CODE_POINT = $10FFFF;
  UNICODE_REPLACEMENT_CODE_POINT = $FFFD;
  UNICODE_REPLACEMENT_CHARACTER = #$FFFD;

function CodePointSequenceLengthAt(const AText: string;
  const AIndex: Integer): Integer;
function TryReadCodePointAt(const AText: string; const AIndex: Integer;
  out ACodePoint: Cardinal; out AByteLength: Integer): Boolean;
function TryReadCodePointAtAllowSurrogates(const AText: string;
  const AIndex: Integer; out ACodePoint: Cardinal;
  out AByteLength: Integer): Boolean;
function DescribeCharacterAt(const AText: string;
  const AIndex: Integer): string;
function CharacterMatchesAt(const AText: string; const AIndex: Integer;
  const ACharacter: string): Boolean;
function SameCharacterAt(const ALeft: string; const ALeftIndex: Integer;
  const ARight: string; const ARightIndex: Integer;
  out ALength: Integer): Boolean;
function IsUnicodeSurrogateCodePoint(const ACodePoint: Cardinal): Boolean; {$IFDEF FPC}inline;{$ENDIF}
function HasSurrogateCodeUnit(const AText: string): Boolean;
function IsECMAScriptWhitespaceCodePoint(const ACodePoint: Cardinal): Boolean;
function TrimECMAScriptWhitespace(const AText: string): string;
function TrimECMAScriptWhitespaceStart(const AText: string): string;
function TrimECMAScriptWhitespaceEnd(const AText: string): string;
function IsWellFormedUTF16(const AText: string): Boolean;
function ToWellFormedUTF16(const AText: string): string;
function UnicodeCodePointLength(const AText: string): Integer;
function UnicodeCodePointAt(const AText: string; const AIndex: Integer): string;
function UTF16CodeUnitToString(const ACodeUnit: Cardinal): string;
function UTF16CodeUnitPairToString(const AFirst, ASecond: Cardinal): string;
function UTF16CodeUnitLength(const AText: string): Integer;
function UTF16CodeUnitAt(const AText: string; const AIndex: Integer): string;
function UTF16StringsEqual(const ALeft, ARight: string): Boolean;
function UTF16StringHash(const AText: string): Cardinal;
function TryUTF16CodePointValueAt(const AText: string; const AIndex: Integer;
  out ACodePoint: Cardinal): Boolean;
function UTF16Substring(const AText: string; const AStart,
  ACount: Integer): string;
function RepeatUTF16String(const AText: string;
  const ACount: Integer): string;
function UTF16IndexOf(const AText, ASearch: string;
  const AStart: Integer = 0): Integer;
function UTF16LastIndexOf(const AText, ASearch: string;
  const AStart: Integer): Integer;
type
  TTextCancelCheck = function: Boolean;
  // cmrTurkic: the languages az and tr. cmrLithuanian: lt.
  TCaseMappingRules = (cmrDefault, cmrTurkic, cmrLithuanian);

function ECMAScriptDefaultLowerCase(const AText: string): string;
function ECMAScriptDefaultUpperCase(const AText: string): string;
// The whole text in upper or lower case, by Unicode's default case mapping and
// the entries SpecialCasing.txt adds to it for ARules. False, with an empty
// AResult, once ACancel (nil: never) answers True.
function TryMapECMAScriptCaseChars(const AChars: PWideChar;
  const ALength: Integer; const AUppercase: Boolean;
  const ARules: TCaseMappingRules; const ACancel: TTextCancelCheck;
  out AResult: string): Boolean;
function AdvanceUTF16StringIndex(const AText: string; const AIndex: Integer;
  const AUnicode: Boolean): Integer;
function ExpandReplacementPattern(const AReplacement, AMatched,
  AInput: string; const AMatchStart: Integer;
  const ACaptures: array of TReplacementCapture;
  const ANamedCaptures: array of TReplacementNamedCapture): string;
type
  { The look a pass over a whole text (a line split, a newline rewrite)
    takes every TEXT_PASS_STEP code units, for a caller whose work may be
    stopped part way: it stops the pass by raising, and the pass frees what
    it made. }
  TTextPassStep = procedure;

const
  TEXT_PASS_STEP = 16384;

function CreateTextLines(const AText: string;
  const AStep: TTextPassStep = nil): TStringList;
function CreateECMAScriptSourceLines(const AText: string;
  const AStep: TTextPassStep = nil): TStringList;
function CreateFileTextLines(const AText: string;
  const AStep: TTextPassStep = nil): TStringList;
function NormalizeNewlinesToLF(const AText: string;
  const AStep: TTextPassStep = nil): string;
{ AText with each LF as the platform's line break (sLineBreak): itself where that is LF. Unlike FPC's StringReplace,
  it never passes the text through the system code page. }
function LFToNativeLineBreaks(const AText: string): string;
function StringListToSourceText(const ALines: TStrings): string;
{ ALines as source text for the engine: the text a source list keeps
  (CreateTextLines and the other Create*Lines), or else its lines' UTF-8 bytes
  (TStringList holds AnsiString) decoded by UTF8DecodeKeepingNoncharacters, so
  neither the system code page nor U+FFFE and U+FFFF change the text }
function StringListToEngineSourceText(const ALines: TStrings): UnicodeString;
function StringListToLFText(const ALines: TStrings): string;
{ A copy of ALines with the same lines. When ALines keeps its text
  (CreateTextLines and the other Create*Lines) the copy keeps the same text,
  so StringListToEngineSourceText gives it exactly whatever the system code
  page; the lines themselves are AnsiString and lose a lone surrogate. }
function CopySourceLines(const ALines: TStrings): TStringList;
{ Line AIndex (from 0) of ALines as text. A list that keeps its text (CreateTextLines and the other Create*Lines) gives
  the line from that text, so the system code page, which the AnsiString items pass through, never changes it; any
  other list gives the item. }
function SourceLineText(const ALines: TStrings; const AIndex: Integer): string;

implementation

uses
  Math,

  Generated.UnicodeCaseData,
  Generated.UnicodeNormalizationData,

  Goccia.ProcessEncoding,
  Goccia.StringBuffer,
  Goccia.TextEncoding;

type
  TSourceTextStringList = class(TStringList)
  private
    FSourceText: string;
    FSourceTextValid: Boolean;
    { where each line starts in FSourceText, and its length, recorded as SplitSourceLines split it }
    FLineStarts, FLineLengths: array of Integer;
  protected
    procedure Changed; override;
  public
    function HasSourceText: Boolean;
    { line AIndex as the text has it; False once the list no longer holds the text's lines }
    function TryLineText(const AIndex: Integer; out ALine: string): Boolean;
    property SourceText: string read FSourceText;
  end;

function IsLineOrParagraphSeparatorAt(const AText: string;
  const AIndex: Integer): Boolean;
begin
  Result := (AIndex >= 1) and (AIndex <= Length(AText)) and
    ((AText[AIndex] = Char($2028)) or (AText[AIndex] = Char($2029)));
end;

procedure TSourceTextStringList.Changed;
begin
  inherited Changed;
  FSourceText := '';
  FSourceTextValid := False;
  FLineStarts := nil;
  FLineLengths := nil;
end;

function TSourceTextStringList.TryLineText(const AIndex: Integer; out ALine: string): Boolean;
begin
  ALine := '';
  Result := FSourceTextValid and (AIndex >= 0) and (AIndex < Length(FLineStarts));
  if Result then
    ALine := Copy(FSourceText, FLineStarts[AIndex], FLineLengths[AIndex]);
end;

function TSourceTextStringList.HasSourceText: Boolean;
begin
  Result := FSourceTextValid;
end;

function IsHighSurrogateCodeUnit(const ACodeUnit: Cardinal): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := (ACodeUnit >= $D800) and (ACodeUnit <= $DBFF);
end;

function IsLowSurrogateCodeUnit(const ACodeUnit: Cardinal): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := (ACodeUnit >= $DC00) and (ACodeUnit <= $DFFF);
end;

function TryReadCodePointAt(const AText: string; const AIndex: Integer;
  out ACodePoint: Cardinal; out AByteLength: Integer): Boolean;
var
  FirstCodeUnit, SecondCodeUnit: Cardinal;
begin
  Result := False;
  ACodePoint := 0;
  AByteLength := 1;
  if (AIndex < 1) or (AIndex > Length(AText)) then
    Exit;
  FirstCodeUnit := Ord(AText[AIndex]);
  if IsLowSurrogateCodeUnit(FirstCodeUnit) then
    Exit;
  if IsHighSurrogateCodeUnit(FirstCodeUnit) then
  begin
    if AIndex >= Length(AText) then
      Exit;
    SecondCodeUnit := Ord(AText[AIndex + 1]);
    if not IsLowSurrogateCodeUnit(SecondCodeUnit) then
      Exit;
    ACodePoint := $10000 + ((FirstCodeUnit - $D800) shl 10) +
      (SecondCodeUnit - $DC00);
    AByteLength := 2;
  end
  else
    ACodePoint := FirstCodeUnit;
  Result := True;
end;

function TryReadCodePointAtAllowSurrogates(const AText: string;
  const AIndex: Integer; out ACodePoint: Cardinal;
  out AByteLength: Integer): Boolean;
begin
  if TryReadCodePointAt(AText, AIndex, ACodePoint, AByteLength) then
    Exit(True);
  if (AIndex >= 1) and (AIndex <= Length(AText)) then
  begin
    ACodePoint := Ord(AText[AIndex]);
    AByteLength := 1;
    Exit(True);
  end;
  ACodePoint := 0;
  AByteLength := 0;
  Result := False;
end;

// The character at code unit AIndex as an error message names it: the whole
// code point, so a character outside the BMP keeps both halves of its
// surrogate pair, or U+XXXX for an unpaired surrogate, which an exception's
// message cannot carry (the reader would see U+FFFD in its place).
function DescribeCharacterAt(const AText: string;
  const AIndex: Integer): string;
var
  CodePoint: Cardinal;
  CodeUnits: Integer;
begin
  if (AIndex < 1) or (AIndex > Length(AText)) then
    Exit('');
  if TryReadCodePointAt(AText, AIndex, CodePoint, CodeUnits) then
    Result := Copy(AText, AIndex, CodeUnits)
  else
    Result := Format('U+%.4X', [Ord(AText[AIndex])]);
end;

// Whether the character that starts at code unit AIndex is ACharacter, one
// character as CodePointSequenceLengthAt counts it: a surrogate pair, or one
// code unit, an unpaired surrogate included. The halves of a pair are never a
// character of their own, so an unpaired surrogate matches neither of them.
function CharacterMatchesAt(const AText: string; const AIndex: Integer;
  const ACharacter: string): Boolean;
var
  CharLength, Offset: Integer;
begin
  CharLength := Length(ACharacter);
  if (CharLength = 0) or (AIndex < 1) or
     (AIndex + CharLength - 1 > Length(AText)) then
    Exit(False);
  if (AIndex > 1) and IsLowSurrogateCodeUnit(Ord(AText[AIndex])) and
     IsHighSurrogateCodeUnit(Ord(AText[AIndex - 1])) then
    Exit(False);
  if CodePointSequenceLengthAt(AText, AIndex) <> CharLength then
    Exit(False);
  for Offset := 0 to CharLength - 1 do
    if AText[AIndex + Offset] <> ACharacter[Offset + 1] then
      Exit(False);
  Result := True;
end;

// Whether the character that starts at ALeftIndex in ALeft is the one that
// starts at ARightIndex in ARight, with its length in code units in ALength
// (0 when they differ). Both indexes start a character, as a walk a
// character at a time leaves them.
function SameCharacterAt(const ALeft: string; const ALeftIndex: Integer;
  const ARight: string; const ARightIndex: Integer;
  out ALength: Integer): Boolean;
var
  Offset: Integer;
begin
  ALength := CodePointSequenceLengthAt(ALeft, ALeftIndex);
  Result := (ALength > 0) and
    (ALength = CodePointSequenceLengthAt(ARight, ARightIndex));
  Offset := 0;
  while Result and (Offset < ALength) do
  begin
    Result := ALeft[ALeftIndex + Offset] = ARight[ARightIndex + Offset];
    Inc(Offset);
  end;
  if not Result then
    ALength := 0;
end;

function CodePointSequenceLengthAt(const AText: string;
  const AIndex: Integer): Integer;
var
  ByteLength: Integer;
  CodePoint: Cardinal;
begin
  if (AIndex < 1) or (AIndex > Length(AText)) then
    Exit(0);
  if TryReadCodePointAt(AText, AIndex, CodePoint, ByteLength) then
    Exit(ByteLength);
  Result := 1;
end;

function IsUnicodeSurrogateCodePoint(const ACodePoint: Cardinal): Boolean;
begin
  Result := (ACodePoint >= $D800) and (ACodePoint <= $DFFF);
end;

// Whether AText holds a surrogate code unit, paired or not: without one,
// every code unit of AText is a whole character.
function HasSurrogateCodeUnit(const AText: string): Boolean;
var
  Index: Integer;
begin
  for Index := 1 to Length(AText) do
    if IsUnicodeSurrogateCodePoint(Ord(AText[Index])) then
      Exit(True);
  Result := False;
end;

function IsECMAScriptWhitespaceCodePoint(const ACodePoint: Cardinal): Boolean;
begin
  case ACodePoint of
    $0009,
    $000A,
    $000B,
    $000C,
    $000D,
    $0020,
    $00A0,
    $1680,
    $2028,
    $2029,
    $202F,
    $205F,
    $3000,
    $FEFF:
      Exit(True);
    $2000..$200A:
      Exit(True);
  end;
  Result := False;
end;

function IsECMAScriptWhitespaceAt(const AText: string; const AIndex: Integer;
  out AByteLength: Integer): Boolean;
var
  CodePoint: Cardinal;
begin
  Result := TryReadCodePointAt(AText, AIndex, CodePoint, AByteLength) and
    IsECMAScriptWhitespaceCodePoint(CodePoint);
  if not Result then
    AByteLength := 1;
end;

function TrimECMAScriptWhitespaceStart(const AText: string): string;
var
  ByteLength: Integer;
  StartIndex: Integer;
begin
  StartIndex := 1;
  while (StartIndex <= Length(AText)) and
        IsECMAScriptWhitespaceAt(AText, StartIndex, ByteLength) do
    Inc(StartIndex, ByteLength);
  Result := Copy(AText, StartIndex, MaxInt);
end;

function TrimECMAScriptWhitespaceEnd(const AText: string): string;
var
  ByteLength: Integer;
  EndIndex: Integer;
  Index: Integer;
begin
  EndIndex := 0;
  Index := 1;
  while Index <= Length(AText) do
  begin
    if not IsECMAScriptWhitespaceAt(AText, Index, ByteLength) then
      EndIndex := Index + ByteLength - 1;
    Inc(Index, ByteLength);
  end;
  Result := Copy(AText, 1, EndIndex);
end;

function TrimECMAScriptWhitespace(const AText: string): string;
begin
  Result := TrimECMAScriptWhitespaceEnd(
    TrimECMAScriptWhitespaceStart(AText));
end;


function IsWellFormedUTF16(const AText: string): Boolean;
var
  Index: Integer;
begin
  Index := 1;
  while Index <= Length(AText) do
  begin
    if IsLowSurrogateCodeUnit(Ord(AText[Index])) then
      Exit(False);
    if IsHighSurrogateCodeUnit(Ord(AText[Index])) then
    begin
      if (Index = Length(AText)) or
         not IsLowSurrogateCodeUnit(Ord(AText[Index + 1])) then
        Exit(False);
      Inc(Index, 2);
    end
    else
      Inc(Index);
  end;
  Result := True;
end;

function ToWellFormedUTF16(const AText: string): string;
var
  Buffer: TStringBuffer;
  Index: Integer;
begin
  Buffer := TStringBuffer.Create(Length(AText));
  Index := 1;
  while Index <= Length(AText) do
  begin
    if IsHighSurrogateCodeUnit(Ord(AText[Index])) then
    begin
      if (Index < Length(AText)) and
         IsLowSurrogateCodeUnit(Ord(AText[Index + 1])) then
      begin
        Buffer.AppendChar(AText[Index]);
        Buffer.AppendChar(AText[Index + 1]);
        Inc(Index, 2);
      end
      else
      begin
        Buffer.AppendChar(Char($FFFD));
        Inc(Index);
      end;
    end
    else if IsLowSurrogateCodeUnit(Ord(AText[Index])) then
    begin
      Buffer.AppendChar(Char($FFFD));
      Inc(Index);
    end
    else
    begin
      Buffer.AppendChar(AText[Index]);
      Inc(Index);
    end;
  end;
  Result := Buffer.ToString;
end;

function UnicodeCodePointLength(const AText: string): Integer;
var
  Index: Integer;
begin
  Result := 0;
  Index := 1;
  while Index <= Length(AText) do
  begin
    if IsHighSurrogateCodeUnit(Ord(AText[Index])) and
       (Index < Length(AText)) and
       IsLowSurrogateCodeUnit(Ord(AText[Index + 1])) then
      Inc(Index, 2)
    else
      Inc(Index);
    Inc(Result);
  end;
end;

function UnicodeCodePointAt(const AText: string; const AIndex: Integer): string;
var
  CodePointIndex, Index: Integer;
begin
  if AIndex < 0 then
    Exit('');
  CodePointIndex := 0;
  Index := 1;
  while Index <= Length(AText) do
  begin
    if CodePointIndex = AIndex then
    begin
      if IsHighSurrogateCodeUnit(Ord(AText[Index])) and
         (Index < Length(AText)) and
         IsLowSurrogateCodeUnit(Ord(AText[Index + 1])) then
        Exit(Copy(AText, Index, 2));
      Exit(AText[Index]);
    end;
    if IsHighSurrogateCodeUnit(Ord(AText[Index])) and
       (Index < Length(AText)) and
       IsLowSurrogateCodeUnit(Ord(AText[Index + 1])) then
      Inc(Index, 2)
    else
      Inc(Index);
    Inc(CodePointIndex);
  end;
  Result := '';
end;

function UTF16CodeUnitToString(const ACodeUnit: Cardinal): string;
begin
  Result := Char(ACodeUnit and $FFFF);
end;

function UTF16CodeUnitPairToString(const AFirst, ASecond: Cardinal): string;
begin
  Result := Char(AFirst and $FFFF) + Char(ASecond and $FFFF);
end;

function UTF16StringsEqual(const ALeft, ARight: string): Boolean;
begin
  Result := ALeft = ARight;
end;

function UTF16StringHash(const AText: string): Cardinal;
var
  I: Integer;
begin
  Result := 5381;
  for I := 1 to Length(AText) do
    Result := Cardinal((UInt64(Result) * 33 + Ord(AText[I])) and $FFFFFFFF);
end;

function UTF16CodeUnitLength(const AText: string): Integer;
begin
  Result := Length(AText);
end;

function UTF16CodeUnitAt(const AText: string; const AIndex: Integer): string;
begin
  if (AIndex < 0) or (AIndex >= Length(AText)) then
    Exit('');
  Result := AText[AIndex + 1];
end;

function TryUTF16CodePointValueAt(const AText: string;
  const AIndex: Integer; out ACodePoint: Cardinal): Boolean;
var
  FirstCodeUnit, SecondCodeUnit: Cardinal;
begin
  ACodePoint := 0;
  if (AIndex < 0) or (AIndex >= Length(AText)) then
    Exit(False);
  FirstCodeUnit := Ord(AText[AIndex + 1]);
  if IsHighSurrogateCodeUnit(FirstCodeUnit) and
     (AIndex + 1 < Length(AText)) then
  begin
    SecondCodeUnit := Ord(AText[AIndex + 2]);
    if IsLowSurrogateCodeUnit(SecondCodeUnit) then
    begin
      ACodePoint := $10000 + ((FirstCodeUnit - $D800) shl 10) +
        (SecondCodeUnit - $DC00);
      Exit(True);
    end;
  end;
  ACodePoint := FirstCodeUnit;
  Result := True;
end;

function UTF16Substring(const AText: string; const AStart,
  ACount: Integer): string;
var
  Count, StartIndex: Integer;
begin
  StartIndex := Max(0, Min(AStart, Length(AText)));
  Count := Max(0, Min(ACount, Length(AText) - StartIndex));
  Result := Copy(AText, StartIndex + 1, Count);
end;

function RepeatUTF16String(const AText: string;
  const ACount: Integer): string;
var
  Buffer: TStringBuffer;
  I: Integer;
begin
  if (AText = '') or (ACount <= 0) then
    Exit('');
  if ACount = 1 then
    Exit(AText);

  Buffer := TStringBuffer.Create(Length(AText) * ACount);
  for I := 1 to ACount do
    Buffer.Append(AText);
  Result := Buffer.ToString;
end;

function UTF16IndexOf(const AText, ASearch: string;
  const AStart: Integer): Integer;
var
  MatchPosition, StartIndex: Integer;
begin
  StartIndex := Max(0, Min(AStart, Length(AText)));
  if ASearch = '' then
    Exit(StartIndex);
  MatchPosition := PosEx(ASearch, AText, StartIndex + 1);
  if MatchPosition = 0 then
    Exit(-1);
  Result := MatchPosition - 1;
end;

function UTF16LastIndexOf(const AText, ASearch: string;
  const AStart: Integer): Integer;
var
  I, StartIndex: Integer;
begin
  StartIndex := Max(0, Min(AStart, Length(AText)));
  if ASearch = '' then
    Exit(StartIndex);
  for I := Min(StartIndex, Length(AText) - Length(ASearch)) downto 0 do
    if Copy(AText, I + 1, Length(ASearch)) = ASearch then
      Exit(I);
  Result := -1;
end;

const
  CASE_MAP_POLL_STEPS = 4096;
  CASE_MAP_INITIAL_CAPACITY_CAP = 65536;
  COMBINING_CLASS_ABOVE = 230;
  COMBINING_DOT_ABOVE = $0307;

procedure ReadCodePointCharsAllowSurrogates(const AChars: PWideChar;
  const ALength, AIndex: Integer; out ACodePoint: Cardinal;
  out ACodeUnitLength: Integer); {$IFDEF FPC}inline;{$ENDIF}
var
  FirstUnit, SecondUnit: Word;
begin
  FirstUnit := Ord(AChars[AIndex]);
  ACodePoint := FirstUnit;
  ACodeUnitLength := 1;
  if IsHighSurrogateCodeUnit(FirstUnit) and (AIndex + 1 < ALength) then
  begin
    SecondUnit := Ord(AChars[AIndex + 1]);
    if IsLowSurrogateCodeUnit(SecondUnit) then
    begin
      ACodePoint := $10000 + ((Cardinal(FirstUnit) - $D800) shl 10) +
        (Cardinal(SecondUnit) - $DC00);
      ACodeUnitLength := 2;
    end;
  end;
end;

function TryHasCasedCodePointBeforeChars(const AChars: PWideChar;
  const ALength, AIndex: Integer; const ACancel: TTextCancelCheck;
  out AFound: Boolean): Boolean;
var
  CodePoint: Cardinal;
  CodeUnitLength, I, PollLeft: Integer;
begin
  AFound := False;
  I := AIndex - 1;
  PollLeft := CASE_MAP_POLL_STEPS;
  while I >= 0 do
  begin
    if IsLowSurrogateCodeUnit(Ord(AChars[I])) and (I > 0) and
       IsHighSurrogateCodeUnit(Ord(AChars[I - 1])) then
      Dec(I);
    ReadCodePointCharsAllowSurrogates(AChars, ALength, I, CodePoint,
      CodeUnitLength);
    if not IsUnicodeCaseIgnorable(CodePoint) then
    begin
      AFound := IsUnicodeCased(CodePoint);
      Exit(True);
    end;
    Dec(I);
    Dec(PollLeft);
    if PollLeft = 0 then
    begin
      PollLeft := CASE_MAP_POLL_STEPS;
      if Assigned(ACancel) and ACancel() then
        Exit(False);
    end;
  end;
  Result := True;
end;

function TryHasCasedCodePointAfterChars(const AChars: PWideChar;
  const ALength, AIndex: Integer; const ACancel: TTextCancelCheck;
  out AFound: Boolean): Boolean;
var
  CodePoint: Cardinal;
  CodeUnitLength, I, PollLeft: Integer;
begin
  AFound := False;
  I := AIndex;
  PollLeft := CASE_MAP_POLL_STEPS;
  while I < ALength do
  begin
    ReadCodePointCharsAllowSurrogates(AChars, ALength, I, CodePoint,
      CodeUnitLength);
    if not IsUnicodeCaseIgnorable(CodePoint) then
    begin
      AFound := IsUnicodeCased(CodePoint);
      Exit(True);
    end;
    Inc(I, CodeUnitLength);
    Dec(PollLeft);
    if PollLeft = 0 then
    begin
      PollLeft := CASE_MAP_POLL_STEPS;
      if Assigned(ACancel) and ACancel() then
        Exit(False);
    end;
  end;
  Result := True;
end;

procedure EnsureCaseOutputCapacity(var AResult: string; var ACapacity: Integer;
  const ARequired: Integer);
var
  NewCapacity: Int64;
begin
  if ARequired <= ACapacity then
    Exit;
  NewCapacity := ACapacity;
  if NewCapacity < 16 then
    NewCapacity := 16;
  while NewCapacity < ARequired do
    NewCapacity := NewCapacity * 2;
  if NewCapacity > High(Integer) then
    NewCapacity := ARequired;
  ACapacity := Integer(NewCapacity);
  SetLength(AResult, ACapacity);
end;

// The nearest code point of combining class 0 or 230 from AIndex on, or before
// AIndex when ABackward, and 0 where there is none: the contexts of
// SpecialCasing.txt's az, lt and tr entries look past every other one.
function TryNearestAboveOrBaseChars(const AChars: PWideChar;
  const ALength, AIndex: Integer; const ABackward: Boolean;
  const ACancel: TTextCancelCheck; out AFound: Cardinal): Boolean;
var
  CodeUnitLength, I, PollLeft: Integer;
begin
  I := AIndex;
  if ABackward then
    Dec(I);
  PollLeft := CASE_MAP_POLL_STEPS;
  while (I >= 0) and (I < ALength) do
  begin
    if ABackward and (I > 0) and
       IsLowSurrogateCodeUnit(Ord(AChars[I])) and
       IsHighSurrogateCodeUnit(Ord(AChars[I - 1])) then
      Dec(I);
    ReadCodePointCharsAllowSurrogates(AChars, ALength, I, AFound,
      CodeUnitLength);
    if UnicodeCanonicalCombiningClass(AFound) in
       [0, COMBINING_CLASS_ABOVE] then
      Exit(True);
    if ABackward then
      Dec(I)
    else
      Inc(I, CodeUnitLength);
    Dec(PollLeft);
    if PollLeft = 0 then
    begin
      PollLeft := CASE_MAP_POLL_STEPS;
      if Assigned(ACancel) and ACancel() then
        Exit(False);
    end;
  end;
  AFound := 0;
  Result := True;
end;

// The code units TryMapLanguageCase may map.
function MayHaveLanguageCase(const ACodeUnit: WideChar): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  case Ord(ACodeUnit) of
    Ord('I'), Ord('J'), Ord('i'), $00CC, $00CD, $0128, $012E, $0130,
    COMBINING_DOT_ABOVE:
      Result := True;
  else
    Result := False;
  end;
end;

// The entry SpecialCasing.txt has under ARules for the code unit at AIndex:
// AMapped is False where the default mapping holds.
function TryMapLanguageCase(const AChars: PWideChar;
  const ALength, AIndex: Integer; const AUppercase: Boolean;
  const ARules: TCaseMappingRules; const ACancel: TTextCancelCheck;
  out AMapped: Boolean; out AMapping: string): Boolean;
var
  Nearest: Cardinal;
  CodeUnit: WideChar;
begin
  AMapped := False;
  AMapping := '';
  Result := True;
  CodeUnit := AChars[AIndex];
  if AUppercase then
  begin
    if ARules = cmrTurkic then
    begin
      AMapped := CodeUnit = 'i';
      AMapping := #$0130;
    end
    else if CodeUnit = WideChar(COMBINING_DOT_ABOVE) then
    begin
      // After_Soft_Dotted: the dot goes
      Result := TryNearestAboveOrBaseChars(AChars, ALength, AIndex, True,
        ACancel, Nearest);
      AMapped := IsUnicodeSoftDotted(Nearest);
    end;
    Exit;
  end;

  if ARules = cmrTurkic then
  begin
    case Ord(CodeUnit) of
      Ord('I'):
        begin
          // Not_Before_Dot
          Result := TryNearestAboveOrBaseChars(AChars, ALength, AIndex + 1,
            False, ACancel, Nearest);
          AMapped := Nearest <> COMBINING_DOT_ABOVE;
          AMapping := #$0131;
        end;
      $0130:
        begin
          AMapped := True;
          AMapping := 'i';
        end;
      COMBINING_DOT_ABOVE:
        begin
          // After_I: the dot goes
          Result := TryNearestAboveOrBaseChars(AChars, ALength, AIndex, True,
            ACancel, Nearest);
          AMapped := Nearest = Ord('I');
        end;
    end;
    Exit;
  end;

  AMapped := True;
  case Ord(CodeUnit) of
    $00CC:
      AMapping := 'i'#$0307#$0300;
    $00CD:
      AMapping := 'i'#$0307#$0301;
    $0128:
      AMapping := 'i'#$0307#$0303;
    Ord('I'), Ord('J'), $012E:
      begin
        // More_Above
        Result := TryNearestAboveOrBaseChars(AChars, ALength, AIndex + 1,
          False, ACancel, Nearest);
        AMapped := UnicodeCanonicalCombiningClass(Nearest) =
          COMBINING_CLASS_ABOVE;
        if CodeUnit = #$012E then
          AMapping := #$012F#$0307
        else
          AMapping := WideChar(Ord(CodeUnit) + 32) + #$0307;
      end;
  else
    AMapped := False;
  end;
end;

function TryMapECMAScriptCaseChars(const AChars: PWideChar;
  const ALength: Integer; const AUppercase: Boolean;
  const ARules: TCaseMappingRules; const ACancel: TTextCancelCheck;
  out AResult: string): Boolean;
var
  CodePoint: Cardinal;
  CodeUnitLength, I, OutLen, OutCap, MapLen, PollLeft: Integer;
  HasBefore, HasAfter, Mapped: Boolean;
  Mapping: string;
begin
  AResult := '';
  if ALength <= 0 then
    Exit(True);

  OutCap := ALength;
  if OutCap > CASE_MAP_INITIAL_CAPACITY_CAP then
    OutCap := CASE_MAP_INITIAL_CAPACITY_CAP;
  SetLength(AResult, OutCap);
  OutLen := 0;
  I := 0;
  PollLeft := CASE_MAP_POLL_STEPS;
  while I < ALength do
  begin
    if (ARules <> cmrDefault) and MayHaveLanguageCase(AChars[I]) then
    begin
      if not TryMapLanguageCase(AChars, ALength, I, AUppercase, ARules,
        ACancel, Mapped, Mapping) then
      begin
        AResult := '';
        Exit(False);
      end;
      if Mapped then
      begin
        MapLen := Length(Mapping);
        if OutLen + MapLen > OutCap then
          EnsureCaseOutputCapacity(AResult, OutCap, OutLen + MapLen);
        if MapLen > 0 then
          Move(Mapping[1], AResult[OutLen + 1], MapLen * SizeOf(WideChar));
        Inc(OutLen, MapLen);
        Inc(I);
        Dec(PollLeft);
        if PollLeft = 0 then
        begin
          PollLeft := CASE_MAP_POLL_STEPS;
          if Assigned(ACancel) and ACancel() then
          begin
            AResult := '';
            Exit(False);
          end;
        end;
        Continue;
      end;
    end;

    CodePoint := Ord(AChars[I]);
    if CodePoint <= $FF then
    begin
      if AUppercase then
      begin
        if CodePoint = $DF then
        begin
          if OutLen + 2 > OutCap then
            EnsureCaseOutputCapacity(AResult, OutCap, OutLen + 2);
          AResult[OutLen + 1] := 'S';
          AResult[OutLen + 2] := 'S';
          Inc(OutLen, 2);
        end
        else
        begin
          if OutLen + 1 > OutCap then
            EnsureCaseOutputCapacity(AResult, OutCap, OutLen + 1);
          Inc(OutLen);
          if ((CodePoint >= $61) and (CodePoint <= $7A)) or
             ((CodePoint >= $E0) and (CodePoint <= $F6)) or
             ((CodePoint >= $F8) and (CodePoint <= $FE)) then
            AResult[OutLen] := WideChar(CodePoint - 32)
          else if CodePoint = $B5 then
            AResult[OutLen] := #$039C
          else if CodePoint = $FF then
            AResult[OutLen] := #$0178
          else
            AResult[OutLen] := WideChar(CodePoint);
        end;
      end
      else
      begin
        if OutLen + 1 > OutCap then
          EnsureCaseOutputCapacity(AResult, OutCap, OutLen + 1);
        Inc(OutLen);
        if ((CodePoint >= $41) and (CodePoint <= $5A)) or
           ((CodePoint >= $C0) and (CodePoint <= $D6)) or
           ((CodePoint >= $D8) and (CodePoint <= $DE)) then
          AResult[OutLen] := WideChar(CodePoint + 32)
        else
          AResult[OutLen] := WideChar(CodePoint);
      end;
      Inc(I);
      Dec(PollLeft);
      if PollLeft = 0 then
      begin
        PollLeft := CASE_MAP_POLL_STEPS;
        if Assigned(ACancel) and ACancel() then
        begin
          AResult := '';
          Exit(False);
        end;
      end;
      Continue;
    end;

    ReadCodePointCharsAllowSurrogates(AChars, ALength, I, CodePoint,
      CodeUnitLength);
    if not AUppercase and (CodePoint = $03A3) then
    begin
      if not TryHasCasedCodePointBeforeChars(AChars, ALength, I, ACancel,
        HasBefore) then
      begin
        AResult := '';
        Exit(False);
      end;
      if HasBefore then
      begin
        if not TryHasCasedCodePointAfterChars(AChars, ALength,
          I + CodeUnitLength, ACancel, HasAfter) then
        begin
          AResult := '';
          Exit(False);
        end;
        if not HasAfter then
        begin
          if OutLen + 1 > OutCap then
            EnsureCaseOutputCapacity(AResult, OutCap, OutLen + 1);
          Inc(OutLen);
          AResult[OutLen] := #$03C2;
          Inc(I, CodeUnitLength);
          Dec(PollLeft);
          if PollLeft = 0 then
          begin
            PollLeft := CASE_MAP_POLL_STEPS;
            if Assigned(ACancel) and ACancel() then
            begin
              AResult := '';
              Exit(False);
            end;
          end;
          Continue;
        end;
      end;
    end;

    if AUppercase then
      Mapped := TryGetUnicodeDefaultUppercase(CodePoint, Mapping)
    else
      Mapped := TryGetUnicodeDefaultLowercase(CodePoint, Mapping);

    if Mapped then
    begin
      MapLen := Length(Mapping);
      if OutLen + MapLen > OutCap then
        EnsureCaseOutputCapacity(AResult, OutCap, OutLen + MapLen);
      Move(Mapping[1], AResult[OutLen + 1], MapLen * SizeOf(WideChar));
      Inc(OutLen, MapLen);
    end
    else
    begin
      if OutLen + CodeUnitLength > OutCap then
        EnsureCaseOutputCapacity(AResult, OutCap, OutLen + CodeUnitLength);
      AResult[OutLen + 1] := AChars[I];
      if CodeUnitLength = 2 then
        AResult[OutLen + 2] := AChars[I + 1];
      Inc(OutLen, CodeUnitLength);
    end;
    Inc(I, CodeUnitLength);
    Dec(PollLeft);
    if PollLeft = 0 then
    begin
      PollLeft := CASE_MAP_POLL_STEPS;
      if Assigned(ACancel) and ACancel() then
      begin
        AResult := '';
        Exit(False);
      end;
    end;
  end;
  if OutLen <> OutCap then
    SetLength(AResult, OutLen);
  Result := True;
end;

function MapECMAScriptDefaultCase(const AText: string;
  const AUppercase: Boolean): string;
begin
  TryMapECMAScriptCaseChars(PWideChar(AText), Length(AText), AUppercase,
    cmrDefault, nil, Result);
end;

function ECMAScriptDefaultLowerCase(const AText: string): string;
begin
  Result := MapECMAScriptDefaultCase(AText, False);
end;

function ECMAScriptDefaultUpperCase(const AText: string): string;
begin
  Result := MapECMAScriptDefaultCase(AText, True);
end;

function AdvanceUTF16StringIndex(const AText: string;
  const AIndex: Integer; const AUnicode: Boolean): Integer;
begin
  Result := AIndex + 1;
  if AUnicode and (AIndex >= 0) and (AIndex + 1 < Length(AText)) and
     IsHighSurrogateCodeUnit(Ord(AText[AIndex + 1])) and
     IsLowSurrogateCodeUnit(Ord(AText[AIndex + 2])) then
    Inc(Result);
end;

function ReplacementCaptureText(const ACaptures: array of TReplacementCapture;
  const AIndex: Integer): string;
begin
  if (AIndex < 1) or (AIndex > Length(ACaptures)) or
     not ACaptures[AIndex - 1].Matched then
    Exit('');
  Result := ACaptures[AIndex - 1].Text;
end;

function FindNamedReplacementCapture(
  const ANamedCaptures: array of TReplacementNamedCapture;
  const AName: string; out AText: string): Boolean;
var
  I: Integer;
begin
  for I := Low(ANamedCaptures) to High(ANamedCaptures) do
    if ANamedCaptures[I].Name = AName then
    begin
      if ANamedCaptures[I].Matched then
        AText := ANamedCaptures[I].Text
      else
        AText := '';
      Exit(True);
    end;
  AText := '';
  Result := False;
end;

function ExpandReplacementPattern(const AReplacement, AMatched,
  AInput: string; const AMatchStart: Integer;
  const ACaptures: array of TReplacementCapture;
  const ANamedCaptures: array of TReplacementNamedCapture): string;
var
  Buffer: TStringBuffer;
  CaptureCount: Integer;
  ClosingIndex: Integer;
  GroupIndex: Integer;
  I: Integer;
  Name: string;
  NamedText: string;
  NextChar: Char;
  TwoDigitIndex: Integer;
begin
  Buffer := TStringBuffer.Create(Length(AReplacement));
  CaptureCount := Length(ACaptures);
  I := 1;
  while I <= Length(AReplacement) do
  begin
    if AReplacement[I] <> '$' then
    begin
      Buffer.AppendChar(AReplacement[I]);
      Inc(I);
      Continue;
    end;

    if I = Length(AReplacement) then
    begin
      Buffer.AppendChar('$');
      Break;
    end;

    NextChar := AReplacement[I + 1];
    case NextChar of
      '$':
        begin
          Buffer.AppendChar('$');
          Inc(I, 2);
        end;
      '&':
        begin
          Buffer.Append(AMatched);
          Inc(I, 2);
        end;
      '`':
        begin
          Buffer.Append(UTF16Substring(AInput, 0, AMatchStart));
          Inc(I, 2);
        end;
      '''':
        begin
          Buffer.Append(UTF16Substring(AInput,
            AMatchStart + UTF16CodeUnitLength(AMatched),
            UTF16CodeUnitLength(AInput)));
          Inc(I, 2);
        end;
      '<':
        begin
          if Length(ANamedCaptures) = 0 then
          begin
            Buffer.Append('$<');
            Inc(I, 2);
            Continue;
          end;

          ClosingIndex := I + 2;
          while (ClosingIndex <= Length(AReplacement)) and
                (AReplacement[ClosingIndex] <> '>') do
            Inc(ClosingIndex);
          if ClosingIndex > Length(AReplacement) then
          begin
            Buffer.Append('$<');
            Inc(I, 2);
            Continue;
          end;

          Name := Copy(AReplacement, I + 2, ClosingIndex - I - 2);
          FindNamedReplacementCapture(ANamedCaptures, Name, NamedText);
          Buffer.Append(NamedText);
          I := ClosingIndex + 1;
        end;
      '0'..'9':
        begin
          if NextChar = '0' then
          begin
            Buffer.Append('$0');
            Inc(I, 2);
            Continue;
          end;

          GroupIndex := Ord(NextChar) - Ord('0');
          if GroupIndex > CaptureCount then
          begin
            Buffer.AppendChar('$');
            Buffer.AppendChar(NextChar);
            Inc(I, 2);
            Continue;
          end;

          if (I + 2 <= Length(AReplacement)) and
             CharInSet(AReplacement[I + 2], ['0'..'9']) then
          begin
            TwoDigitIndex := GroupIndex * 10 +
              Ord(AReplacement[I + 2]) - Ord('0');
            if (TwoDigitIndex > 0) and (TwoDigitIndex <= CaptureCount) then
            begin
              GroupIndex := TwoDigitIndex;
              Inc(I, 3);
            end
            else
              Inc(I, 2);
          end
          else
            Inc(I, 2);

          Buffer.Append(ReplacementCaptureText(ACaptures, GroupIndex));
        end;
    else
      begin
        Buffer.AppendChar('$');
        Buffer.AppendChar(NextChar);
        Inc(I, 2);
      end;
    end;
  end;
  Result := Buffer.ToString;
end;

{$IFDEF FPC}
{ FPC's TStringList holds AnsiStrings, and the implicit conversion to one goes
  through the platform's converter for every line. An ASCII line has the same
  bytes in the system code page, so it is narrowed here; any other line takes
  the implicit conversion. Both loops take AStep before each piece of
  TEXT_PASS_STEP code units after the first, as the line split does. }
function StringListLine(const AText: string;
  const AStart, ALength: Integer; const AStep: TTextPassStep): AnsiString;
var
  Target: PAnsiChar;
  I, Stop: Integer;
begin
  I := AStart;
  while I < AStart + ALength do
  begin
    if (I > AStart) and Assigned(AStep) then
      AStep;
    Stop := I + TEXT_PASS_STEP;
    if Stop > AStart + ALength then
      Stop := AStart + ALength;
    while I < Stop do
    begin
      if Ord(AText[I]) > $7F then
        Exit(AnsiString(Copy(AText, AStart, ALength)));
      Inc(I);
    end;
  end;
  SetLength(Result, ALength);
  if ALength = 0 then
    Exit;
  Target := PAnsiChar(Result);
  I := 0;
  while I < ALength do
  begin
    if (I > 0) and Assigned(AStep) then
      AStep;
    Stop := I + TEXT_PASS_STEP;
    if Stop > ALength then
      Stop := ALength;
    while I < Stop do
    begin
      Target[I] := AnsiChar(Ord(AText[AStart + I]));
      Inc(I);
    end;
  end;
end;
{$ELSE}
// Delphi's TStringList holds UnicodeStrings, so a line needs no conversion.
function StringListLine(const AText: string;
  const AStart, ALength: Integer; const AStep: TTextPassStep): string;
begin
  if Assigned(AStep) then
    AStep;
  Result := Copy(AText, AStart, ALength);
end;
{$ENDIF}

{ The line split itself, kept apart from the frame that frees the list when
  AStep raises, so that its loop keeps its variables in registers. It records
  where each line is in the text and gives the list the text and those places. }
procedure FillSourceLines(const ALines: TSourceTextStringList;
  const AText: string; const ASplitsAtLineSeparators: Boolean;
  const AStep: TTextPassStep);
var
  Starts, Lengths: array of Integer;
  Found, LineStart, TextIndex, Stop: Integer;

  function IsLineBreakAt(const AIndex: Integer): Boolean;
  begin
    Result := (AText[AIndex] = #10) or (AText[AIndex] = #13) or
      (ASplitsAtLineSeparators and IsLineOrParagraphSeparatorAt(AText, AIndex));
  end;

  procedure AddLine(const AStart, ALength: Integer);
  begin
    ALines.Add(StringListLine(AText, AStart, ALength, AStep));
    if Found = Length(Starts) then
    begin
      SetLength(Starts, Found * 2 + 16);
      SetLength(Lengths, Found * 2 + 16);
    end;
    Starts[Found] := AStart;
    Lengths[Found] := ALength;
    Inc(Found);
  end;

begin
  Found := 0;
  LineStart := 1;
  TextIndex := 1;
  // A piece of TEXT_PASS_STEP code units at a time, AStep before each piece
  // after the first: the piece's bound takes the place of the end test.
  Stop := 0;
  while TextIndex <= Length(AText) do
  begin
    if (Stop <> 0) and Assigned(AStep) then
      AStep;
    Stop := TextIndex + TEXT_PASS_STEP;
    if Stop > Length(AText) then
      Stop := Length(AText);
    while TextIndex <= Stop do
    begin
      if IsLineBreakAt(TextIndex) then
      begin
        AddLine(LineStart, TextIndex - LineStart);
        if (AText[TextIndex] = #13) and (TextIndex < Length(AText)) and (AText[TextIndex + 1] = #10) then
          Inc(TextIndex);
        LineStart := TextIndex + 1;
      end;
      Inc(TextIndex);
    end;
  end;
  if LineStart <= Length(AText) then
    AddLine(LineStart, Length(AText) - LineStart + 1)
  else if (Length(AText) > 0) and IsLineBreakAt(Length(AText)) then
    AddLine(Length(AText) + 1, 0);
  SetLength(Starts, Found);
  SetLength(Lengths, Found);
  { after the last Add, whose Changed clears them }
  ALines.FSourceText := AText;
  ALines.FSourceTextValid := True;
  ALines.FLineStarts := Starts;
  ALines.FLineLengths := Lengths;
end;

{ The text's lines, split at CR, LF and CRLF, and at U+2028 and U+2029 too when ASplitsAtLineSeparators; a text that
  ends with a line break ends with an empty line. The list keeps the text and where each line is in it. A split that
  AStep stops by raising frees its list. }
function SplitSourceLines(const AText: string; const ASplitsAtLineSeparators: Boolean;
  const AStep: TTextPassStep): TStringList;
var
  Lines: TSourceTextStringList;
begin
  CheckTextLength(Length(AText));
  Lines := TSourceTextStringList.Create;
  try
    FillSourceLines(Lines, AText, ASplitsAtLineSeparators, AStep);
  except
    Lines.Free;
    raise;
  end;
  Result := Lines;
end;

function CreateTextLines(const AText: string;
  const AStep: TTextPassStep): TStringList;
begin
  Result := SplitSourceLines(AText, False, AStep);
end;

function CreateECMAScriptSourceLines(const AText: string;
  const AStep: TTextPassStep): TStringList;
begin
  Result := SplitSourceLines(AText, True, AStep);
end;

function CreateFileTextLines(const AText: string;
  const AStep: TTextPassStep): TStringList;
begin
  Result := CreateTextLines(AText, AStep);
end;

{$IFDEF FPC}
{ FPC's StringReplace converts the text to and from the system code page.
  The round trip leaves ASCII text alone, and any text without a lone
  surrogate when that code page is UTF-8; otherwise it can turn a character
  into '?'.
  Text with no CR that the round trip would leave alone is returned as it was
  given, so skipping the rewrite never changes the result. }
function NeedsNewlineRewrite(const AText: string;
  const AStep: TTextPassStep): Boolean;
var
  Index: Integer;
  CodeUnit, NextCodeUnit: Cardinal;
  IsUTF8: Boolean;
  Stop: Integer;
begin
  IsUTF8 := DefaultSystemCodePage = CP_UTF8;
  Index := 1;
  Stop := 0;
  while Index <= Length(AText) do
  begin
    if (Stop <> 0) and Assigned(AStep) then
      AStep;
    Stop := Index + TEXT_PASS_STEP;
    if Stop > Length(AText) then
      Stop := Length(AText);
    while Index <= Stop do
    begin
      CodeUnit := Ord(AText[Index]);
      if CodeUnit = 13 then
        Exit(True);
      if CodeUnit >= $80 then
      begin
        if not IsUTF8 then
          Exit(True);
        if (CodeUnit >= $D800) and (CodeUnit <= $DFFF) then
        begin
          if (CodeUnit > $DBFF) or (Index = Length(AText)) then
            Exit(True);
          NextCodeUnit := Ord(AText[Index + 1]);
          if (NextCodeUnit < $DC00) or (NextCodeUnit > $DFFF) then
            Exit(True);
          Inc(Index);
        end;
      end;
      Inc(Index);
    end;
  end;
  Result := False;
end;
{$ELSE}
// Delphi's StringReplace works on UTF-16 directly, so only a CR needs it.
function NeedsNewlineRewrite(const AText: string;
  const AStep: TTextPassStep): Boolean;
begin
  if Assigned(AStep) then
    AStep;
  Result := Pos(#13, AText) > 0;
end;
{$ENDIF}

function LFToNativeLineBreaks(const AText: string): string;
var
  Buffer: TStringBuffer;
  Index: Integer;
begin
  if (sLineBreak = #10) or (Pos(#10, AText) = 0) then
    Exit(AText);
  Buffer := TStringBuffer.Create(Length(AText));
  for Index := 1 to Length(AText) do
    if AText[Index] = #10 then
      Buffer.Append(sLineBreak)
    else
      Buffer.AppendChar(AText[Index]);
  Result := Buffer.ToString;
end;

// The rewrite of one piece of a text: CRLF and then CR to LF.
function RewriteNewlines(const AText: string): string;
begin
  Result := StringReplace(AText, #13#10, #10, [rfReplaceAll]);
  Result := StringReplace(Result, #13, #10, [rfReplaceAll]);
end;

function NormalizeNewlinesToLF(const AText: string;
  const AStep: TTextPassStep): string;
var
  Buffer: TStringBuffer;
  Start, Stop: Integer;
begin
  CheckTextLength(Length(AText));
  if not NeedsNewlineRewrite(AText, AStep) then
    Exit(AText);
  if not Assigned(AStep) then
    Exit(RewriteNewlines(AText));
  // With a step to take, the text is rewritten a piece at a time, AStep
  // before each. A piece never ends between a CR and the LF after it, or
  // between a high surrogate and the code unit after it, which the code page
  // round trip of StringReplace must see with it, so the pieces give what the
  // whole text gives. Each takes at most two code units past its bound: a run
  // of CRs or of high surrogates is cut as any other text is.
  Buffer := TStringBuffer.Create(Length(AText));
  Start := 1;
  while Start <= Length(AText) do
  begin
    AStep;
    Stop := Start + TEXT_PASS_STEP * 4 - 1;
    if Stop > Length(AText) then
      Stop := Length(AText);
    if (Stop < Length(AText)) and (Ord(AText[Stop]) >= $D800) and
      (Ord(AText[Stop]) <= $DBFF) then
      Inc(Stop);
    if (Stop < Length(AText)) and (AText[Stop] = #13) and
      (AText[Stop + 1] = #10) then
      Inc(Stop);
    Buffer.Append(RewriteNewlines(Copy(AText, Start, Stop - Start + 1)));
    Start := Stop + 1;
  end;
  Result := Buffer.ToString;
end;

function StringListToSourceText(const ALines: TStrings): string;
begin
  if not Assigned(ALines) then
    Exit('');
  if (ALines is TSourceTextStringList) and
     TSourceTextStringList(ALines).HasSourceText then
    Exit(TSourceTextStringList(ALines).SourceText);
  Result := StringListToLFText(ALines);
end;

function StringListToEngineSourceText(const ALines: TStrings): UnicodeString;
begin
  if not Assigned(ALines) then
    Exit('');
  if (ALines is TSourceTextStringList) and
     TSourceTextStringList(ALines).HasSourceText then
    Exit(TSourceTextStringList(ALines).SourceText);
  Result := UTF8DecodeKeepingNoncharacters(ALines.Text);
end;

function CopySourceLines(const ALines: TStrings): TStringList;
begin
  if (ALines is TSourceTextStringList) and
     TSourceTextStringList(ALines).HasSourceText then
  begin
    Result := TSourceTextStringList.Create;
    Result.Assign(ALines);
    { after Assign, whose Changed clears them }
    TSourceTextStringList(Result).FSourceText := TSourceTextStringList(ALines).FSourceText;
    TSourceTextStringList(Result).FSourceTextValid := True;
    TSourceTextStringList(Result).FLineStarts := Copy(TSourceTextStringList(ALines).FLineStarts);
    TSourceTextStringList(Result).FLineLengths := Copy(TSourceTextStringList(ALines).FLineLengths);
  end
  else
  begin
    Result := TStringList.Create;
    Result.Assign(ALines);
  end;
end;

function SourceLineText(const ALines: TStrings; const AIndex: Integer): string;
begin
  if not ((ALines is TSourceTextStringList) and
     TSourceTextStringList(ALines).TryLineText(AIndex, Result)) then
    Result := ALines[AIndex];
end;

function StringListToLFText(const ALines: TStrings): string;
var
  Buffer: TStringBuffer;
  I: Integer;
begin
  if not Assigned(ALines) then
    Exit('');

  Buffer := TStringBuffer.Create;
  for I := 0 to ALines.Count - 1 do
  begin
    if I > 0 then
      Buffer.AppendChar(#10);
    Buffer.Append(ALines[I]);
  end;

  Result := Buffer.ToString;
end;

end.
