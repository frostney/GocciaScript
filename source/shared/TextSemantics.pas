unit TextSemantics;

{$I Shared.inc}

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
function IsUnicodeSurrogateCodePoint(const ACodePoint: Cardinal): Boolean; {$IFDEF FPC}inline;{$ENDIF}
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
function ECMAScriptDefaultLowerCase(const AText: string): string;
function ECMAScriptDefaultUpperCase(const AText: string): string;
function AdvanceUTF16StringIndex(const AText: string; const AIndex: Integer;
  const AUnicode: Boolean): Integer;
function ExpandReplacementPattern(const AReplacement, AMatched,
  AInput: string; const AMatchStart: Integer;
  const ACaptures: array of TReplacementCapture;
  const ANamedCaptures: array of TReplacementNamedCapture): string;
function CreateTextLines(const AText: string): TStringList;
function CreateECMAScriptSourceLines(const AText: string): TStringList;
function CreateFileTextLines(const AText: string): TStringList;
function NormalizeNewlinesToLF(const AText: string): string;
{ AText with each LF as the platform's line break (sLineBreak): itself where that is LF. Unlike FPC's StringReplace,
  it never passes the text through the process code page. }
function LFToNativeLineBreaks(const AText: string): string;
function StringListToSourceText(const ALines: TStrings): string;
{ ALines as source text for the engine: the text a source list keeps
  (CreateTextLines and the other Create*Lines), or else its lines' UTF-8 bytes
  (TStringList holds AnsiString) decoded by UTF8DecodeKeepingNoncharacters, so
  neither the process code page nor U+FFFE and U+FFFF change the text }
function StringListToEngineSourceText(const ALines: TStrings): UnicodeString;
function StringListToLFText(const ALines: TStrings): string;
{ A copy of ALines with the same lines. When ALines keeps its text
  (CreateTextLines and the other Create*Lines) the copy keeps the same text,
  so StringListToEngineSourceText gives it exactly whatever the process code
  page; the lines themselves are AnsiString and lose what that code page
  cannot hold. }
function CopySourceLines(const ALines: TStrings): TStringList;
{ Line AIndex (from 0) of ALines as text. A list that keeps its text (CreateTextLines and the other Create*Lines) gives
  the line from that text, so the process code page, which the AnsiString items pass through, never changes it; any
  other list gives the item. }
function SourceLineText(const ALines: TStrings; const AIndex: Integer): string;

implementation

uses
  Math,

  Generated.UnicodeCaseData,
  ProcessEncoding,
  StringBuffer,
  TextEncoding;

type
  TSourceTextStringList = class(TStringList)
  private
    FSourceText: string;
    FSourceTextValid: Boolean;
    { the text was split at U+2028 and U+2029 too (CreateECMAScriptSourceLines) }
    FSplitsAtLineSeparators: Boolean;
    { where each line starts in FSourceText, and its length; found on first use }
    FLineStarts, FLineLengths: array of Integer;
    FLinesFound: Boolean;
    procedure FindLines;
  protected
    procedure Changed; override;
  public
    procedure SetSourceText(const ASourceText: string;
      const ASplitsAtLineSeparators: Boolean = False);
    function HasSourceText: Boolean;
    { line AIndex as the text has it; False when the lines found do not match the list's }
    function TryLineText(const AIndex: Integer; out ALine: string): Boolean;
    property SourceText: string read FSourceText;
    property SplitsAtLineSeparators: Boolean read FSplitsAtLineSeparators;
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
  FLinesFound := False;
  FLineStarts := nil;
  FLineLengths := nil;
end;

procedure TSourceTextStringList.SetSourceText(const ASourceText: string;
  const ASplitsAtLineSeparators: Boolean);
begin
  FSourceText := ASourceText;
  FSourceTextValid := True;
  FSplitsAtLineSeparators := ASplitsAtLineSeparators;
  FLinesFound := False;
  FLineStarts := nil;
  FLineLengths := nil;
end;

{ The lines as CreateTextLines and CreateECMAScriptSourceLines split them }
procedure TSourceTextStringList.FindLines;
var
  LineStart, TextIndex, Found: Integer;

  procedure AddLine(const AStart, ALength: Integer);
  begin
    if Found = Length(FLineStarts) then
    begin
      SetLength(FLineStarts, Found * 2 + 16);
      SetLength(FLineLengths, Found * 2 + 16);
    end;
    FLineStarts[Found] := AStart;
    FLineLengths[Found] := ALength;
    Inc(Found);
  end;

begin
  Found := 0;
  LineStart := 1;
  TextIndex := 1;
  while TextIndex <= Length(FSourceText) do
  begin
    if FSourceText[TextIndex] = #13 then
    begin
      AddLine(LineStart, TextIndex - LineStart);
      if (TextIndex < Length(FSourceText)) and (FSourceText[TextIndex + 1] = #10) then
        Inc(TextIndex);
      LineStart := TextIndex + 1;
    end
    else if (FSourceText[TextIndex] = #10) or
      (FSplitsAtLineSeparators and IsLineOrParagraphSeparatorAt(FSourceText, TextIndex)) then
    begin
      AddLine(LineStart, TextIndex - LineStart);
      LineStart := TextIndex + 1;
    end;
    Inc(TextIndex);
  end;
  if LineStart <= Length(FSourceText) then
    AddLine(LineStart, Length(FSourceText) - LineStart + 1)
  else if (Length(FSourceText) > 0) and ((FSourceText[Length(FSourceText)] = #10) or
    (FSourceText[Length(FSourceText)] = #13) or
    (FSplitsAtLineSeparators and IsLineOrParagraphSeparatorAt(FSourceText, Length(FSourceText)))) then
    AddLine(Length(FSourceText) + 1, 0);
  SetLength(FLineStarts, Found);
  SetLength(FLineLengths, Found);
  FLinesFound := True;
end;

function TSourceTextStringList.TryLineText(const AIndex: Integer; out ALine: string): Boolean;
begin
  ALine := '';
  if not FSourceTextValid then
    Exit(False);
  if not FLinesFound then
    FindLines;
  Result := (Length(FLineStarts) = Count) and (AIndex >= 0) and (AIndex < Count);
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

function HasCasedCodePointBefore(const AText: string;
  const AIndex: Integer): Boolean;
var
  CodePoint: Cardinal;
  CodeUnitLength, I: Integer;
begin
  I := AIndex - 1;
  while I >= 1 do
  begin
    if IsLowSurrogateCodeUnit(Ord(AText[I])) and (I > 1) and
       IsHighSurrogateCodeUnit(Ord(AText[I - 1])) then
      Dec(I);
    TryReadCodePointAtAllowSurrogates(AText, I, CodePoint,
      CodeUnitLength);
    if not IsUnicodeCaseIgnorable(CodePoint) then
      Exit(IsUnicodeCased(CodePoint));
    Dec(I);
  end;
  Result := False;
end;

function HasCasedCodePointAfter(const AText: string;
  const AIndex: Integer): Boolean;
var
  CodePoint: Cardinal;
  CodeUnitLength, I: Integer;
begin
  I := AIndex;
  while I <= Length(AText) do
  begin
    TryReadCodePointAtAllowSurrogates(AText, I, CodePoint,
      CodeUnitLength);
    if not IsUnicodeCaseIgnorable(CodePoint) then
      Exit(IsUnicodeCased(CodePoint));
    Inc(I, CodeUnitLength);
  end;
  Result := False;
end;

function IsFinalSigma(const AText: string; const AIndex,
  ACodeUnitLength: Integer): Boolean;
begin
  Result := HasCasedCodePointBefore(AText, AIndex) and
    not HasCasedCodePointAfter(AText, AIndex + ACodeUnitLength);
end;

function MapECMAScriptDefaultCase(const AText: string;
  const AUppercase: Boolean): string;
var
  Buffer: TStringBuffer;
  CodePoint: Cardinal;
  CodeUnitLength, I: Integer;
  Mapping: string;
begin
  Buffer := TStringBuffer.Create(Length(AText));
  I := 1;
  while I <= Length(AText) do
  begin
    TryReadCodePointAtAllowSurrogates(AText, I, CodePoint,
      CodeUnitLength);
    if not AUppercase and (CodePoint = $03A3) and
       IsFinalSigma(AText, I, CodeUnitLength) then
      Mapping := #$03C2
    else if AUppercase then
    begin
      if not TryGetUnicodeDefaultUppercase(CodePoint, Mapping) then
        Mapping := Copy(AText, I, CodeUnitLength);
    end
    else if not TryGetUnicodeDefaultLowercase(CodePoint, Mapping) then
      Mapping := Copy(AText, I, CodeUnitLength);
    Buffer.Append(Mapping);
    Inc(I, CodeUnitLength);
  end;
  Result := Buffer.ToString;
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
  the implicit conversion. }
function StringListLine(const AText: string;
  const AStart, ALength: Integer): AnsiString;
var
  Target: PAnsiChar;
  I: Integer;
begin
  for I := AStart to AStart + ALength - 1 do
    if Ord(AText[I]) > $7F then
      Exit(AnsiString(Copy(AText, AStart, ALength)));
  SetLength(Result, ALength);
  if ALength = 0 then
    Exit;
  Target := PAnsiChar(Result);
  for I := 0 to ALength - 1 do
    Target[I] := AnsiChar(Ord(AText[AStart + I]));
end;
{$ELSE}
// Delphi's TStringList holds UnicodeStrings, so a line needs no conversion.
function StringListLine(const AText: string;
  const AStart, ALength: Integer): string;
begin
  Result := Copy(AText, AStart, ALength);
end;
{$ENDIF}

function CreateTextLines(const AText: string): TStringList;
var
  LineStart: Integer;
  TextIndex: Integer;
begin
  Result := TSourceTextStringList.Create;
  LineStart := 1;
  TextIndex := 1;

  while TextIndex <= Length(AText) do
  begin
    if AText[TextIndex] = #13 then
    begin
      Result.Add(StringListLine(AText, LineStart, TextIndex - LineStart));
      if (TextIndex < Length(AText)) and (AText[TextIndex + 1] = #10) then
        Inc(TextIndex);
      LineStart := TextIndex + 1;
    end
    else if AText[TextIndex] = #10 then
    begin
      Result.Add(StringListLine(AText, LineStart, TextIndex - LineStart));
      LineStart := TextIndex + 1;
    end;
    Inc(TextIndex);
  end;

  if LineStart <= Length(AText) then
    Result.Add(StringListLine(AText, LineStart, Length(AText) - LineStart + 1))
  else if (Length(AText) > 0) and ((AText[Length(AText)] = #10) or
    (AText[Length(AText)] = #13)) then
    Result.Add('');
  TSourceTextStringList(Result).SetSourceText(AText);
end;

function CreateECMAScriptSourceLines(const AText: string): TStringList;
var
  LineStart: Integer;
  TextIndex: Integer;
begin
  Result := TSourceTextStringList.Create;
  LineStart := 1;
  TextIndex := 1;

  while TextIndex <= Length(AText) do
  begin
    if AText[TextIndex] = #13 then
    begin
      Result.Add(StringListLine(AText, LineStart, TextIndex - LineStart));
      if (TextIndex < Length(AText)) and (AText[TextIndex + 1] = #10) then
        Inc(TextIndex);
      LineStart := TextIndex + 1;
    end
    else if AText[TextIndex] = #10 then
    begin
      Result.Add(StringListLine(AText, LineStart, TextIndex - LineStart));
      LineStart := TextIndex + 1;
    end
    else if IsLineOrParagraphSeparatorAt(AText, TextIndex) then
    begin
      Result.Add(StringListLine(AText, LineStart, TextIndex - LineStart));
      LineStart := TextIndex + 1;
    end;
    Inc(TextIndex);
  end;

  if LineStart <= Length(AText) then
    Result.Add(StringListLine(AText, LineStart, Length(AText) - LineStart + 1))
  else if (Length(AText) > 0) and
    ((AText[Length(AText)] = #10) or (AText[Length(AText)] = #13) or
    IsLineOrParagraphSeparatorAt(AText, Length(AText))) then
    Result.Add('');
  TSourceTextStringList(Result).SetSourceText(AText, True);
end;

function CreateFileTextLines(const AText: string): TStringList;
begin
  Result := CreateTextLines(AText);
end;

{$IFDEF FPC}
{ FPC's StringReplace converts the text to and from the system code page.
  The round trip leaves ASCII text alone, and any text without a lone
  surrogate when that code page is UTF-8; otherwise it can turn a character
  into '?'.
  Text with no CR that the round trip would leave alone is returned as it was
  given, so skipping the rewrite never changes the result. }
function NeedsNewlineRewrite(const AText: string): Boolean;
var
  Index: Integer;
  CodeUnit, NextCodeUnit: Cardinal;
  IsUTF8: Boolean;
begin
  IsUTF8 := DefaultSystemCodePage = CP_UTF8;
  Index := 1;
  while Index <= Length(AText) do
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
  Result := False;
end;
{$ELSE}
// Delphi's StringReplace works on UTF-16 directly, so only a CR needs it.
function NeedsNewlineRewrite(const AText: string): Boolean;
begin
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

function NormalizeNewlinesToLF(const AText: string): string;
begin
  if not NeedsNewlineRewrite(AText) then
    Exit(AText);
  Result := StringReplace(AText, #13#10, #10, [rfReplaceAll]);
  Result := StringReplace(Result, #13, #10, [rfReplaceAll]);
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
    TSourceTextStringList(Result).SetSourceText(
      TSourceTextStringList(ALines).SourceText,
      TSourceTextStringList(ALines).SplitsAtLineSeparators);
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
