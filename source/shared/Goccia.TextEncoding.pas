unit Goccia.TextEncoding;

{$I Goccia.inc}

interface

uses
  SysUtils,

  Goccia.StringBuffer;

type
  { A source longer than any string can be. }
  ETextTooLong = class(Exception);

const
  { The most UTF-16 code units a string has in the engine (V8's
    String::kMaxLength), and so the most a source has. }
  MAX_TEXT_LENGTH = 536870888;
  { The most UTF-8 bytes one code unit takes. }
  UTF8_BYTES_PER_CODE_UNIT = 3;

{ Raises ETextTooLong for a text of ALength code units past MAX_TEXT_LENGTH:
  the passes over a source count in 32 bits. }
procedure CheckTextLength(const ALength: Int64);
{ Whether AChar ends a line of source text: LF, CR, U+2028 or U+2029, the
  LineTerminator code points of ES2026 12.3 (a CR before an LF ends the same
  line). Positions (Goccia.SourceSpan), a file's lines as an error shows
  them (Goccia.TextSemantics) and the lines a multifile input is split at
  (Goccia.ScriptLoader.Input) all ask this, so they count the same lines
  (#2949). }
function IsSourceLineTerminator(const AChar: Char): Boolean; {$IFDEF FPC}inline;{$ENDIF}

function TryDecodeUTF8(const ABytes: TBytes; out AText: string;
  out AErrorOffset: Integer): Boolean;
function DecodeUTF8WithReplacement(const ABytes: TBytes): string; overload;
{ AText's UTF-8 bytes as text, as the RTL's UTF8Decode decodes them, except
  that the noncharacters U+FFFE and U+FFFF stay themselves: UTF8Decode turns
  both into '?'. Text with either one is decoded strictly (TryDecodeUTF8), and
  only text that is not valid UTF-8 falls back to UTF8Decode. }
function UTF8DecodeKeepingNoncharacters(const AText: RawByteString): UnicodeString;
{ Decodes ABytes[AStart..] as DecodeUTF8WithReplacement decodes all of them,
  without copying the tail first. }
function DecodeUTF8WithReplacement(const ABytes: TBytes;
  const AStart: Integer): string; overload;
{ The number of UTF-8 bytes the ACount UTF-16 code units at AChars encode to,
  an unpaired surrogate counting as U+FFFD (3 bytes), as TextEncoder counts
  them. }
function UTF8CharsLength(const AChars: PWideChar; const ACount: SizeInt): SizeInt;
{ Writes the ACount UTF-16 code units at AChars as UTF-8 at ADest, an unpaired
  surrogate as U+FFFD, and returns the bytes written; ADest has room for the
  length UTF8CharsLength counts. }
function WriteUTF8Chars(const AChars: PWideChar; const ACount: SizeInt;
  const ADest: PByte): SizeInt; overload;
{ The same, whole characters while they fit in ARoom bytes (WHATWG Encoding's
  encodeInto): returns the bytes written, and in ARead the code units they
  encode. }
function WriteUTF8Chars(const AChars: PWideChar; const ACount: SizeInt;
  const ADest: PByte; const ARoom: SizeInt; out ARead: SizeInt): SizeInt; overload;
function TryEncodeUTF8(const AText: string; out ABytes: TBytes;
  out AErrorOffset: Integer): Boolean;
{ TryEncodeUTF8 with a NUL byte appended, for a host call that takes a C
  string. Text holding a NUL is refused as well (AErrorOffset at the NUL),
  since the host would read it only up to there. }
function TryEncodeUTF8NullTerminated(const AText: string; out ABytes: TBytes;
  out AErrorOffset: Integer): Boolean;
function TryEncodeASCIINullTerminated(const AText: string; out ABytes: TBytes;
  out AErrorOffset: Integer): Boolean;
function EncodeUTF8WithReplacement(const AText: string): TBytes;
function CodePointToUTF16(const ACodePoint: Cardinal): string;
{ Appends AByte to ABuffer percent-encoded: '%' and its two hexadecimal
  digits in upper case. }
procedure AppendPercentEncodedByte(var ABuffer: TStringBuffer;
  const AByte: Byte);
{ Appends the UTF-8 bytes of the scalar value ACodePoint to ABuffer, each one
  percent-encoded. A surrogate is not a scalar value: the caller decides what
  it becomes before the call. }
procedure AppendPercentEncodedUTF8(var ABuffer: TStringBuffer;
  const ACodePoint: Cardinal);

implementation

const
  REPLACEMENT_CHARACTER = Char($FFFD);
  // Typed WideChar table: an untyped string constant indexes as AnsiChar in
  // delphiunicode mode and routes every digit through fpc_char_to_uchar.
  UPPER_HEX_DIGITS: array[0..15] of WideChar = (
    '0', '1', '2', '3', '4', '5', '6', '7',
    '8', '9', 'A', 'B', 'C', 'D', 'E', 'F'
  );
  HIGH_NIBBLE_SHIFT = 4;
  LOW_NIBBLE_MASK = $0F;
  UTF8_ONE_BYTE_MAX_CODE_POINT = $7F;
  UTF8_TWO_BYTE_MAX_CODE_POINT = $7FF;
  UTF8_THREE_BYTE_MAX_CODE_POINT = $FFFF;
  UTF8_TWO_BYTE_PREFIX = $C0;
  UTF8_THREE_BYTE_PREFIX = $E0;
  UTF8_FOUR_BYTE_PREFIX = $F0;
  UTF8_CONTINUATION_PREFIX = $80;
  UTF8_CONTINUATION_PAYLOAD_MASK = $3F;
  UTF8_SIX_BIT_SHIFT = 6;
  UTF8_TWELVE_BIT_SHIFT = 12;
  UTF8_EIGHTEEN_BIT_SHIFT = 18;

function IsSourceLineTerminator(const AChar: Char): Boolean;
begin
  Result := (AChar = #10) or (AChar = #13) or (AChar = Char($2028)) or
    (AChar = Char($2029));
end;

procedure CheckTextLength(const ALength: Int64);
begin
  if ALength > MAX_TEXT_LENGTH then
    raise ETextTooLong.CreateFmt(
      'Source is too long: it can have at most %d characters',
      [MAX_TEXT_LENGTH]);
end;

procedure AppendPercentEncodedByte(var ABuffer: TStringBuffer;
  const AByte: Byte);
begin
  ABuffer.AppendChar('%');
  ABuffer.AppendChar(UPPER_HEX_DIGITS[AByte shr HIGH_NIBBLE_SHIFT]);
  ABuffer.AppendChar(UPPER_HEX_DIGITS[AByte and LOW_NIBBLE_MASK]);
end;

procedure AppendPercentEncodedUTF8(var ABuffer: TStringBuffer;
  const ACodePoint: Cardinal);
begin
  if ACodePoint <= UTF8_ONE_BYTE_MAX_CODE_POINT then
    AppendPercentEncodedByte(ABuffer, Byte(ACodePoint))
  else if ACodePoint <= UTF8_TWO_BYTE_MAX_CODE_POINT then
  begin
    AppendPercentEncodedByte(ABuffer,
      UTF8_TWO_BYTE_PREFIX or Byte(ACodePoint shr UTF8_SIX_BIT_SHIFT));
    AppendPercentEncodedByte(ABuffer, UTF8_CONTINUATION_PREFIX or
      Byte(ACodePoint and UTF8_CONTINUATION_PAYLOAD_MASK));
  end
  else if ACodePoint <= UTF8_THREE_BYTE_MAX_CODE_POINT then
  begin
    AppendPercentEncodedByte(ABuffer,
      UTF8_THREE_BYTE_PREFIX or Byte(ACodePoint shr UTF8_TWELVE_BIT_SHIFT));
    AppendPercentEncodedByte(ABuffer, UTF8_CONTINUATION_PREFIX or
      Byte((ACodePoint shr UTF8_SIX_BIT_SHIFT) and
        UTF8_CONTINUATION_PAYLOAD_MASK));
    AppendPercentEncodedByte(ABuffer, UTF8_CONTINUATION_PREFIX or
      Byte(ACodePoint and UTF8_CONTINUATION_PAYLOAD_MASK));
  end
  else
  begin
    AppendPercentEncodedByte(ABuffer,
      UTF8_FOUR_BYTE_PREFIX or Byte(ACodePoint shr UTF8_EIGHTEEN_BIT_SHIFT));
    AppendPercentEncodedByte(ABuffer, UTF8_CONTINUATION_PREFIX or
      Byte((ACodePoint shr UTF8_TWELVE_BIT_SHIFT) and
        UTF8_CONTINUATION_PAYLOAD_MASK));
    AppendPercentEncodedByte(ABuffer, UTF8_CONTINUATION_PREFIX or
      Byte((ACodePoint shr UTF8_SIX_BIT_SHIFT) and
        UTF8_CONTINUATION_PAYLOAD_MASK));
    AppendPercentEncodedByte(ABuffer, UTF8_CONTINUATION_PREFIX or
      Byte(ACodePoint and UTF8_CONTINUATION_PAYLOAD_MASK));
  end;
end;

function CodePointToUTF16(const ACodePoint: Cardinal): string;
var
  CodePoint, Supplementary: Cardinal;
begin
  if ACodePoint > $10FFFF then
    CodePoint := $FFFD
  else
    CodePoint := ACodePoint;
  if CodePoint <= $FFFF then
    Exit(Char(CodePoint));
  Supplementary := CodePoint - $10000;
  Result := Char($D800 + (Supplementary shr 10)) +
    Char($DC00 + (Supplementary and $3FF));
end;

function IsContinuationByte(const AByte: Byte): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := (AByte and $C0) = $80;
end;

procedure AppendCodePoint(var ABuffer: TStringBuffer;
  const ACodePoint: Cardinal);
var
  Supplementary: Cardinal;
begin
  if ACodePoint <= $FFFF then
    ABuffer.AppendChar(Char(ACodePoint))
  else
  begin
    Supplementary := ACodePoint - $10000;
    ABuffer.AppendChar(Char($D800 + (Supplementary shr 10)));
    ABuffer.AppendChar(Char($DC00 + (Supplementary and $3FF)));
  end;
end;

function TryReadUTF8CodePoint(const ABytes: TBytes; const AIndex: Integer;
  out ACodePoint: Cardinal; out ALength: Integer): Boolean;
var
  B0, B1, B2, B3: Byte;
begin
  Result := False;
  ACodePoint := 0;
  ALength := 1;
  if (AIndex < 0) or (AIndex >= Length(ABytes)) then
    Exit;

  B0 := ABytes[AIndex];
  if B0 < $80 then
  begin
    ACodePoint := B0;
    Exit(True);
  end;

  if (B0 >= $C2) and (B0 <= $DF) then
  begin
    ALength := 2;
    if AIndex + 1 >= Length(ABytes) then
      Exit;
    B1 := ABytes[AIndex + 1];
    if not IsContinuationByte(B1) then
      Exit;
    ACodePoint := Cardinal(B0 and $1F) shl 6 or Cardinal(B1 and $3F);
    Exit(True);
  end;

  if (B0 >= $E0) and (B0 <= $EF) then
  begin
    ALength := 3;
    if AIndex + 2 >= Length(ABytes) then
      Exit;
    B1 := ABytes[AIndex + 1];
    B2 := ABytes[AIndex + 2];
    if not IsContinuationByte(B1) or not IsContinuationByte(B2) or
       ((B0 = $E0) and (B1 < $A0)) or
       ((B0 = $ED) and (B1 >= $A0)) then
      Exit;
    ACodePoint := Cardinal(B0 and $0F) shl 12 or
      Cardinal(B1 and $3F) shl 6 or Cardinal(B2 and $3F);
    Exit(True);
  end;

  if (B0 >= $F0) and (B0 <= $F4) then
  begin
    ALength := 4;
    if AIndex + 3 >= Length(ABytes) then
      Exit;
    B1 := ABytes[AIndex + 1];
    B2 := ABytes[AIndex + 2];
    B3 := ABytes[AIndex + 3];
    if not IsContinuationByte(B1) or not IsContinuationByte(B2) or
       not IsContinuationByte(B3) or
       ((B0 = $F0) and (B1 < $90)) or
       ((B0 = $F4) and (B1 > $8F)) then
      Exit;
    ACodePoint := Cardinal(B0 and $07) shl 18 or
      Cardinal(B1 and $3F) shl 12 or Cardinal(B2 and $3F) shl 6 or
      Cardinal(B3 and $3F);
    Exit(True);
  end;
end;

function TryDecodeUTF8(const ABytes: TBytes; out AText: string;
  out AErrorOffset: Integer): Boolean;
var
  Buffer: TStringBuffer;
  CodePoint: Cardinal;
  Index, SequenceLength: Integer;
begin
  AErrorOffset := -1;
  Buffer := TStringBuffer.Create(Length(ABytes));
  Index := 0;
  while Index < Length(ABytes) do
  begin
    if not TryReadUTF8CodePoint(ABytes, Index, CodePoint,
      SequenceLength) then
    begin
      AText := '';
      AErrorOffset := Index;
      Exit(False);
    end;
    AppendCodePoint(Buffer, CodePoint);
    Inc(Index, SequenceLength);
  end;
  AText := Buffer.ToString;
  Result := True;
end;

function InvalidSequenceLength(const ABytes: TBytes;
  const AIndex, AExpectedLength: Integer): Integer;
var
  FirstByte, SecondByte: Byte;
begin
  Result := 1;
  if (AExpectedLength <= 1) or
     (AIndex + 1 >= Length(ABytes)) then
    Exit;

  FirstByte := ABytes[AIndex];
  SecondByte := ABytes[AIndex + 1];
  if not IsContinuationByte(SecondByte) or
     ((FirstByte = $E0) and (SecondByte < $A0)) or
     ((FirstByte = $ED) and (SecondByte >= $A0)) or
     ((FirstByte = $F0) and (SecondByte < $90)) or
     ((FirstByte = $F4) and (SecondByte > $8F)) then
    Exit;

  while (Result < AExpectedLength) and
        (AIndex + Result < Length(ABytes)) and
        IsContinuationByte(ABytes[AIndex + Result]) do
    Inc(Result);
end;

function UTF8DecodeKeepingNoncharacters(const AText: RawByteString): UnicodeString;
var
  Bytes: TBytes;
  Decoded: string;
  ErrorOffset, I: Integer;
begin
  { too long a text for the strict decoder's 32-bit positions is too long a
    source as well, whatever it holds }
  if Length(AText) div UTF8_BYTES_PER_CODE_UNIT > MAX_TEXT_LENGTH then
    Exit(UTF8Decode(AText));
  { EF BF BE and EF BF BF are U+FFFE and U+FFFF }
  for I := 1 to Length(AText) - 2 do
    if (AText[I] = #$EF) and (AText[I + 1] = #$BF) and
       ((AText[I + 2] = #$BE) or (AText[I + 2] = #$BF)) then
    begin
      SetLength(Bytes, Length(AText));
      Move(AText[1], Bytes[0], Length(AText));
      if TryDecodeUTF8(Bytes, Decoded, ErrorOffset) then
        Exit(Decoded);
      Break;
    end;
  Result := UTF8Decode(AText);
end;

function DecodeUTF8WithReplacement(const ABytes: TBytes): string;
begin
  Result := DecodeUTF8WithReplacement(ABytes, 0);
end;

function DecodeUTF8WithReplacement(const ABytes: TBytes;
  const AStart: Integer): string;
var
  Buffer: TStringBuffer;
  CodePoint: Cardinal;
  Index, SequenceLength: Integer;
begin
  if AStart >= Length(ABytes) then
    Exit('');
  Buffer := TStringBuffer.Create(Length(ABytes) - AStart);
  Index := AStart;
  while Index < Length(ABytes) do
  begin
    if TryReadUTF8CodePoint(ABytes, Index, CodePoint, SequenceLength) then
    begin
      AppendCodePoint(Buffer, CodePoint);
      Inc(Index, SequenceLength);
    end
    else
    begin
      Buffer.AppendChar(REPLACEMENT_CHARACTER);
      Inc(Index, InvalidSequenceLength(ABytes, Index, SequenceLength));
    end;
  end;
  Result := Buffer.ToString;
end;

function IsHighSurrogate(const AChar: Char): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := (Ord(AChar) >= $D800) and (Ord(AChar) <= $DBFF);
end;

function IsLowSurrogate(const AChar: Char): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := (Ord(AChar) >= $DC00) and (Ord(AChar) <= $DFFF);
end;

{ Whether AText[AIndex] and AText[AIndex + 1] are a surrogate pair inside the
  range that ends before AStop. }
function IsPairBefore(const AText: string; const AIndex, AStop: Integer): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := IsHighSurrogate(AText[AIndex]) and (AIndex + 1 < AStop) and
    IsLowSurrogate(AText[AIndex + 1]);
end;

function UTF8CharsLength(const AChars: PWideChar; const ACount: SizeInt): SizeInt;
var
  CodeUnit: Cardinal;
  Index: SizeInt;
begin
  Result := 0;
  Index := 0;
  while Index < ACount do
  begin
    CodeUnit := Ord(AChars[Index]);
    if CodeUnit <= $7F then
      Inc(Result)
    else if CodeUnit <= $7FF then
      Inc(Result, 2)
    else if IsHighSurrogate(AChars[Index]) and (Index + 1 < ACount) and
      IsLowSurrogate(AChars[Index + 1]) then
    begin
      Inc(Result, 4);
      Inc(Index);
    end
    else
      Inc(Result, 3);
    Inc(Index);
  end;
end;

function WriteUTF8Chars(const AChars: PWideChar; const ACount: SizeInt;
  const ADest: PByte; const ARoom: SizeInt; out ARead: SizeInt): SizeInt;
var
  CodePoint: Cardinal;
  Index, Output, Units, Size: SizeInt;
begin
  Output := 0;
  Index := 0;
  while Index < ACount do
  begin
    CodePoint := Ord(AChars[Index]);
    Units := 1;
    if IsHighSurrogate(Char(CodePoint)) and (Index + 1 < ACount) and
      IsLowSurrogate(AChars[Index + 1]) then
    begin
      CodePoint := $10000 + ((CodePoint - $D800) shl 10) +
        Cardinal(Ord(AChars[Index + 1]) - $DC00);
      Units := 2;
    end
    else if (CodePoint >= $D800) and (CodePoint <= $DFFF) then
      CodePoint := $FFFD;
    if CodePoint <= $7F then
      Size := 1
    else if CodePoint <= $7FF then
      Size := 2
    else if CodePoint <= $FFFF then
      Size := 3
    else
      Size := 4;
    if Output + Size > ARoom then
      Break;
    Inc(Index, Units);
    if CodePoint <= $7F then
    begin
      ADest[Output] := Byte(CodePoint);
      Inc(Output);
    end
    else if CodePoint <= $7FF then
    begin
      ADest[Output] := $C0 or Byte(CodePoint shr 6);
      ADest[Output + 1] := $80 or Byte(CodePoint and $3F);
      Inc(Output, 2);
    end
    else if CodePoint <= $FFFF then
    begin
      ADest[Output] := $E0 or Byte(CodePoint shr 12);
      ADest[Output + 1] := $80 or Byte((CodePoint shr 6) and $3F);
      ADest[Output + 2] := $80 or Byte(CodePoint and $3F);
      Inc(Output, 3);
    end
    else
    begin
      ADest[Output] := $F0 or Byte(CodePoint shr 18);
      ADest[Output + 1] := $80 or Byte((CodePoint shr 12) and $3F);
      ADest[Output + 2] := $80 or Byte((CodePoint shr 6) and $3F);
      ADest[Output + 3] := $80 or Byte(CodePoint and $3F);
      Inc(Output, 4);
    end;
  end;
  ARead := Index;
  Result := Output;
end;

function WriteUTF8Chars(const AChars: PWideChar; const ACount: SizeInt;
  const ADest: PByte): SizeInt;
var
  Read: SizeInt;
begin
  Result := WriteUTF8Chars(AChars, ACount, ADest, High(SizeInt), Read);
end;

{ The number of UTF-8 bytes AText[AFirst..ALast] encodes to, and in AStop the
  index where encoding stops: ALast + 1, or the first unpaired surrogate when
  AReplaceInvalid is False. A surrogate pair takes 4 bytes; with
  AReplaceInvalid an unpaired surrogate counts as U+FFFD, 3 bytes
  (UTF8CharsLength). The loop below is the strict count only. }
function UTF8RangeLength(const AText: string; const AFirst, ALast: Integer;
  const AReplaceInvalid: Boolean; out AStop: Integer): SizeInt;
var
  CodeUnit: Cardinal;
  Index: Integer;
begin
  if AReplaceInvalid then
  begin
    AStop := ALast + 1;
    if ALast < AFirst then Exit(0);
    Exit(UTF8CharsLength(PWideChar(AText) + AFirst - 1, ALast - AFirst + 1));
  end;
  Result := 0;
  Index := AFirst;
  while Index <= ALast do
  begin
    CodeUnit := Ord(AText[Index]);
    if CodeUnit <= $7F then
      Inc(Result)
    else if CodeUnit <= $7FF then
      Inc(Result, 2)
    else if IsPairBefore(AText, Index, ALast + 1) then
    begin
      Inc(Result, 4);
      Inc(Index);
    end
    else if (CodeUnit >= $D800) and (CodeUnit <= $DFFF) then
      Break
    else
      Inc(Result, 3);
    Inc(Index);
  end;
  AStop := Index;
end;

function UTF8EncodedLength(const AText: string; const AReplaceInvalid: Boolean;
  out AStop: Integer): SizeInt;
begin
  Result := UTF8RangeLength(AText, 1, Length(AText), AReplaceInvalid, AStop);
end;

{ Writes AText[1..AStop - 1] as UTF-8 into ABytes, which holds exactly the
  length UTF8EncodedLength counted for that range. }
procedure WriteUTF8(const AText: string; const AStop: Integer;
  const ABytes: TBytes);
begin
  if AStop > 1 then
    WriteUTF8Chars(PWideChar(AText), AStop - 1, @ABytes[0]);
end;

{ Counts the output first and allocates it once. Growing the array per code
  point copied it ever more often as it grew, so the cost per character rose
  with the input's size (#1544). On an unpaired surrogate without
  AReplaceInvalid, ABytes holds the bytes before it. }
function EncodeUTF8(const AText: string; const AReplaceInvalid: Boolean;
  out ABytes: TBytes; out AErrorOffset: Integer): Boolean;
var
  Stop: Integer;
begin
  ABytes := nil;
  SetLength(ABytes, UTF8EncodedLength(AText, AReplaceInvalid, Stop));
  WriteUTF8(AText, Stop, ABytes);
  Result := Stop > Length(AText);
  if Result then
    AErrorOffset := -1
  else
    AErrorOffset := Stop - 1;
end;

function TryEncodeUTF8(const AText: string; out ABytes: TBytes;
  out AErrorOffset: Integer): Boolean;
begin
  Result := EncodeUTF8(AText, False, ABytes, AErrorOffset);
end;

function TryEncodeUTF8NullTerminated(const AText: string;
  out ABytes: TBytes; out AErrorOffset: Integer): Boolean;
var
  ByteLength, NulIndex: Integer;
begin
  NulIndex := Pos(#0, AText);
  if NulIndex > 0 then
  begin
    SetLength(ABytes, 0);
    AErrorOffset := NulIndex - 1;
    Exit(False);
  end;
  Result := TryEncodeUTF8(AText, ABytes, AErrorOffset);
  if not Result then
    Exit;
  ByteLength := Length(ABytes);
  SetLength(ABytes, ByteLength + 1);
  ABytes[ByteLength] := 0;
end;

function TryEncodeASCIINullTerminated(const AText: string;
  out ABytes: TBytes; out AErrorOffset: Integer): Boolean;
var
  I: Integer;
begin
  AErrorOffset := -1;
  SetLength(ABytes, Length(AText) + 1);
  for I := 1 to Length(AText) do
  begin
    if Ord(AText[I]) > $7F then
    begin
      AErrorOffset := I - 1;
      SetLength(ABytes, 0);
      Exit(False);
    end;
    ABytes[I - 1] := Byte(Ord(AText[I]));
  end;
  ABytes[Length(AText)] := 0;
  Result := True;
end;

function EncodeUTF8WithReplacement(const AText: string): TBytes;
var
  ErrorOffset: Integer;
begin
  EncodeUTF8(AText, True, Result, ErrorOffset);
end;

end.
