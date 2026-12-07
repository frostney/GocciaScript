unit Goccia.URL.Parser;

// WHATWG URL Standard §4 URLs
// https://url.spec.whatwg.org/

{$I Goccia.inc}

interface

const
  // Sentinel value meaning the port component is null
  URL_NULL_PORT = -1;

type
  // The state overrides the URL API's setters pass (URL Standard §6.1).
  TGocciaURLStateOverride = (usoSchemeStart, usoHost, usoHostname, usoPort,
    usoPathStart, usoQuery, usoFragment);

  // WHATWG URL Standard §4.1 URL representation
  // The path is stored as segments for normal URLs, or as an opaque string
  TGocciaURLPathSegments = array of string;

  TGocciaURLRecord = record
    Scheme: string;                      // e.g. 'https' — lowercased, no ':'
    Username: string;                    // percent-encoded
    Password: string;                    // percent-encoded
    Host: string;                        // serialized host: domain, IP, empty string
    HasNullHost: Boolean;               // true = host is null (no authority component)
    Port: Integer;                       // URL_NULL_PORT = null
    PathSegments: TGocciaURLPathSegments;// path segments for non-opaque paths
    HasOpaquePath: Boolean;              // true for non-special no-authority URLs
    OpaquePath: string;                  // opaque path when HasOpaquePath is true
    Query: string;                       // without leading '?', '' means empty query
    HasNullQuery: Boolean;              // true = query is null
    Fragment: string;                    // without leading '#', '' means empty fragment
    HasNullFragment: Boolean;           // true = fragment is null
    IsValid: Boolean;                    // false if parsing failed
  end;

// WHATWG URL Standard §4.4 URL parsing
// With AKeepNonASCIIDomain a special-scheme domain with a non-ASCII code
// point skips UTS #46 and keeps that code point, its ASCII letters
// lowercased: the HTTP client's parse of a domain ToASCII refuses
// (HTTPClient), so its `net` checks and non-ASCII host refusal judge the name
// as written (ADR 0221).
function ParseURL(const AInput: string;
  const AKeepNonASCIIDomain: Boolean = False): TGocciaURLRecord; overload;
function ParseURLWithBase(const AInput: string;
  const ABase: TGocciaURLRecord;
  const AKeepNonASCIIDomain: Boolean = False): TGocciaURLRecord;

// WHATWG URL Standard §4.4 basic URL parser with a URL given and a state
// override, as the URL API's setters run it. It changes AURL in place, and
// returns False when the parser returns failure; AURL then keeps what the
// parser changed before it failed, as the standard's URL does (the host
// setter's "h:99999" sets the host and fails on the port).
function ParseURLWithStateOverride(const AInput: string;
  var AURL: TGocciaURLRecord;
  const AStateOverride: TGocciaURLStateOverride): Boolean;

// WHATWG URL Standard §3.3 domain to ASCII with beStrict false, the step the
// host parser runs on a special-scheme domain: an ASCII domain lowercased, any
// other through UTS #46 ToASCII (Goccia.URL.IDNA). False when ToASCII refuses
// it, or when the result is empty or holds a forbidden domain code point. The
// `net` capability reads a host name with it (ADR 0221).
function TryURLDomainToASCII(const ADomain: string;
  out AResult: string): Boolean;

// WHATWG URL Standard §4.5 URL serializing
function SerializeURL(const AURL: TGocciaURLRecord;
  const AExcludeFragment: Boolean = False): string;
function SerializePath(const AURL: TGocciaURLRecord): string;

// WHATWG URL Standard §4.6 URL origin
function SerializeOrigin(const AURL: TGocciaURLRecord): string;

// Percent-encode/decode
function PercentEncodeForUserinfo(const AInput: string): string;
function PercentDecodeString(const AInput: string): string;

// application/x-www-form-urlencoded serialization
function SerializeFormEncoded(const AName, AValue: string): string;
function ParseFormEncoded(const AInput: string;
  out ANames: TArray<string>; out AValues: TArray<string>): Boolean;

implementation

uses
  SysUtils,

  StringBuffer,
  TextEncoding,
  TextSemantics,

  Goccia.URL.IDNA;

// ---------------------------------------------------------------------------
// Character helpers
// ---------------------------------------------------------------------------

// A set test on a UTF-16 code unit (`C in ['A'..'Z']`) compares only its low
// byte, so U+0141 would pass for 'A' and U+012F for '/'. Every test on text
// that can hold any code unit therefore goes through CharInSet or a range
// comparison.

function IsASCIIAlpha(const C: Char): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := ((C >= 'A') and (C <= 'Z')) or ((C >= 'a') and (C <= 'z'));
end;

function IsASCIIDigit(const C: Char): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := (C >= '0') and (C <= '9');
end;

function IsASCIIAlphanumeric(const C: Char): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := IsASCIIAlpha(C) or IsASCIIDigit(C);
end;

function IsASCIIHexDigit(const C: Char): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := IsASCIIDigit(C) or ((C >= 'A') and (C <= 'F')) or
            ((C >= 'a') and (C <= 'f'));
end;

function ASCIILower(const C: Char): Char; {$IFDEF FPC}inline;{$ENDIF}
begin
  if (C >= 'A') and (C <= 'Z') then
    Result := Char(Ord(C) + 32)
  else
    Result := C;
end;

function ASCIILowerString(const S: string): string;
var
  I: Integer;
begin
  Result := S;
  for I := 1 to Length(Result) do
    if (Result[I] >= 'A') and (Result[I] <= 'Z') then
      Result[I] := Char(Ord(Result[I]) + 32);
end;

function HexVal(const C: Char): Byte; {$IFDEF FPC}inline;{$ENDIF}
begin
  case C of
    '0'..'9': Result := Ord(C) - Ord('0');
    'A'..'F': Result := Ord(C) - Ord('A') + 10;
    'a'..'f': Result := Ord(C) - Ord('a') + 10;
  else
    Result := 0;
  end;
end;

// ---------------------------------------------------------------------------
// WHATWG URL Standard §1.3 Percent-encode/decode
// ---------------------------------------------------------------------------

const
  // Typed WideChar table: an untyped string constant indexes as AnsiChar in
  // delphiunicode mode and routes every digit through fpc_char_to_uchar.
  HEX_DIGITS: array[0..15] of WideChar = (
    '0', '1', '2', '3', '4', '5', '6', '7',
    '8', '9', 'A', 'B', 'C', 'D', 'E', 'F'
  );
  ASCII_MAX_CODE_POINT = $7F;
  UTF8_TWO_BYTE_MAX_CODE_POINT = $7FF;
  UTF8_THREE_BYTE_MAX_CODE_POINT = $FFFF;
  HIGH_SURROGATE_MIN = $D800;
  HIGH_SURROGATE_MAX = $DBFF;
  LOW_SURROGATE_MIN = $DC00;
  SURROGATE_MAX = $DFFF;
  SUPPLEMENTARY_CODE_POINT_BASE = $10000;
  UTF8_TWO_BYTE_PREFIX = $C0;
  UTF8_THREE_BYTE_PREFIX = $E0;
  UTF8_FOUR_BYTE_PREFIX = $F0;
  UTF8_CONTINUATION_PREFIX = $80;
  UTF8_CONTINUATION_MASK = $3F;
  UTF8_SIX_BIT_SHIFT = 6;
  UTF8_TWELVE_BIT_SHIFT = 12;
  UTF8_EIGHTEEN_BIT_SHIFT = 18;
  SURROGATE_TEN_BIT_SHIFT = 10;
  DOUBLE_DOT_ENCODED_SHORT_LENGTH = 4;
  DOUBLE_DOT_ENCODED_LONG_LENGTH = 6;
  SINGLE_DOT_ENCODED_LENGTH = 3;
  DOUBLE_DOT_LENGTH = 2;
  SINGLE_DOT_LENGTH = 1;
  SURROGATE_PAIR_LENGTH = 2;

// §1.3.1 percent-encode one byte directly into ABuffer
procedure AppendPercentEncodedByte(var ABuffer: TStringBuffer;
  const AByte: Byte); {$IFDEF FPC}inline;{$ENDIF}
begin
  ABuffer.AppendChar('%');
  ABuffer.AppendChar(HEX_DIGITS[AByte shr 4]);
  ABuffer.AppendChar(HEX_DIGITS[AByte and $0F]);
end;

// §1.3.2 percent-decode: the input's UTF-8 bytes, with each %XX sequence
// replaced by its byte. AFormEncoded additionally turns '+' into a space
// (§5.2 application/x-www-form-urlencoded parsing).
function PercentDecodeBytes(const AInput: string;
  const AFormEncoded: Boolean): TBytes;
var
  Bytes: TBytes;
  I, Count: Integer;
begin
  Bytes := EncodeUTF8WithReplacement(AInput);
  SetLength(Result, Length(Bytes));
  Count := 0;
  I := 0;
  while I <= High(Bytes) do
  begin
    if (Bytes[I] = Ord('%')) and (I + 2 <= High(Bytes)) and
       IsASCIIHexDigit(Char(Bytes[I + 1])) and
       IsASCIIHexDigit(Char(Bytes[I + 2])) then
    begin
      Result[Count] := (HexVal(Char(Bytes[I + 1])) shl 4) or
        HexVal(Char(Bytes[I + 2]));
      Inc(I, 3);
    end
    else
    begin
      if AFormEncoded and (Bytes[I] = Ord('+')) then
        Result[Count] := Ord(' ')
      else
        Result[Count] := Bytes[I];
      Inc(I);
    end;
    Inc(Count);
  end;
  SetLength(Result, Count);
end;

// §1.3.3 UTF-8 percent-decode, ending in UTF-8 decode without BOM: a byte
// sequence that is not UTF-8 becomes U+FFFD.
function PercentDecodeString(const AInput: string): string;
begin
  Result := DecodeUTF8WithReplacement(PercentDecodeBytes(AInput, False));
end;

// WHATWG URL Standard §1.3 Percent-encode sets

// C0 control percent-encode set: U+0000–U+001F and > U+007E
function InC0PercentEncodeSet(const B: Byte): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := (B < $20) or (B > $7E);
end;

// Fragment percent-encode set: C0 + {space U+0020, " U+0022, < U+003C, > U+003E, ` U+0060}
function InFragmentPercentEncodeSet(const B: Byte): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := InC0PercentEncodeSet(B) or
            (B = $20) or (B = $22) or (B = $3C) or (B = $3E) or (B = $60);
end;

// Query percent-encode set: C0 + {space, ", #, <, >}
function InQueryPercentEncodeSet(const B: Byte): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := InC0PercentEncodeSet(B) or
            (B = $20) or (B = $22) or (B = $23) or (B = $3C) or (B = $3E);
end;

// Special-query percent-encode set: query + {'}
function InSpecialQueryPercentEncodeSet(const B: Byte): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := InQueryPercentEncodeSet(B) or (B = $27);
end;

// Path percent-encode set: query + {?, ^, `, {, }}
function InPathPercentEncodeSet(const B: Byte): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := InQueryPercentEncodeSet(B) or
            (B = $3F) or (B = $5E) or (B = $60) or (B = $7B) or (B = $7D);
end;

// Userinfo percent-encode set: path + {/, :, ;, =, @, [, \, ], |}
function InUserinfoPercentEncodeSet(const B: Byte): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := InPathPercentEncodeSet(B) or
            (B = $2F) or (B = $3A) or (B = $3B) or (B = $3D) or
            (B = $40) or (B = $5B) or (B = $5C) or (B = $5D) or
            (B = $7C);
end;

// application/x-www-form-urlencoded percent-encode set (for form data)
function InFormPercentEncodeSet(const B: Byte): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  // Everything except: * - . 0-9 A-Z _ a-z
  Result := not (
    (B = $2A) or (B = $2D) or (B = $2E) or
    (B >= $30) and (B <= $39) or
    (B >= $41) and (B <= $5A) or
    (B = $5F) or
    (B >= $61) and (B <= $7A)
  );
end;

type
  TPercentEncodeSet = function(const B: Byte): Boolean;

// §1.3 UTF-8 percent-encode one code point at AInput[AIndex] (ALength = 1 for
// BMP, 2 for a surrogate pair) directly into ABuffer without temporary strings.
// TextEncoding encodes a whole string into one byte array, which
// EncodeFormComponent uses; the parser's states take one code point at a time,
// where that would be a byte array per code point.
procedure AppendUTF8PercentEncodedCodePoint(var ABuffer: TStringBuffer;
  const AInput: string; const AIndex, ALength: Integer;
  const AInSet: TPercentEncodeSet);
var
  CodePoint: Cardinal;
begin
  CodePoint := Ord(AInput[AIndex]);
  if CodePoint <= ASCII_MAX_CODE_POINT then
  begin
    if AInSet(Byte(CodePoint)) then
      AppendPercentEncodedByte(ABuffer, Byte(CodePoint))
    else
      ABuffer.AppendChar(Char(CodePoint));
    Exit;
  end;
  if (ALength = SURROGATE_PAIR_LENGTH) and (CodePoint >= HIGH_SURROGATE_MIN) and
     (CodePoint <= HIGH_SURROGATE_MAX) then
    CodePoint := SUPPLEMENTARY_CODE_POINT_BASE +
      ((CodePoint - HIGH_SURROGATE_MIN) shl SURROGATE_TEN_BIT_SHIFT) +
      Cardinal(Ord(AInput[AIndex + 1]) - LOW_SURROGATE_MIN)
  else if (CodePoint >= HIGH_SURROGATE_MIN) and
          (CodePoint <= SURROGATE_MAX) then
    CodePoint := UNICODE_REPLACEMENT_CODE_POINT;
  if CodePoint <= UTF8_TWO_BYTE_MAX_CODE_POINT then
  begin
    AppendPercentEncodedByte(ABuffer,
      UTF8_TWO_BYTE_PREFIX or Byte(CodePoint shr UTF8_SIX_BIT_SHIFT));
    AppendPercentEncodedByte(ABuffer,
      UTF8_CONTINUATION_PREFIX or Byte(CodePoint and UTF8_CONTINUATION_MASK));
  end
  else if CodePoint <= UTF8_THREE_BYTE_MAX_CODE_POINT then
  begin
    AppendPercentEncodedByte(ABuffer,
      UTF8_THREE_BYTE_PREFIX or Byte(CodePoint shr UTF8_TWELVE_BIT_SHIFT));
    AppendPercentEncodedByte(ABuffer, UTF8_CONTINUATION_PREFIX or
      Byte((CodePoint shr UTF8_SIX_BIT_SHIFT) and UTF8_CONTINUATION_MASK));
    AppendPercentEncodedByte(ABuffer,
      UTF8_CONTINUATION_PREFIX or Byte(CodePoint and UTF8_CONTINUATION_MASK));
  end
  else
  begin
    AppendPercentEncodedByte(ABuffer,
      UTF8_FOUR_BYTE_PREFIX or Byte(CodePoint shr UTF8_EIGHTEEN_BIT_SHIFT));
    AppendPercentEncodedByte(ABuffer, UTF8_CONTINUATION_PREFIX or
      Byte((CodePoint shr UTF8_TWELVE_BIT_SHIFT) and UTF8_CONTINUATION_MASK));
    AppendPercentEncodedByte(ABuffer, UTF8_CONTINUATION_PREFIX or
      Byte((CodePoint shr UTF8_SIX_BIT_SHIFT) and UTF8_CONTINUATION_MASK));
    AppendPercentEncodedByte(ABuffer,
      UTF8_CONTINUATION_PREFIX or Byte(CodePoint and UTF8_CONTINUATION_MASK));
  end;
end;

// §1.3 UTF-8 percent-encode: the input as USVString, so a lone surrogate is
// U+FFFD, then encoded as UTF-8; every byte of a non-ASCII code point is past
// U+007E and so in each set, and an ASCII byte is encoded when AInSet says so.
function UTF8PercentEncode(const AInput: string;
  const AInSet: TPercentEncodeSet): string;
var
  I, Step: Integer;
  Buffer: TStringBuffer;
begin
  if AInput = '' then
    Exit('');
  Buffer := TStringBuffer.Create(Length(AInput));
  I := 1;
  while I <= Length(AInput) do
  begin
    Step := CodePointSequenceLengthAt(AInput, I);
    AppendUTF8PercentEncodedCodePoint(Buffer, AInput, I, Step, AInSet);
    Inc(I, Step);
  end;
  Result := Buffer.ToString;
end;

function PercentEncodeForUserinfo(const AInput: string): string;
begin
  Result := UTF8PercentEncode(AInput, InUserinfoPercentEncodeSet);
end;

// §5.1 application/x-www-form-urlencoded serializing of one name or value:
// UTF-8 percent-encode with the form set, a space as '+'.
function EncodeFormComponent(const AInput: string): string;
var
  Bytes: TBytes;
  I: Integer;
  Buffer: TStringBuffer;
begin
  Bytes := EncodeUTF8WithReplacement(AInput);
  Buffer := TStringBuffer.Create(Length(Bytes) * 2);
  for I := 0 to High(Bytes) do
    if Bytes[I] = $20 then
      Buffer.AppendChar('+')
    else if (Bytes[I] > $7F) or InFormPercentEncodeSet(Bytes[I]) then
      AppendPercentEncodedByte(Buffer, Bytes[I])
    else
      Buffer.AppendChar(Char(Bytes[I]));
  Result := Buffer.ToString;
end;

// §5.2 step 5: '+' is a space, then percent-decode and UTF-8 decode without
// BOM.
function DecodeFormComponent(const AInput: string): string;
begin
  Result := DecodeUTF8WithReplacement(PercentDecodeBytes(AInput, True));
end;

// WHATWG URL Standard §5.1 application/x-www-form-urlencoded serializing
function SerializeFormEncoded(const AName, AValue: string): string;
begin
  Result := EncodeFormComponent(AName) + '=' + EncodeFormComponent(AValue);
end;

// WHATWG URL Standard §5.2 application/x-www-form-urlencoded parsing
function ParseFormEncoded(const AInput: string;
  out ANames: TArray<string>; out AValues: TArray<string>): Boolean;
var
  Sequences: TArray<string>;
  I, Start, PartCount, PartIndex, OutputCount, EqPos: Integer;
  S, Name, Value: string;
begin
  SetLength(ANames, 0);
  SetLength(AValues, 0);

  // Split by '&'
  if AInput = '' then
  begin
    Result := True;
    Exit;
  end;

  // Split on '&' separator in one linear pass
  PartCount := 1;
  for I := 1 to Length(AInput) do
    if AInput[I] = '&' then
      Inc(PartCount);
  SetLength(Sequences, PartCount);
  PartIndex := 0;
  Start := 1;
  for I := 1 to Length(AInput) do
    if AInput[I] = '&' then
    begin
      Sequences[PartIndex] := Copy(AInput, Start, I - Start);
      Inc(PartIndex);
      Start := I + 1;
    end;
  Sequences[PartIndex] := Copy(AInput, Start, Length(AInput) - Start + 1);

  SetLength(ANames, PartCount);
  SetLength(AValues, PartCount);
  OutputCount := 0;
  for I := 0 to High(Sequences) do
  begin
    S := Sequences[I];
    if S = '' then Continue;
    // Split on first '='
    EqPos := Pos('=', S);
    if EqPos > 0 then
    begin
      Name := Copy(S, 1, EqPos - 1);
      Value := Copy(S, EqPos + 1, Length(S) - EqPos);
    end
    else
    begin
      Name := S;
      Value := '';
    end;
    ANames[OutputCount] := DecodeFormComponent(Name);
    AValues[OutputCount] := DecodeFormComponent(Value);
    Inc(OutputCount);
  end;
  SetLength(ANames, OutputCount);
  SetLength(AValues, OutputCount);
  Result := True;
end;

// ---------------------------------------------------------------------------
// WHATWG URL Standard §3 Hosts
// ---------------------------------------------------------------------------

// Check if a string is a valid Windows drive letter (e.g. "C:" or "C|")
function IsWindowsDriveLetter(const S: string): Boolean;
begin
  Result := (Length(S) = 2) and IsASCIIAlpha(S[1]) and ((S[2] = ':') or (S[2] = '|'));
end;

// Check if a string is a normalized Windows drive letter (e.g. "C:")
function IsNormalizedWindowsDriveLetter(const S: string): Boolean;
begin
  Result := (Length(S) = 2) and IsASCIIAlpha(S[1]) and (S[2] = ':');
end;

// Normalize a Windows drive letter: replace '|' with ':'
function NormalizeWindowsDriveLetter(const S: string): string;
begin
  Result := S;
  if (Length(Result) = 2) and (Result[2] = '|') then
    Result[2] := ':';
end;

// WHATWG URL Standard §3.1 hosts: a forbidden host code point, and a
// forbidden domain code point, which adds the C0 controls, U+0025 (%) and
// U+007F DELETE.
function IsForbiddenHostCodePoint(const C: Char): Boolean;
begin
  Result := CharInSet(C, [#0, #9, #10, #13, ' ', '#', '/', ':', '<', '>', '?',
    '@', '[', '\', ']', '^', '|']);
end;

function IsForbiddenDomainCodePoint(const C: Char): Boolean;
begin
  Result := IsForbiddenHostCodePoint(C) or (Ord(C) <= $1F) or (C = '%') or
    (Ord(C) = $7F);
end;

const
  // An IPv4 number past every limit the IPv4 parser checks (the largest is
  // 2^32), so counting stops there instead of overflowing.
  IPV4_NUMBER_SATURATED: QWord = QWord($100000000);

type
  TIPv6Address = array[0..7] of Word;

// §3.5 IPv4 number parser. AValue saturates at IPV4_NUMBER_SATURATED, which
// every limit the IPv4 parser applies already rejects.
function ParseIPv4Number(const AInput: string; out AValue: QWord;
  out AValidationError: Boolean): Boolean;
var
  S: string;
  Radix, Digit, I: Integer;
  C: Char;
begin
  AValue := 0;
  AValidationError := False;
  Result := False;
  if AInput = '' then
    Exit;
  S := AInput;
  Radix := 10;
  if (Length(S) >= 2) and (S[1] = '0') and ((S[2] = 'x') or (S[2] = 'X')) then
  begin
    AValidationError := True;
    Delete(S, 1, 2);
    Radix := 16;
  end
  else if (Length(S) >= 2) and (S[1] = '0') then
  begin
    AValidationError := True;
    Delete(S, 1, 1);
    Radix := 8;
  end;
  if S = '' then
    Exit(True);
  for I := 1 to Length(S) do
  begin
    C := S[I];
    if not IsASCIIHexDigit(C) then
      Exit;
    Digit := HexVal(C);
    if Digit >= Radix then
      Exit;
    if AValue < IPV4_NUMBER_SATURATED then
    begin
      AValue := AValue * QWord(Radix) + QWord(Digit);
      if AValue > IPV4_NUMBER_SATURATED then
        AValue := IPV4_NUMBER_SATURATED;
    end;
  end;
  Result := True;
end;

// Strictly splits AInput on '.', as the standard's "strictly split" does:
// every '.' ends a part, so "a." gives "a" and "".
function SplitOnDots(const AInput: string): TArray<string>;
var
  I, Start, Count: Integer;
begin
  SetLength(Result, 1);
  Count := 0;
  Start := 1;
  for I := 1 to Length(AInput) do
    if AInput[I] = '.' then
    begin
      Result[Count] := Copy(AInput, Start, I - Start);
      Inc(Count);
      SetLength(Result, Count + 1);
      Start := I + 1;
    end;
  Result[Count] := Copy(AInput, Start, Length(AInput) - Start + 1);
end;

// §3.5 ends in a number checker
function EndsInANumber(const AInput: string): Boolean;
var
  Parts: TArray<string>;
  Last: string;
  I: Integer;
  AllDigits: Boolean;
  Value: QWord;
  NonDecimal: Boolean;
begin
  Parts := SplitOnDots(AInput);
  if (Parts[High(Parts)] = '') and (Length(Parts) > 1) then
    SetLength(Parts, Length(Parts) - 1);
  Last := Parts[High(Parts)];
  if Last <> '' then
  begin
    AllDigits := True;
    for I := 1 to Length(Last) do
      if not IsASCIIDigit(Last[I]) then
      begin
        AllDigits := False;
        Break;
      end;
    if AllDigits then
      Exit(True);
  end;
  Result := ParseIPv4Number(Last, Value, NonDecimal);
end;

// §3.5 IPv4 parser
function ParseIPv4(const AInput: string; out AAddress: Cardinal): Boolean;
var
  Parts: TArray<string>;
  Numbers: array[0..3] of QWord;
  Count, I: Integer;
  NonDecimal: Boolean;
  IPv4, Limit: QWord;
begin
  AAddress := 0;
  Result := False;
  Parts := SplitOnDots(AInput);
  if (Parts[High(Parts)] = '') and (Length(Parts) > 1) then
    SetLength(Parts, Length(Parts) - 1);
  Count := Length(Parts);
  if Count > 4 then
    Exit;
  for I := 0 to Count - 1 do
    if not ParseIPv4Number(Parts[I], Numbers[I], NonDecimal) then
      Exit;
  for I := 0 to Count - 2 do
    if Numbers[I] > 255 then
      Exit;
  // The last number is below 256^(5 - count).
  Limit := QWord(1) shl (8 * (5 - Count));
  if Numbers[Count - 1] >= Limit then
    Exit;
  IPv4 := Numbers[Count - 1];
  for I := 0 to Count - 2 do
    IPv4 := IPv4 + Numbers[I] * (QWord(1) shl (8 * (3 - I)));
  AAddress := Cardinal(IPv4);
  Result := True;
end;

// §3.6 IPv4 serializer
function SerializeIPv4(const AAddress: Cardinal): string;
begin
  Result := IntToStr((AAddress shr 24) and $FF) + '.' +
    IntToStr((AAddress shr 16) and $FF) + '.' +
    IntToStr((AAddress shr 8) and $FF) + '.' +
    IntToStr(AAddress and $FF);
end;

// §3.5 IPv6 parser, on the input without its brackets
function ParseIPv6(const AInput: string; out AAddress: TIPv6Address): Boolean;
var
  PieceIndex, Compress, Pointer, Len, Value, PieceLength, NumbersSeen,
    IPv4Piece, Swaps, Temp: Integer;

  function C: Char;
  begin
    if Pointer <= Len then
      Result := AInput[Pointer]
    else
      Result := #0;
  end;

  function AtEOF: Boolean;
  begin
    Result := Pointer > Len;
  end;

var
  Digit: Integer;
begin
  Result := False;
  FillChar(AAddress, SizeOf(AAddress), 0);
  PieceIndex := 0;
  Compress := -1;
  Pointer := 1;
  Len := Length(AInput);

  if not AtEOF and (C = ':') then
  begin
    if (Pointer + 1 > Len) or (AInput[Pointer + 1] <> ':') then
      Exit;
    Inc(Pointer, 2);
    Inc(PieceIndex);
    Compress := PieceIndex;
  end;

  while not AtEOF do
  begin
    if PieceIndex = 8 then
      Exit;
    if C = ':' then
    begin
      if Compress <> -1 then
        Exit;
      Inc(Pointer);
      Inc(PieceIndex);
      Compress := PieceIndex;
      Continue;
    end;
    Value := 0;
    PieceLength := 0;
    while (PieceLength < 4) and not AtEOF and IsASCIIHexDigit(C) do
    begin
      Value := Value * $10 + HexVal(C);
      Inc(Pointer);
      Inc(PieceLength);
    end;
    if not AtEOF and (C = '.') then
    begin
      if PieceLength = 0 then
        Exit;
      Dec(Pointer, PieceLength);
      if PieceIndex > 6 then
        Exit;
      NumbersSeen := 0;
      while not AtEOF do
      begin
        IPv4Piece := -1;
        if NumbersSeen > 0 then
        begin
          if (C = '.') and (NumbersSeen < 4) then
            Inc(Pointer)
          else
            Exit;
        end;
        if AtEOF or not IsASCIIDigit(C) then
          Exit;
        while not AtEOF and IsASCIIDigit(C) do
        begin
          Digit := Ord(C) - Ord('0');
          if IPv4Piece = -1 then
            IPv4Piece := Digit
          else if IPv4Piece = 0 then
            Exit
          else
            IPv4Piece := IPv4Piece * 10 + Digit;
          if IPv4Piece > 255 then
            Exit;
          Inc(Pointer);
        end;
        AAddress[PieceIndex] := Word(AAddress[PieceIndex] * $100 + IPv4Piece);
        Inc(NumbersSeen);
        if (NumbersSeen = 2) or (NumbersSeen = 4) then
          Inc(PieceIndex);
      end;
      if NumbersSeen <> 4 then
        Exit;
      Break;
    end
    else if not AtEOF and (C = ':') then
    begin
      Inc(Pointer);
      if AtEOF then
        Exit;
    end
    else if not AtEOF then
      Exit;
    AAddress[PieceIndex] := Word(Value);
    Inc(PieceIndex);
  end;

  if Compress <> -1 then
  begin
    Swaps := PieceIndex - Compress;
    PieceIndex := 7;
    while (PieceIndex <> 0) and (Swaps > 0) do
    begin
      Temp := AAddress[PieceIndex];
      AAddress[PieceIndex] := AAddress[Compress + Swaps - 1];
      AAddress[Compress + Swaps - 1] := Word(Temp);
      Dec(PieceIndex);
      Dec(Swaps);
    end;
  end
  else if PieceIndex <> 8 then
    Exit;
  Result := True;
end;

// §3.6 find the IPv6 address compressed piece index: the first longest run
// of two or more zero pieces, or -1.
function IPv6CompressedPieceIndex(const AAddress: TIPv6Address): Integer;
var
  LongestIndex, LongestSize, FoundIndex, FoundSize, PieceIndex: Integer;
begin
  LongestIndex := -1;
  LongestSize := 1;
  FoundIndex := -1;
  FoundSize := 0;
  for PieceIndex := 0 to 7 do
    if AAddress[PieceIndex] <> 0 then
    begin
      if FoundSize > LongestSize then
      begin
        LongestIndex := FoundIndex;
        LongestSize := FoundSize;
      end;
      FoundIndex := -1;
      FoundSize := 0;
    end
    else
    begin
      if FoundIndex = -1 then
        FoundIndex := PieceIndex;
      Inc(FoundSize);
    end;
  if FoundSize > LongestSize then
    Result := FoundIndex
  else
    Result := LongestIndex;
end;

// §3.6 IPv6 serializer
function SerializeIPv6(const AAddress: TIPv6Address): string;
var
  Compress, PieceIndex: Integer;
  IgnoringZeroPieces: Boolean;
begin
  Result := '';
  Compress := IPv6CompressedPieceIndex(AAddress);
  IgnoringZeroPieces := False;
  for PieceIndex := 0 to 7 do
  begin
    if IgnoringZeroPieces and (AAddress[PieceIndex] = 0) then
      Continue
    else if IgnoringZeroPieces then
      IgnoringZeroPieces := False;
    if Compress = PieceIndex then
    begin
      if PieceIndex = 0 then
        Result := Result + '::'
      else
        Result := Result + ':';
      IgnoringZeroPieces := True;
      Continue;
    end;
    Result := Result + LowerCase(IntToHex(AAddress[PieceIndex], 1));
    if PieceIndex <> 7 then
      Result := Result + ':';
  end;
end;

function IsASCIIString(const S: string): Boolean;
var
  I: Integer;
begin
  for I := 1 to Length(S) do
    if Ord(S[I]) > $7F then
      Exit(False);
  Result := True;
end;

// §3.3 domain to ASCII: the domain parser with beStrict false. An ASCII
// domain is lowercased, whatever UTS #46 would say of it; any other goes
// through UTS #46 ToASCII (Goccia.URL.IDNA.TryDomainToASCII), unless AKeepNonASCII.
function DomainToASCII(const ADomain: string; const AKeepNonASCII: Boolean;
  out AResult: string): Boolean;
var
  I: Integer;
begin
  if AKeepNonASCII or IsASCIIString(ADomain) then
    AResult := ASCIILowerString(ADomain)
  else if not TryDomainToASCII(ADomain, AResult) then
    Exit(False);
  if AResult = '' then
    Exit(False);
  for I := 1 to Length(AResult) do
    if IsForbiddenDomainCodePoint(AResult[I]) then
      Exit(False);
  Result := True;
end;

function TryURLDomainToASCII(const ADomain: string;
  out AResult: string): Boolean;
begin
  Result := DomainToASCII(ADomain, False, AResult);
end;

// §3.5 opaque-host parser
function ParseOpaqueHost(const AInput: string; out AHost: string): Boolean;
var
  I: Integer;
begin
  AHost := '';
  for I := 1 to Length(AInput) do
    if IsForbiddenHostCodePoint(AInput[I]) then
      Exit(False);
  AHost := UTF8PercentEncode(AInput, InC0PercentEncodeSet);
  Result := True;
end;

// §3.5 host parser, returning the host serialized (§3.6). AIsSpecial is the
// inverse of the standard's isOpaque.
function ParseHost(const AInput: string; const AIsSpecial,
  AKeepNonASCIIDomain: Boolean; out AHost: string): Boolean;
var
  Domain, ASCIIDomain: string;
  IPv4: Cardinal;
  IPv6: TIPv6Address;
begin
  AHost := '';
  if (AInput <> '') and (AInput[1] = '[') then
  begin
    if AInput[Length(AInput)] <> ']' then
      Exit(False);
    if not ParseIPv6(Copy(AInput, 2, Length(AInput) - 2), IPv6) then
      Exit(False);
    AHost := '[' + SerializeIPv6(IPv6) + ']';
    Exit(True);
  end;

  if not AIsSpecial then
    Exit(ParseOpaqueHost(AInput, AHost));

  // The host state refuses an empty special host before parsing it.
  if AInput = '' then
    Exit(False);

  Domain := PercentDecodeString(AInput);
  if not DomainToASCII(Domain, AKeepNonASCIIDomain, ASCIIDomain) then
    Exit(False);

  if EndsInANumber(ASCIIDomain) then
  begin
    if not ParseIPv4(ASCIIDomain, IPv4) then
      Exit(False);
    AHost := SerializeIPv4(IPv4);
    Exit(True);
  end;

  AHost := ASCIIDomain;
  Result := True;
end;

// ---------------------------------------------------------------------------
// WHATWG URL Standard §4 special schemes
// ---------------------------------------------------------------------------

// WHATWG URL §4.1 special scheme list
function IsSpecialScheme(const AScheme: string): Boolean;
begin
  Result := (AScheme = 'ftp') or (AScheme = 'file') or
            (AScheme = 'http') or (AScheme = 'https') or
            (AScheme = 'ws') or (AScheme = 'wss');
end;

// WHATWG URL §4.1 default port
function DefaultPortForScheme(const AScheme: string): Integer;
begin
  if AScheme = 'ftp' then Result := 21
  else if (AScheme = 'http') or (AScheme = 'ws') then Result := 80
  else if (AScheme = 'https') or (AScheme = 'wss') then Result := 443
  else Result := URL_NULL_PORT;
end;

function URLHasCredentials(const AURL: TGocciaURLRecord): Boolean;
begin
  Result := (AURL.Username <> '') or (AURL.Password <> '');
end;

// ---------------------------------------------------------------------------
// WHATWG URL Standard §4.5 URL serializing
// ---------------------------------------------------------------------------

// WHATWG URL §4.5.1 URL path serializing
function SerializePath(const AURL: TGocciaURLRecord): string;
var
  I, TotalLength, Offset, SegmentLength: Integer;
begin
  if AURL.HasOpaquePath then
  begin
    Result := AURL.OpaquePath;
    Exit;
  end;
  if Length(AURL.PathSegments) = 0 then
  begin
    Result := '';
    Exit;
  end;
  TotalLength := Length(AURL.PathSegments);
  for I := 0 to High(AURL.PathSegments) do
    Inc(TotalLength, Length(AURL.PathSegments[I]));
  SetLength(Result, TotalLength);
  Offset := 1;
  for I := 0 to High(AURL.PathSegments) do
  begin
    Result[Offset] := '/';
    Inc(Offset);
    SegmentLength := Length(AURL.PathSegments[I]);
    if SegmentLength > 0 then
    begin
      Move(AURL.PathSegments[I][1], Result[Offset],
        SegmentLength * SizeOf(Char));
      Inc(Offset, SegmentLength);
    end;
  end;
end;

// WHATWG URL §4.5 URL serializer
function SerializeURL(const AURL: TGocciaURLRecord;
  const AExcludeFragment: Boolean): string;
begin
  // Step 1: output = url.scheme + ':'
  Result := AURL.Scheme + ':';

  // Step 2: if host is not null
  if not AURL.HasNullHost then
  begin
    Result := Result + '//';
    // If url includes credentials
    if URLHasCredentials(AURL) then
    begin
      Result := Result + AURL.Username;
      if AURL.Password <> '' then
        Result := Result + ':' + AURL.Password;
      Result := Result + '@';
    end;
    // Host
    Result := Result + AURL.Host;
    // Port
    if AURL.Port <> URL_NULL_PORT then
      Result := Result + ':' + IntToStr(AURL.Port);
  end
  // Step 3: file with null host → '//'
  else if AURL.Scheme = 'file' then
    Result := Result + '//';

  // Step 4/5: path
  if AURL.HasOpaquePath then
    Result := Result + AURL.OpaquePath
  else
  begin
    // If url.host is null, path has more than one segment, first is ''
    if AURL.HasNullHost and (Length(AURL.PathSegments) > 1) and
       (AURL.PathSegments[0] = '') then
      Result := Result + '/.';
    Result := Result + SerializePath(AURL);
  end;

  // Step 6: query
  if not AURL.HasNullQuery then
    Result := Result + '?' + AURL.Query;

  // Step 7: fragment
  if not AExcludeFragment and not AURL.HasNullFragment then
    Result := Result + '#' + AURL.Fragment;
end;

// WHATWG URL §4.6 URL origin
function SerializeOrigin(const AURL: TGocciaURLRecord): string;
begin
  // Tuple origins for special schemes (except file)
  if (AURL.Scheme = 'http') or (AURL.Scheme = 'https') or
     (AURL.Scheme = 'ftp') or (AURL.Scheme = 'ws') or (AURL.Scheme = 'wss') then
  begin
    Result := AURL.Scheme + '://' + AURL.Host;
    if AURL.Port <> URL_NULL_PORT then
      Result := Result + ':' + IntToStr(AURL.Port);
    Exit;
  end;
  // Opaque origin
  Result := 'null';
end;

// ---------------------------------------------------------------------------
// WHATWG URL Standard §4.4 URL parsing — state machine
// ---------------------------------------------------------------------------

type
  TURLParserState = (
    upsSchemeStart, upsScheme, upsNoScheme, upsSpecialRelativeOrAuthority,
    upsPathOrAuthority, upsRelative, upsRelativeSlash, upsSpecialAuthoritySlashes,
    upsSpecialAuthorityIgnoreSlashes, upsAuthority, upsHost, upsHostname,
    upsPort, upsFile, upsFileSlash, upsFileHost, upsPathStart, upsPath,
    upsOpaquePath, upsQuery, upsFragment, upsDone, upsFailure
  );

// Shorten a URL's path: WHATWG §4.5.4 shorten a URL's path
procedure ShortenPath(const AScheme: string; var APath: TGocciaURLPathSegments);
var
  N: Integer;
begin
  N := Length(APath);
  if N = 0 then Exit;

  // For 'file' with a normalized Windows drive letter at path[0], keep it
  if (AScheme = 'file') and (N = 1) and IsNormalizedWindowsDriveLetter(APath[0]) then
    Exit;

  // Remove last path segment
  SetLength(APath, N - 1);
end;

// Append a string to the path segments
procedure AppendPathSegment(var APath: TGocciaURLPathSegments;
  const ASegment: string);
var
  N: Integer;
begin
  N := Length(APath);
  SetLength(APath, N + 1);
  APath[N] := ASegment;
end;

// Check if a string starts with a Windows drive letter followed by / \ ? #
function StartsWithWindowsDriveLetter(const S: string): Boolean;
begin
  Result := (Length(S) >= 2) and IsASCIIAlpha(S[1]) and
            ((S[2] = ':') or (S[2] = '|')) and
            ((Length(S) = 2) or CharInSet(S[3], ['/', '\', '?', '#']));
end;

const
  // Sentinel for EOF
  EOF_CHAR = #0;

function IsDoubleDotPathSegment(const ASegment: string): Boolean;
begin
  case Length(ASegment) of
    DOUBLE_DOT_LENGTH:
      Result := ASegment = '..';
    DOUBLE_DOT_ENCODED_SHORT_LENGTH:
      Result := (ASegment = '.%2e') or (ASegment = '.%2E') or
        (ASegment = '%2e.') or (ASegment = '%2E.');
    DOUBLE_DOT_ENCODED_LONG_LENGTH:
      Result := (ASegment = '%2e%2e') or (ASegment = '%2E%2E') or
        (ASegment = '%2E%2e') or (ASegment = '%2e%2E');
  else
    Result := False;
  end;
end;

function IsSingleDotPathSegment(const ASegment: string): Boolean;
begin
  case Length(ASegment) of
    SINGLE_DOT_LENGTH:
      Result := ASegment = '.';
    SINGLE_DOT_ENCODED_LENGTH:
      Result := (ASegment = '%2e') or (ASegment = '%2E');
  else
    Result := False;
  end;
end;

// With AHasStateOverride the parser starts from AURL, the URL given.
function ParseURLInternal(const AInput: string; const AHasBase: Boolean;
  const ABase: TGocciaURLRecord; const AStateOverride: TURLParserState;
  const AHasStateOverride, AKeepNonASCIIDomain: Boolean;
  const AURL: TGocciaURLRecord): TGocciaURLRecord;
var
  Input: string;
  URL: TGocciaURLRecord;
  State: TURLParserState;
  I, Len: Integer;
  C: Char;
  Buffer: string;
  BufferBuilder, CleanBuilder, OpaquePathBuilder,
    UsernameBuilder, PasswordBuilder: TStringBuffer;
  AtSignSeen, InsideBrackets, PasswordTokenSeen, OpaquePathActive: Boolean;
  IsSpecial: Boolean;
  PortNum: Integer;
  Host: string;
  Segment: string;
  J, K, Start, Stop: Integer;

  function Peek(const AOffset: Integer): Char;
  begin
    if (I + AOffset >= 1) and (I + AOffset <= Len) then
      Result := Input[I + AOffset]
    else
      Result := EOF_CHAR;
  end;

  // The end of the input, which a U+0000 in it is not.
  function AtEOF: Boolean;
  begin
    Result := I > Len;
  end;

  function CurrentChar: Char;
  begin
    if (I >= 1) and (I <= Len) then
      Result := Input[I]
    else
      Result := EOF_CHAR;
  end;

begin
  if AHasStateOverride then
    URL := AURL
  else
  begin
    // Initialize the URL record
    FillChar(URL, SizeOf(URL), 0);
    URL.HasNullHost := True;
    URL.HasNullQuery := True;
    URL.HasNullFragment := True;
    URL.Port := URL_NULL_PORT;
  end;

  // The URL API converts its argument to USVString before the parser runs,
  // so a lone surrogate is U+FFFD here, and removing tabs and newlines below
  // cannot join two unpaired halves into a pair.
  if IsWellFormedUTF16(AInput) then
    Input := AInput
  else
    Input := ToWellFormedUTF16(AInput);

  // §4.4 step 1.3: when no URL is given, remove any leading and trailing C0
  // control or space (U+0000 to U+0020)
  if not AHasStateOverride then
  begin
    Start := 1;
    while (Start <= Length(Input)) and (Ord(Input[Start]) <= $20) do
      Inc(Start);
    Stop := Length(Input);
    while (Stop >= Start) and (Ord(Input[Stop]) <= $20) do
      Dec(Stop);
    if (Start > 1) or (Stop < Length(Input)) then
      Input := Copy(Input, Start, Stop - Start + 1);
  end;

  // §4.4 step 2: remove ASCII tabs and newlines in one linear pass
  Start := 0;
  for J := 1 to Length(Input) do
    if CharInSet(Input[J], [#9, #10, #13]) then
    begin
      Start := J;
      Break;
    end;
  if Start > 0 then
  begin
    CleanBuilder := TStringBuffer.Create(Length(Input));
    if Start > 1 then
      CleanBuilder.Append(Copy(Input, 1, Start - 1));
    for J := Start + 1 to Length(Input) do
      if not CharInSet(Input[J], [#9, #10, #13]) then
        CleanBuilder.AppendChar(Input[J]);
    Input := CleanBuilder.ToString;
  end;

  Len := Length(Input);

  State := AStateOverride;
  if not AHasStateOverride then
    State := upsSchemeStart;

  Buffer := '';
  BufferBuilder := TStringBuffer.Create;
  AtSignSeen := False;
  InsideBrackets := False;
  PasswordTokenSeen := False;
  OpaquePathActive := False;
  I := 1;
  IsSpecial := AHasStateOverride and IsSpecialScheme(URL.Scheme);

  // Main state machine loop
  while State <> upsDone do
  begin
    C := CurrentChar;
    // At the end of the input C is EOF_CHAR, which a U+0000 in the input is
    // as well, so the end is tested with AtEOF.

    case State of
      // §4.4.1 scheme start state
      upsSchemeStart:
      begin
        if IsASCIIAlpha(C) then
        begin
          BufferBuilder.AppendChar(ASCIILower(C));
          State := upsScheme;
          Inc(I);
        end
        else if not AHasStateOverride then
        begin
          State := upsNoScheme;
          // Do not advance pointer
        end
        else
        begin
          State := upsFailure;
        end;
      end;

      // §4.4.2 scheme state
      upsScheme:
      begin
        if IsASCIIAlphanumeric(C) or (C = '+') or (C = '-') or (C = '.') then
        begin
          BufferBuilder.AppendChar(ASCIILower(C));
          Inc(I);
        end
        else if (C = ':') and AHasStateOverride then
        begin
          Buffer := BufferBuilder.ToString;
          BufferBuilder.Clear;
          // §4.4.2 step 2.1 with a state override: a special scheme stays
          // special, a URL with credentials or a port does not become file,
          // and a file URL with an empty host keeps its scheme
          if (IsSpecialScheme(URL.Scheme) = IsSpecialScheme(Buffer)) and
             not ((URLHasCredentials(URL) or (URL.Port <> URL_NULL_PORT)) and
                  (Buffer = 'file')) and
             not ((URL.Scheme = 'file') and not URL.HasNullHost and
                  (URL.Host = '')) then
          begin
            URL.Scheme := Buffer;
            if URL.Port = DefaultPortForScheme(URL.Scheme) then
              URL.Port := URL_NULL_PORT;
          end;
          State := upsDone;
        end
        else if C = ':' then
        begin
          URL.Scheme := BufferBuilder.ToString;
          BufferBuilder.Clear;
          IsSpecial := IsSpecialScheme(URL.Scheme);

          if URL.Scheme = 'file' then
          begin
            State := upsFile;
            Inc(I);
          end
          else if IsSpecial and AHasBase and (ABase.Scheme = URL.Scheme) then
          begin
            State := upsSpecialRelativeOrAuthority;
            Inc(I);
          end
          else if IsSpecial then
          begin
            State := upsSpecialAuthoritySlashes;
            Inc(I);
          end
          else if (I < Len) and (Input[I + 1] = '/') then
          begin
            State := upsPathOrAuthority;
            Inc(I, 2);
          end
          else
          begin
            URL.HasOpaquePath := True;
            OpaquePathBuilder := TStringBuffer.Create;
            OpaquePathActive := True;
            State := upsOpaquePath;
            Inc(I);
          end;
        end
        else if not AHasStateOverride then
        begin
          // No colon found — rewind and treat as no scheme
          BufferBuilder.Clear;
          URL.Scheme := '';
          State := upsNoScheme;
          I := 1;
        end
        else
        begin
          State := upsFailure;
        end;
      end;

      // §4.4.3 no scheme state
      upsNoScheme:
      begin
        if not AHasBase then
        begin
          State := upsFailure;
        end
        else if ABase.HasOpaquePath then
        begin
          if C <> '#' then
          begin
            State := upsFailure;
          end
          else
          begin
            // Copy base path and query, set fragment
            URL.Scheme := ABase.Scheme;
            URL.HasOpaquePath := True;
            URL.OpaquePath := ABase.OpaquePath;
            URL.Query := ABase.Query;
            URL.HasNullQuery := ABase.HasNullQuery;
            URL.Fragment := '';
            URL.HasNullFragment := False;
            State := upsFragment;
            Inc(I);
          end;
        end
        else if ABase.Scheme <> 'file' then
        begin
          State := upsRelative;
        end
        else
        begin
          State := upsFile;
        end;
      end;

      // §4.4.4 special relative or authority state
      upsSpecialRelativeOrAuthority:
      begin
        if (C = '/') and (Peek(1) = '/') then
        begin
          State := upsSpecialAuthorityIgnoreSlashes;
          Inc(I, 2);
        end
        else
        begin
          State := upsRelative;
          // Do not advance
        end;
      end;

      // §4.4.5 path or authority state
      upsPathOrAuthority:
      begin
        if C = '/' then
        begin
          State := upsAuthority;
          Inc(I);
        end
        else
        begin
          State := upsPath;
          // Do not advance
        end;
      end;

      // §4.4.6 relative state
      upsRelative:
      begin
        // Copy base scheme
        URL.Scheme := ABase.Scheme;
        IsSpecial := IsSpecialScheme(URL.Scheme);

        if C = '/' then
        begin
          State := upsRelativeSlash;
          Inc(I);
        end
        else if IsSpecial and (C = '\') then
        begin
          State := upsRelativeSlash;
          Inc(I);
        end
        else
        begin
          // Copy base URL components
          URL.Username := ABase.Username;
          URL.Password := ABase.Password;
          URL.Host := ABase.Host;
          URL.HasNullHost := ABase.HasNullHost;
          URL.Port := ABase.Port;
          URL.PathSegments := Copy(ABase.PathSegments);
          URL.Query := ABase.Query;
          URL.HasNullQuery := ABase.HasNullQuery;

          if C = '?' then
          begin
            URL.Query := '';
            URL.HasNullQuery := False;
            State := upsQuery;
            Inc(I);
          end
          else if C = '#' then
          begin
            URL.Fragment := '';
            URL.HasNullFragment := False;
            State := upsFragment;
            Inc(I);
          end
          else if not AtEOF then
          begin
            URL.Query := '';
            URL.HasNullQuery := True;
            ShortenPath(URL.Scheme, URL.PathSegments);
            State := upsPath;
            // Do not advance
          end
          else
          begin
            State := upsDone;
          end;
        end;
      end;

      // §4.4.7 relative slash state
      upsRelativeSlash:
      begin
        if IsSpecial and ((C = '/') or (C = '\')) then
        begin
          State := upsSpecialAuthorityIgnoreSlashes;
          Inc(I);
        end
        else if C = '/' then
        begin
          State := upsAuthority;
          Inc(I);
        end
        else
        begin
          URL.Username := ABase.Username;
          URL.Password := ABase.Password;
          URL.Host := ABase.Host;
          URL.HasNullHost := ABase.HasNullHost;
          URL.Port := ABase.Port;
          State := upsPath;
          // Do not advance
        end;
      end;

      // §4.4.8 special authority slashes state
      upsSpecialAuthoritySlashes:
      begin
        if (C = '/') and (Peek(1) = '/') then
        begin
          State := upsSpecialAuthorityIgnoreSlashes;
          Inc(I, 2);
        end
        else
        begin
          State := upsSpecialAuthorityIgnoreSlashes;
          // Do not advance
        end;
      end;

      // §4.4.9 special authority ignore slashes state
      upsSpecialAuthorityIgnoreSlashes:
      begin
        if (C = '/') or (C = '\') then
          Inc(I)
        else
          State := upsAuthority;
        // Do not advance in the else case
      end;

      // §4.4.10 authority state
      upsAuthority:
      begin
        if C = '@' then
        begin
          // If we already saw a '@', the current buffer is prefixed with %40
          if not AtSignSeen then
          begin
            UsernameBuilder := TStringBuffer.Create;
            PasswordBuilder := TStringBuffer.Create;
          end
          else if PasswordTokenSeen then
            PasswordBuilder.Append('%40')
          else
            UsernameBuilder.Append('%40');
          AtSignSeen := True;

          // §4.4 authority state: each code point of the buffer is appended
          // to the username, or to the password after the first ':' of the
          // whole userinfo, so the parts before every '@' are kept.
          Buffer := BufferBuilder.ToString;
          BufferBuilder.Clear;
          J := 1;
          while J <= Length(Buffer) do
          begin
            K := CodePointSequenceLengthAt(Buffer, J);
            if (Buffer[J] = ':') and not PasswordTokenSeen then
              PasswordTokenSeen := True
            else if PasswordTokenSeen then
              AppendUTF8PercentEncodedCodePoint(PasswordBuilder, Buffer, J, K,
                InUserinfoPercentEncodeSet)
            else
              AppendUTF8PercentEncodedCodePoint(UsernameBuilder, Buffer, J, K,
                InUserinfoPercentEncodeSet);
            Inc(J, K);
          end;

          Inc(I);
        end
        else if AtEOF or CharInSet(C, ['/', '?', '#']) or (IsSpecial and (C = '\')) then
        begin
          // End of authority — buffer contains host[:port] accumulated since last '@'
          if AtSignSeen and (BufferBuilder.Length = 0) then
          begin
            State := upsFailure;
          end
          else
          begin
            if AtSignSeen then
            begin
              URL.Username := UsernameBuilder.ToString;
              URL.Password := PasswordBuilder.ToString;
            end;
            // Rewind so host state re-reads the buffer content from the input stream.
            // The buffer was accumulated character by character; moving I back by
            // buffer.length positions it at the first character of the host.
            Dec(I, BufferBuilder.Length);
            BufferBuilder.Clear;
            State := upsHost;
          end;
        end
        else
        begin
          BufferBuilder.AppendChar(C);
          Inc(I);
        end;
      end;

      // §4.4.11 host state / §4.4.12 hostname state
      upsHost, upsHostname:
      begin
        if AHasStateOverride and (URL.Scheme = 'file') then
        begin
          // step 1: a file URL's host setter parses in the file host state
          State := upsFileHost;
        end
        else if (C = ':') and not InsideBrackets then
        begin
          // host-missing: a port needs a host, whatever the scheme
          if BufferBuilder.Length = 0 then
          begin
            State := upsFailure;
          end
          else if AHasStateOverride and (State = upsHostname) then
          begin
            // the hostname setter takes no port
            State := upsFailure;
          end
          else
          begin
            Buffer := BufferBuilder.ToString;
            if not ParseHost(Buffer, IsSpecial, AKeepNonASCIIDomain, Host) then
            begin
              State := upsFailure;
            end
            else
            begin
              URL.Host := Host;
              URL.HasNullHost := False;
              BufferBuilder.Clear;
              State := upsPort;
              Inc(I);
            end;
          end;
        end
        else if AtEOF or CharInSet(C, ['/', '?', '#']) or (IsSpecial and (C = '\')) then
        begin
          if IsSpecial and (BufferBuilder.Length = 0) then
          begin
            State := upsFailure;
          end
          else if AHasStateOverride and (BufferBuilder.Length = 0) and
                  (URLHasCredentials(URL) or (URL.Port <> URL_NULL_PORT)) then
          begin
            // step 3.2: a URL with credentials or a port keeps its host
            State := upsFailure;
          end
          else
          begin
            Buffer := BufferBuilder.ToString;
            if not ParseHost(Buffer, IsSpecial, AKeepNonASCIIDomain, Host) then
            begin
              State := upsFailure;
            end
            else
            begin
              URL.Host := Host;
              URL.HasNullHost := False;
              BufferBuilder.Clear;
              if AHasStateOverride then
                State := upsDone
              else
                State := upsPathStart;
              // Do not advance
            end;
          end;
        end
        else
        begin
          if C = '[' then InsideBrackets := True;
          if C = ']' then InsideBrackets := False;
          BufferBuilder.AppendChar(C);
          Inc(I);
        end;
      end;

      // §4.4.13 port state
      upsPort:
      begin
        if IsASCIIDigit(C) then
        begin
          BufferBuilder.AppendChar(C);
          Inc(I);
        end
        else if AtEOF or CharInSet(C, ['/', '?', '#']) or (IsSpecial and (C = '\')) or
                AHasStateOverride then
        begin
          if BufferBuilder.Length > 0 then
          begin
            PortNum := StrToIntDef(BufferBuilder.ToString, -1);
            if (PortNum < 0) or (PortNum > 65535) then
            begin
              State := upsFailure;
            end
            else
            begin
              BufferBuilder.Clear;
              // Set port (null if default for scheme)
              if PortNum = DefaultPortForScheme(URL.Scheme) then
                URL.Port := URL_NULL_PORT
              else
                URL.Port := PortNum;
              if AHasStateOverride then
                State := upsDone;
            end;
          end
          else if AHasStateOverride then
            // step 2.2: a state override with no digits is failure
            State := upsFailure;
          if State = upsPort then
            State := upsPathStart;
          // Do not advance
        end
        else
        begin
          State := upsFailure;
        end;
      end;

      // §4.4.14 file state
      upsFile:
      begin
        URL.Scheme := 'file';
        IsSpecial := True;
        URL.Host := '';
        URL.HasNullHost := False; // file has a host (empty string)

        if (C = '/') or (C = '\') then
        begin
          State := upsFileSlash;
          Inc(I);
        end
        else if AHasBase and (ABase.Scheme = 'file') then
        begin
          // Copy base
          URL.Host := ABase.Host;
          URL.HasNullHost := ABase.HasNullHost;
          URL.PathSegments := Copy(ABase.PathSegments);
          URL.Query := ABase.Query;
          URL.HasNullQuery := ABase.HasNullQuery;

          if C = '?' then
          begin
            URL.Query := '';
            URL.HasNullQuery := False;
            State := upsQuery;
            Inc(I);
          end
          else if C = '#' then
          begin
            URL.Fragment := '';
            URL.HasNullFragment := False;
            State := upsFragment;
            Inc(I);
          end
          else if not AtEOF then
          begin
            URL.Query := '';
            URL.HasNullQuery := True;
            // A relative reference that starts with a Windows drive letter
            // replaces the base's path; any other drops its last segment.
            if not StartsWithWindowsDriveLetter(Copy(Input, I, Length(Input))) then
              ShortenPath(URL.Scheme, URL.PathSegments)
            else
              SetLength(URL.PathSegments, 0);
            State := upsPath;
            // Do not advance
          end
          else
          begin
            State := upsDone;
          end;
        end
        else
        begin
          State := upsPath;
          // Do not advance
        end;
      end;

      // §4.4.15 file slash state
      upsFileSlash:
      begin
        if (C = '/') or (C = '\') then
        begin
          State := upsFileHost;
          Inc(I);
        end
        else
        begin
          if AHasBase and (ABase.Scheme = 'file') then
          begin
            // Copy base host
            URL.Host := ABase.Host;
            URL.HasNullHost := ABase.HasNullHost;
            // The base's drive letter is kept, unless the input names its
            // own.
            if not StartsWithWindowsDriveLetter(Copy(Input, I, Length(Input))) and
               (Length(ABase.PathSegments) > 0) and
               IsNormalizedWindowsDriveLetter(ABase.PathSegments[0]) then
              AppendPathSegment(URL.PathSegments, ABase.PathSegments[0]);
          end;
          State := upsPath;
          // Do not advance
        end;
      end;

      // §4.4.16 file host state
      upsFileHost:
      begin
        if AtEOF or CharInSet(C, ['/', '\', '?', '#']) then
        begin
          // end of host
          Buffer := BufferBuilder.ToString;
          if not AHasStateOverride and IsWindowsDriveLetter(Buffer) then
          begin
            // Buffer looks like a drive letter — treat as path
            State := upsPath;
            // Do not advance (keep buffer for path processing)
          end
          else if Buffer = '' then
          begin
            URL.Host := '';
            URL.HasNullHost := False; // empty string host, not null
            if AHasStateOverride then
              State := upsDone
            else
              State := upsPathStart;
            // Do not advance
          end
          else
          begin
            if not ParseHost(Buffer, IsSpecial, AKeepNonASCIIDomain, Host) then
            begin
              State := upsFailure;
            end
            else
            begin
              if Host = 'localhost' then Host := '';
              URL.Host := Host;
              URL.HasNullHost := False;
              BufferBuilder.Clear;
              if AHasStateOverride then
                State := upsDone
              else
                State := upsPathStart;
              // Do not advance
            end;
          end;
        end
        else
        begin
          BufferBuilder.AppendChar(C);
          Inc(I);
        end;
      end;

      // §4.4.17 path start state
      upsPathStart:
      begin
        if IsSpecial then
        begin
          // Special URLs: '/' or '\' → path state, otherwise path state
          if C = '\' then
            Inc(I)  // ignore backslash for special
          else if C <> '/' then
          begin
            // Don't advance — path state handles adding slash
          end;
          State := upsPath;
          if C = '/' then Inc(I);
        end
        else if not AHasStateOverride and (C = '?') then
        begin
          URL.Query := '';
          URL.HasNullQuery := False;
          State := upsQuery;
          Inc(I);
        end
        else if not AHasStateOverride and (C = '#') then
        begin
          URL.Fragment := '';
          URL.HasNullFragment := False;
          State := upsFragment;
          Inc(I);
        end
        else if not AtEOF then
        begin
          State := upsPath;
          if C <> '/' then
          begin
            // Do not advance
          end
          else
            Inc(I);
        end
        else
        begin
          // step 5: a pathname setter's empty value on a URL with no host
          // leaves one empty segment
          if AHasStateOverride and URL.HasNullHost then
            AppendPathSegment(URL.PathSegments, '');
          State := upsDone;
        end;
      end;

      // §4.4.18 path state
      upsPath:
      begin
        if AtEOF or (C = '/') or (IsSpecial and (C = '\')) or
           (not AHasStateOverride and ((C = '?') or (C = '#'))) then
        begin
          // Process buffer as a path segment
          Segment := BufferBuilder.ToString;
          BufferBuilder.Clear;
          if IsDoubleDotPathSegment(Segment) then
          begin
            // Double dot: go up
            ShortenPath(URL.Scheme, URL.PathSegments);
            if (C <> '/') and not (IsSpecial and (C = '\')) then
              AppendPathSegment(URL.PathSegments, '');
          end
          else if IsSingleDotPathSegment(Segment) then
          begin
            // Single dot: stay (but add empty segment if at end)
            if (C <> '/') and not (IsSpecial and (C = '\')) then
              AppendPathSegment(URL.PathSegments, '');
          end
          else
          begin
            // Special case: file scheme with Windows drive letter
            if (URL.Scheme = 'file') and (Length(URL.PathSegments) = 0) and
               IsWindowsDriveLetter(Segment) then
              Segment := Segment[1] + ':'; // normalize | to :
            AppendPathSegment(URL.PathSegments, Segment);
          end;

          if C = '?' then
          begin
            URL.Query := '';
            URL.HasNullQuery := False;
            State := upsQuery;
            Inc(I);
          end
          else if C = '#' then
          begin
            URL.Fragment := '';
            URL.HasNullFragment := False;
            State := upsFragment;
            Inc(I);
          end
          else if AtEOF then
          begin
            State := upsDone;
          end
          else
          begin
            // '/' or special '\': continue in path state
            Inc(I);
          end;
        end
        else
        begin
          // Add the encoded code point directly to BufferBuilder
          K := CodePointSequenceLengthAt(Input, I);
          AppendUTF8PercentEncodedCodePoint(BufferBuilder, Input, I, K,
            InPathPercentEncodeSet);
          Inc(I, K);
        end;
      end;

      // §4.4.19 opaque path state
      upsOpaquePath:
      begin
        if C = '?' then
        begin
          URL.Query := '';
          URL.HasNullQuery := False;
          State := upsQuery;
          Inc(I);
        end
        else if C = '#' then
        begin
          URL.Fragment := '';
          URL.HasNullFragment := False;
          State := upsFragment;
          Inc(I);
        end
        else if C = ' ' then
        begin
          // A space before the query or fragment is percent-encoded, so the
          // serialization keeps it.
          if (Peek(1) = '?') or (Peek(1) = '#') then
            OpaquePathBuilder.Append('%20')
          else
            OpaquePathBuilder.AppendChar(' ');
          Inc(I);
        end
        else if AtEOF then
        begin
          State := upsDone;
        end
        else
        begin
          K := CodePointSequenceLengthAt(Input, I);
          AppendUTF8PercentEncodedCodePoint(OpaquePathBuilder, Input, I, K,
            InC0PercentEncodeSet);
          Inc(I, K);
        end;
      end;

      // §4.4.20 query state
      upsQuery:
      begin
        if (C = '#') and not AHasStateOverride then
        begin
          URL.Query := URL.Query + BufferBuilder.ToString;
          BufferBuilder.Clear;
          URL.Fragment := '';
          URL.HasNullFragment := False;
          State := upsFragment;
          Inc(I);
        end
        else if AtEOF then
        begin
          URL.Query := URL.Query + BufferBuilder.ToString;
          BufferBuilder.Clear;
          State := upsDone;
        end
        else
        begin
          K := CodePointSequenceLengthAt(Input, I);
          if IsSpecial then
            AppendUTF8PercentEncodedCodePoint(BufferBuilder, Input, I, K,
              InSpecialQueryPercentEncodeSet)
          else
            AppendUTF8PercentEncodedCodePoint(BufferBuilder, Input, I, K,
              InQueryPercentEncodeSet);
          Inc(I, K);
        end;
      end;

      // §4.4.21 fragment state
      upsFragment:
      begin
        if AtEOF then
        begin
          URL.Fragment := URL.Fragment + BufferBuilder.ToString;
          BufferBuilder.Clear;
          State := upsDone;
        end
        else
        begin
          K := CodePointSequenceLengthAt(Input, I);
          AppendUTF8PercentEncodedCodePoint(BufferBuilder, Input, I, K,
            InFragmentPercentEncodeSet);
          Inc(I, K);
        end;
      end;

      upsFailure:
      begin
        URL.IsValid := False;
        Exit(URL);
      end;

      upsDone:
        Break;
    end; // case

    // Safety: if we're past the end and not done, go to done
    if (I > Len + 1) then
      State := upsDone;
  end; // while

  // Handle remaining buffer in opaque-path/query/fragment states
  if OpaquePathActive then
    URL.OpaquePath := OpaquePathBuilder.ToString;
  if BufferBuilder.Length > 0 then
  begin
    case State of
      upsQuery:
        URL.Query := URL.Query + BufferBuilder.ToString;
      upsFragment:
        URL.Fragment := URL.Fragment + BufferBuilder.ToString;
    end;
  end;

  // For special schemes, ensure path is non-empty (add '' segment = '/')
  if IsSpecial and (Length(URL.PathSegments) = 0) then
    AppendPathSegment(URL.PathSegments, '');

  URL.IsValid := True;
  Result := URL;
end;

// ---------------------------------------------------------------------------
// Public parsing functions
// ---------------------------------------------------------------------------

// WHATWG URL §4.4 basic URL parser — no base URL
function ParseURL(const AInput: string;
  const AKeepNonASCIIDomain: Boolean): TGocciaURLRecord;
var
  DummyBase: TGocciaURLRecord;
begin
  FillChar(DummyBase, SizeOf(DummyBase), 0);
  Result := ParseURLInternal(AInput, False, DummyBase, upsSchemeStart, False,
    AKeepNonASCIIDomain, DummyBase);
end;

// WHATWG URL §4.4 basic URL parser — with base URL
function ParseURLWithBase(const AInput: string;
  const ABase: TGocciaURLRecord;
  const AKeepNonASCIIDomain: Boolean): TGocciaURLRecord;
begin
  Result := ParseURLInternal(AInput, True, ABase, upsSchemeStart, False,
    AKeepNonASCIIDomain, ABase);
end;

// WHATWG URL §4.4 basic URL parser — with a URL given and a state override
function ParseURLWithStateOverride(const AInput: string;
  var AURL: TGocciaURLRecord;
  const AStateOverride: TGocciaURLStateOverride): Boolean;
const
  STATES: array[TGocciaURLStateOverride] of TURLParserState = (
    upsSchemeStart, upsHost, upsHostname, upsPort, upsPathStart, upsQuery,
    upsFragment);
var
  Parsed: TGocciaURLRecord;
begin
  Parsed := ParseURLInternal(AInput, False, AURL, STATES[AStateOverride], True,
    False, AURL);
  Result := Parsed.IsValid;
  AURL := Parsed;
  AURL.IsValid := True;
end;

end.
