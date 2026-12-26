unit Goccia.JSONParser;

{$I Goccia.inc}

interface

uses
  Math,
  SysUtils;

type
  EJSONParseError = class(Exception);

  TJSONParserCapability = (
    jpcAllowComments,
    jpcAllowTrailingCommas,
    jpcAllowSingleQuotedStrings,
    jpcAllowIdentifierKeys,
    jpcAllowHexNumbers,
    jpcAllowLeadingPlusSign,
    jpcAllowLeadingDecimalPoint,
    jpcAllowTrailingDecimalPoint,
    jpcAllowInfinityAndNaN,
    jpcAllowLineContinuationsInStrings,
    jpcAllowExtendedStringEscapes,
    jpcAllowAdditionalWhitespace
  );

  TJSONParserCapabilities = set of TJSONParserCapability;

const
  JSONParserStrictCapabilities: TJSONParserCapabilities = [];
  JSONParserJSON5Capabilities: TJSONParserCapabilities = [
    jpcAllowComments,
    jpcAllowTrailingCommas,
    jpcAllowSingleQuotedStrings,
    jpcAllowIdentifierKeys,
    jpcAllowHexNumbers,
    jpcAllowLeadingPlusSign,
    jpcAllowLeadingDecimalPoint,
    jpcAllowTrailingDecimalPoint,
    jpcAllowInfinityAndNaN,
    jpcAllowLineContinuationsInStrings,
    jpcAllowExtendedStringEscapes,
    jpcAllowAdditionalWhitespace
  ];

type
  TAbstractJSONParser = class abstract
  private
    FCapabilities: TJSONParserCapabilities;
    FDepth: Integer;
    FLength: Integer;
    FPosition: Integer;
    FText: string;
    FLastNumberText: string;

    class function HexDigitValue(const AChar: Char): Integer; static;
    class function IsASCIIDigit(const AChar: Char): Boolean; static;
    class function IsASCIIHexDigit(const AChar: Char): Boolean; static;
    class function IsASCIIIdentifierContinueByte(const AChar: Char): Boolean; static;
    class function IsASCIIIdentifierStartByte(const AChar: Char): Boolean; static;
    class function IsJSON5WhitespaceCodePoint(const ACodePoint: Cardinal): Boolean; static;
    class function IsIdentifierContinueText(const AText: string): Boolean; static;
    class function IsIdentifierStartText(const AText: string): Boolean; static;
    class function TryDecodeIdentifierCodePoint(const AText: string;
      out ACodePoint: Cardinal): Boolean; static;
    function ConsumeComment: Boolean;
    function ConsumeSequence(const ASequence: string): Boolean;
    function ConsumeWhitespace: Boolean;
    function MatchSequence(const ASequence: string): Boolean;
    function ParseHexEscape(const ADigits: Integer): string;
    function ParseIdentifierEscape(const AIsStart: Boolean): string;
    function ParseIdentifierName: string;
    function ParseObjectKey: string;
    function PeekCodePointSequence: string;
    function ReadCodePointSequence: string;
    function Supports(const ACapability: TJSONParserCapability): Boolean; {$IFDEF FPC}inline;{$ENDIF}
    function TryMatchAdditionalWhitespace(out AByteLength: Integer): Boolean;
    function TryMatchLineTerminator(out AByteLength: Integer): Boolean;
    function TryParseAdditionalLiteral(const AIsNegative: Boolean): Boolean;
    function TryParseHexNumber(const ASignText: string): Boolean;
    function TryParseStringContinuation: Boolean;

    procedure SkipWhitespace;

    function PeekChar: Char; {$IFDEF FPC}inline;{$ENDIF}
    function ReadChar: Char; {$IFDEF FPC}inline;{$ENDIF}
    function ExpectChar(const AExpected: Char): Boolean;
    function IsAtEnd: Boolean; {$IFDEF FPC}inline;{$ENDIF}
    procedure RaiseParseError(const AMessage: string);
  protected
    function ParseString(const AQuote: Char): string; overload;
    function ParseString: string; overload;
    function ParseUnicodeEscape: string; virtual;

    procedure DoParse(const AText: string);
    procedure DoParseArray;
    procedure DoParseNumber;
    procedure DoParseObject;
    procedure DoParseValue;

    procedure OnNull; virtual; abstract;
    procedure OnBoolean(const AValue: Boolean); virtual; abstract;
    procedure OnString(const AValue: string); virtual; abstract;
    procedure OnInteger(const AValue: Int64); virtual; abstract;
    procedure OnFloat(const AValue: Double); virtual; abstract;
    procedure OnBeginObject; virtual; abstract;
    procedure OnObjectKey(const AKey: string); virtual; abstract;
    procedure OnEndObject; virtual; abstract;
    procedure OnBeginArray; virtual; abstract;
    procedure OnEndArray; virtual; abstract;
    procedure OnValueStart; virtual;

    property CurrentPosition: Integer read FPosition;
    property SourceTextData: string read FText;
    { The decimal literal behind the most recent OnInteger or OnFloat, as
      written ('' for a literal such as Infinity or a hex number). }
    property LastNumberText: string read FLastNumberText;
  public
    constructor Create; overload; virtual;
    constructor Create(
      const ACapabilities: TJSONParserCapabilities); overload; virtual;
  end;

implementation

uses
  Goccia.NumericText,
  Goccia.StringBuffer,
  Goccia.TextEncoding,
  Goccia.TextSemantics;

const
  MAX_JSON_NESTING_DEPTH = 256;
  JSON5_NO_BREAK_SPACE = #$00A0;
  JSON5_OGHAM_SPACE_MARK = #$1680;
  JSON5_EN_QUAD = #$2000;
  JSON5_EM_QUAD = #$2001;
  JSON5_EN_SPACE = #$2002;
  JSON5_EM_SPACE = #$2003;
  JSON5_THREE_PER_EM_SPACE = #$2004;
  JSON5_FOUR_PER_EM_SPACE = #$2005;
  JSON5_SIX_PER_EM_SPACE = #$2006;
  JSON5_FIGURE_SPACE = #$2007;
  JSON5_PUNCTUATION_SPACE = #$2008;
  JSON5_THIN_SPACE = #$2009;
  JSON5_HAIR_SPACE = #$200A;
  JSON5_LINE_SEPARATOR = #$2028;
  JSON5_PARAGRAPH_SEPARATOR = #$2029;
  JSON5_NARROW_NO_BREAK_SPACE = #$202F;
  JSON5_MEDIUM_MATHEMATICAL_SPACE = #$205F;
  JSON5_IDEOGRAPHIC_SPACE = #$3000;
  JSON5_BYTE_ORDER_MARK = #$FEFF;
  JSON5_ZERO_WIDTH_NON_JOINER = #$200C;
  JSON5_ZERO_WIDTH_JOINER = #$200D;

constructor TAbstractJSONParser.Create;
begin
  Create(JSONParserStrictCapabilities);
end;

constructor TAbstractJSONParser.Create(
  const ACapabilities: TJSONParserCapabilities);
begin
  inherited Create;
  FCapabilities := ACapabilities;
end;

class function TAbstractJSONParser.HexDigitValue(const AChar: Char): Integer;
begin
  case AChar of
    '0'..'9':
      Result := Ord(AChar) - Ord('0');
    'a'..'f':
      Result := Ord(AChar) - Ord('a') + 10;
    'A'..'F':
      Result := Ord(AChar) - Ord('A') + 10;
  else
    Result := -1;
  end;
end;

class function TAbstractJSONParser.IsASCIIDigit(const AChar: Char): Boolean;
begin
  // FPC 3.2.2 lowers WideChar set membership through an ANSI conversion.
  Result := (AChar >= '0') and (AChar <= '9');
end;

class function TAbstractJSONParser.IsASCIIHexDigit(const AChar: Char): Boolean;
begin
  Result := HexDigitValue(AChar) >= 0;
end;

class function TAbstractJSONParser.IsASCIIIdentifierStartByte(
  const AChar: Char): Boolean;
begin
  Result := (AChar in ['a'..'z', 'A'..'Z']) or (AChar = '_') or
    (AChar = '$');
end;

class function TAbstractJSONParser.IsASCIIIdentifierContinueByte(
  const AChar: Char): Boolean;
begin
  Result := IsASCIIIdentifierStartByte(AChar) or IsASCIIDigit(AChar);
end;

class function TAbstractJSONParser.IsJSON5WhitespaceCodePoint(
  const ACodePoint: Cardinal): Boolean;
begin
  Result := IsECMAScriptWhitespaceCodePoint(ACodePoint);
end;

class function TAbstractJSONParser.TryDecodeIdentifierCodePoint(
  const AText: string; out ACodePoint: Cardinal): Boolean;
var
  ByteLength: Integer;
begin
  Result := TryReadCodePointAt(AText, 1, ACodePoint, ByteLength) and
    (ByteLength = Length(AText));
end;

class function TAbstractJSONParser.IsIdentifierStartText(
  const AText: string): Boolean;
var
  CodePoint: Cardinal;
begin
  if AText = '' then
    Exit(False);
  if not TryDecodeIdentifierCodePoint(AText, CodePoint) then
    Exit(False);
  if CodePoint <= $7F then
    Exit(IsASCIIIdentifierStartByte(Chr(CodePoint)));
  if (CodePoint = $200C) or (CodePoint = $200D) then
    Exit(False);
  Result := not IsJSON5WhitespaceCodePoint(CodePoint);
end;

class function TAbstractJSONParser.IsIdentifierContinueText(
  const AText: string): Boolean;
var
  CodePoint: Cardinal;
begin
  if AText = '' then
    Exit(False);
  if not TryDecodeIdentifierCodePoint(AText, CodePoint) then
    Exit(False);
  if CodePoint <= $7F then
    Exit(IsASCIIIdentifierContinueByte(Chr(CodePoint)));
  if (CodePoint = $200C) or (CodePoint = $200D) then
    Exit(True);
  Result := not IsJSON5WhitespaceCodePoint(CodePoint);
end;

function TAbstractJSONParser.Supports(
  const ACapability: TJSONParserCapability): Boolean;
begin
  Result := ACapability in FCapabilities;
end;

procedure TAbstractJSONParser.DoParse(const AText: string);
begin
  FText := AText;
  FPosition := 1;
  FLength := Length(FText);
  FDepth := 0;

  SkipWhitespace;
  if IsAtEnd then
    RaiseParseError('Empty JSON input');
  DoParseValue;
  SkipWhitespace;
  if not IsAtEnd then
    RaiseParseError('Unexpected character after JSON value');
end;

function TAbstractJSONParser.PeekCodePointSequence: string;
var
  SequenceLength: Integer;
begin
  Result := '';
  if IsAtEnd then
    Exit;

  SequenceLength := Goccia.TextSemantics.CodePointSequenceLengthAt(
    FText, FPosition);
  if (SequenceLength = 0) or (FPosition + SequenceLength - 1 > FLength) then
    Exit;

  Result := Copy(FText, FPosition, SequenceLength);
end;

function TAbstractJSONParser.ReadCodePointSequence: string;
begin
  Result := PeekCodePointSequence;
  if Result <> '' then
    Inc(FPosition, Length(Result));
end;

procedure TAbstractJSONParser.OnValueStart;
begin
  // No-op by default. Subclasses override to track value source positions.
end;

procedure TAbstractJSONParser.DoParseValue;
var
  Ch: Char;
begin
  SkipWhitespace;
  if IsAtEnd then
    RaiseParseError('Unexpected end of JSON input');

  OnValueStart;

  Ch := PeekChar;
  case Ch of
    '{':
      begin
        Inc(FDepth);
        if FDepth > MAX_JSON_NESTING_DEPTH then
        begin
          Dec(FDepth);
          RaiseParseError('JSON nesting exceeds the supported limit');
        end;
        try
          DoParseObject;
        finally
          Dec(FDepth);
        end;
      end;
    '[':
      begin
        Inc(FDepth);
        if FDepth > MAX_JSON_NESTING_DEPTH then
        begin
          Dec(FDepth);
          RaiseParseError('JSON nesting exceeds the supported limit');
        end;
        try
          DoParseArray;
        finally
          Dec(FDepth);
        end;
      end;
    '"':
      OnString(ParseString('"'));
    '''':
      if Supports(jpcAllowSingleQuotedStrings) then
        OnString(ParseString(''''))
      else
        RaiseParseError('Unexpected character: ' + Ch);
    't':
    begin
      if MatchSequence('true') then
      begin
        ConsumeSequence('true');
        OnBoolean(True);
      end
      else
        RaiseParseError('Invalid literal');
    end;
    'f':
    begin
      if MatchSequence('false') then
      begin
        ConsumeSequence('false');
        OnBoolean(False);
      end
      else
        RaiseParseError('Invalid literal');
    end;
    'n':
    begin
      if MatchSequence('null') then
      begin
        ConsumeSequence('null');
        OnNull;
      end
      else
        RaiseParseError('Invalid literal');
    end;
    '-', '+', '.', '0'..'9', 'I', 'N':
      DoParseNumber;
  else
    // Ch is one UTF-16 code unit: name the whole character it starts
    RaiseParseError('Unexpected character: ' +
      DescribeCharacterAt(FText, FPosition));
  end;
end;

procedure TAbstractJSONParser.DoParseObject;
var
  Key: string;
begin
  ReadChar;
  SkipWhitespace;
  OnBeginObject;

  if PeekChar = '}' then
  begin
    ReadChar;
    OnEndObject;
    Exit;
  end;

  while not IsAtEnd do
  begin
    Key := ParseObjectKey;
    OnObjectKey(Key);

    SkipWhitespace;
    if not ExpectChar(':') then
      RaiseParseError('Expected colon after object key');

    DoParseValue;
    SkipWhitespace;

    if PeekChar = '}' then
    begin
      ReadChar;
      OnEndObject;
      Exit;
    end;

    if not ExpectChar(',') then
      RaiseParseError('Expected comma between object properties');

    SkipWhitespace;
    if Supports(jpcAllowTrailingCommas) and (PeekChar = '}') then
    begin
      ReadChar;
      OnEndObject;
      Exit;
    end;
  end;

  RaiseParseError('Unterminated object');
end;

procedure TAbstractJSONParser.DoParseArray;
begin
  ReadChar;
  SkipWhitespace;
  OnBeginArray;

  if PeekChar = ']' then
  begin
    ReadChar;
    OnEndArray;
    Exit;
  end;

  while not IsAtEnd do
  begin
    DoParseValue;
    SkipWhitespace;

    if PeekChar = ']' then
    begin
      ReadChar;
      OnEndArray;
      Exit;
    end;

    if not ExpectChar(',') then
      RaiseParseError('Expected comma between array elements');

    SkipWhitespace;
    if Supports(jpcAllowTrailingCommas) and (PeekChar = ']') then
    begin
      ReadChar;
      OnEndArray;
      Exit;
    end;
  end;

  RaiseParseError('Unterminated array');
end;

function TAbstractJSONParser.TryParseAdditionalLiteral(
  const AIsNegative: Boolean): Boolean;
begin
  Result := False;

  if Supports(jpcAllowInfinityAndNaN) and MatchSequence('Infinity') then
  begin
    ConsumeSequence('Infinity');
    if AIsNegative then
      OnFloat(-Infinity)
    else
      OnFloat(Infinity);
    Exit(True);
  end;

  if Supports(jpcAllowInfinityAndNaN) and MatchSequence('NaN') then
  begin
    ConsumeSequence('NaN');
    OnFloat(NaN);
    Exit(True);
  end;
end;

function TAbstractJSONParser.TryParseHexNumber(const ASignText: string): Boolean;
var
  DigitCount: Integer;
  Digits: string;
  Value: Double;
begin
  Result := False;
  if not Supports(jpcAllowHexNumbers) then
    Exit;
  if not MatchSequence('0x') and not MatchSequence('0X') then
    Exit;

  ConsumeSequence(Copy(FText, FPosition, 2));
  if IsAtEnd or not IsASCIIHexDigit(PeekChar) then
    RaiseParseError('Invalid number format');

  Digits := '';
  DigitCount := 0;
  while not IsAtEnd and IsASCIIHexDigit(PeekChar) do
  begin
    Digits := Digits + ReadChar;
    Inc(DigitCount);
  end;

  if DigitCount = 0 then
    RaiseParseError('Invalid number format');

  Value := StringToNumber('0x' + Digits);
  if ASignText = '-' then
    Value := -Value;
  OnFloat(Value);
  Result := True;
end;

procedure TAbstractJSONParser.DoParseNumber;
var
  Code: Integer;
  DecimalPointSeen: Boolean;
  ExponentSeen: Boolean;
  FloatValue: Double;
  IntegerValue: Int64;
  NumStr: string;
  SignText: string;
begin
  NumStr := '';
  SignText := '';
  FLastNumberText := '';
  DecimalPointSeen := False;
  ExponentSeen := False;

  // Keep ASCII WideChar checks direct for the same reason as IsASCIIDigit.
  if (PeekChar = '-') or (PeekChar = '+') then
  begin
    SignText := ReadChar;
    if (SignText = '+') and not Supports(jpcAllowLeadingPlusSign) then
      RaiseParseError('Invalid number format');
  end;

  if TryParseAdditionalLiteral(SignText = '-') then
    Exit;

  if TryParseHexNumber(SignText) then
    Exit;

  NumStr := SignText;

  if not IsAtEnd and (PeekChar = '.') then
  begin
    if not Supports(jpcAllowLeadingDecimalPoint) then
      RaiseParseError('Invalid number format');
    DecimalPointSeen := True;
    NumStr := NumStr + '0' + ReadChar;
    if IsAtEnd or not IsASCIIDigit(PeekChar) then
      RaiseParseError('Invalid number format after decimal point');
    while not IsAtEnd and IsASCIIDigit(PeekChar) do
      NumStr := NumStr + ReadChar;
  end
  else if not IsAtEnd and (PeekChar = '0') then
  begin
    NumStr := NumStr + ReadChar;
    if not IsAtEnd and IsASCIIDigit(PeekChar) then
      RaiseParseError('Invalid number format');
  end
  else if not IsAtEnd and (PeekChar >= '1') and (PeekChar <= '9') then
  begin
    while not IsAtEnd and IsASCIIDigit(PeekChar) do
      NumStr := NumStr + ReadChar;
  end
  else
    RaiseParseError('Invalid number format');

  if not IsAtEnd and (PeekChar = '.') then
  begin
    DecimalPointSeen := True;
    NumStr := NumStr + ReadChar;
    if IsAtEnd or not IsASCIIDigit(PeekChar) then
    begin
      if not Supports(jpcAllowTrailingDecimalPoint) then
        RaiseParseError('Invalid number format after decimal point');
    end
    else
      while not IsAtEnd and IsASCIIDigit(PeekChar) do
        NumStr := NumStr + ReadChar;
  end;

  if not IsAtEnd and ((PeekChar = 'e') or (PeekChar = 'E')) then
  begin
    ExponentSeen := True;
    NumStr := NumStr + ReadChar;
    if not IsAtEnd and ((PeekChar = '+') or (PeekChar = '-')) then
      NumStr := NumStr + ReadChar;
    if IsAtEnd or not IsASCIIDigit(PeekChar) then
      RaiseParseError('Invalid number format in exponent');
    while not IsAtEnd and IsASCIIDigit(PeekChar) do
      NumStr := NumStr + ReadChar;
  end;

  FLastNumberText := NumStr;
  Val(NumStr, IntegerValue, Code);
  if (Code = 0) and not DecimalPointSeen and not ExponentSeen then
  begin
    if (IntegerValue = 0) and (Length(NumStr) > 0) and (NumStr[1] = '-') then
      OnFloat(-0.0)
    else
      OnInteger(IntegerValue);
    Exit;
  end;

  FloatValue := DecimalTextToNumber(NumStr);
  OnFloat(FloatValue);
end;

function TAbstractJSONParser.ParseObjectKey: string;
begin
  SkipWhitespace;

  case PeekChar of
    '"':
      Exit(ParseString('"'));
    '''':
      if Supports(jpcAllowSingleQuotedStrings) then
        Exit(ParseString(''''));
  end;

  if Supports(jpcAllowIdentifierKeys) then
    Exit(ParseIdentifierName);

  RaiseParseError('Expected string key in object');
end;

function TAbstractJSONParser.ParseIdentifierEscape(
  const AIsStart: Boolean): string;
begin
  if IsAtEnd or (PeekChar <> 'u') then
    RaiseParseError('Invalid escape character');
  ReadChar;
  Result := ParseUnicodeEscape;
  if AIsStart then
  begin
    if not IsIdentifierStartText(Result) then
      RaiseParseError('Invalid identifier escape');
  end
  else if not IsIdentifierContinueText(Result) then
    RaiseParseError('Invalid identifier escape');
end;

function TAbstractJSONParser.ParseIdentifierName: string;
var
  Text: string;
  Sequence: string;
begin
  Text := '';

  if IsAtEnd then
    RaiseParseError('Unexpected end of JSON input');

  if PeekChar = '\' then
  begin
    ReadChar;
    Text := ParseIdentifierEscape(True);
  end
  else if IsASCIIIdentifierStartByte(PeekChar) then
    Text := Text + ReadChar
  else
  begin
    Sequence := PeekCodePointSequence;
    if not IsIdentifierStartText(Sequence) then
      RaiseParseError('Expected string key in object');
    Text := Text + ReadCodePointSequence;
  end;

  while not IsAtEnd do
  begin
    if PeekChar = '\' then
    begin
      ReadChar;
      Text := Text + ParseIdentifierEscape(False);
    end
    else if IsASCIIIdentifierContinueByte(PeekChar) then
      Text := Text + ReadChar
    else
    begin
      Sequence := PeekCodePointSequence;
      if not IsIdentifierContinueText(Sequence) then
        Break;
      Text := Text + ReadCodePointSequence;
    end;
  end;

  Result := Text;
end;

function TAbstractJSONParser.ParseString: string;
begin
  Result := ParseString('"');
end;

function TAbstractJSONParser.TryParseStringContinuation: Boolean;
var
  ByteLength: Integer;
begin
  Result := False;
  if not Supports(jpcAllowLineContinuationsInStrings) then
    Exit;
  if not TryMatchLineTerminator(ByteLength) then
    Exit;
  Inc(FPosition, ByteLength);
  Result := True;
end;

function TAbstractJSONParser.ParseString(const AQuote: Char): string;
var
  Buffer: TStringBuffer;
  Ch: Char;
  StartPosition: Integer;
begin
  ExpectChar(AQuote);

  StartPosition := FPosition;
  while FPosition <= FLength do
  begin
    Ch := FText[FPosition];
    if Ch = AQuote then
    begin
      Result := Copy(FText, StartPosition, FPosition - StartPosition);
      Inc(FPosition);
      Exit;
    end;
    if (Ch = '\') or (Ord(Ch) < 32) then
      Break;
    Inc(FPosition);
  end;
  FPosition := StartPosition;

  Buffer := TStringBuffer.Create;

  while not IsAtEnd do
  begin
    Ch := ReadChar;
    if Ch = AQuote then
    begin
      Result := Buffer.ToString;
      Exit;
    end;

    if Ch = '\' then
    begin
      if IsAtEnd then
        RaiseParseError('Unexpected end in string escape');

      if TryParseStringContinuation then
        Continue;

      Ch := ReadChar;
      case Ch of
        '"':
          Buffer.AppendChar('"');
        '''':
          if Supports(jpcAllowExtendedStringEscapes) or (AQuote = '''') then
            Buffer.AppendChar('''')
          else
            RaiseParseError('Invalid escape character: \' + Ch);
        '\':
          Buffer.AppendChar('\');
        '/':
          Buffer.AppendChar('/');
        'b':
          Buffer.AppendChar(#8);
        'f':
          Buffer.AppendChar(#12);
        'n':
          Buffer.AppendChar(#10);
        'r':
          Buffer.AppendChar(#13);
        't':
          Buffer.AppendChar(#9);
        'u':
          Buffer.Append(ParseUnicodeEscape);
        'v':
          if Supports(jpcAllowExtendedStringEscapes) then
            Buffer.AppendChar(#11)
          else
            RaiseParseError('Invalid escape character: \' + Ch);
        'x':
          if Supports(jpcAllowExtendedStringEscapes) then
            Buffer.Append(ParseHexEscape(2))
          else
            RaiseParseError('Invalid escape character: \' + Ch);
        '0':
          begin
            if Supports(jpcAllowExtendedStringEscapes) then
            begin
              if not IsAtEnd and IsASCIIDigit(PeekChar) then
                RaiseParseError('Invalid escape character: \' + PeekChar);
              Buffer.AppendChar(#0);
            end
            else
              RaiseParseError('Invalid escape character: \' + Ch);
          end;
        '1'..'9':
          if Supports(jpcAllowExtendedStringEscapes) then
            RaiseParseError('Invalid escape character: \' + Ch)
          else
            RaiseParseError('Invalid escape character: \' + Ch);
      else
        if Supports(jpcAllowExtendedStringEscapes) then
          Buffer.AppendChar(Ch)
        else
          RaiseParseError('Invalid escape character: \' +
            DescribeCharacterAt(FText, FPosition - 1));
      end;
    end
    else if Ch in [#10, #13] then
      RaiseParseError('Unescaped control character in string')
    else if Ord(Ch) < 32 then
      RaiseParseError('Unescaped control character in string')
    else
      Buffer.AppendChar(Ch);
  end;

  RaiseParseError('Unterminated string');
end;

function TAbstractJSONParser.ParseHexEscape(const ADigits: Integer): string;
var
  CodePoint: Cardinal;
  I: Integer;
  Value: Integer;
begin
  CodePoint := 0;
  for I := 1 to ADigits do
  begin
    if IsAtEnd then
      RaiseParseError('Incomplete unicode escape sequence');
    Value := HexDigitValue(ReadChar);
    if Value < 0 then
      RaiseParseError('Invalid hex digit in unicode escape');
    CodePoint := (CodePoint shl 4) or Cardinal(Value);
  end;

  Result := Goccia.TextEncoding.CodePointToUTF16(CodePoint);
end;

function TAbstractJSONParser.ParseUnicodeEscape: string;
var
  Ch: Char;
  CodePoint, High, Low: Cardinal;
  HexStr: string;
  I: Integer;
  SavedPos: Integer;

begin
  HexStr := '';
  for I := 1 to 4 do
  begin
    if IsAtEnd then
      RaiseParseError('Incomplete unicode escape sequence');
    Ch := ReadChar;
    if not IsASCIIHexDigit(Ch) then
      RaiseParseError('Invalid hex digit in unicode escape: ' +
        DescribeCharacterAt(FText, FPosition - 1));
    HexStr := HexStr + Ch;
  end;

  CodePoint := StrToInt('$' + HexStr);

  if (CodePoint >= $D800) and (CodePoint <= $DBFF) then
  begin
    High := CodePoint;
    SavedPos := FPosition;
    if not IsAtEnd and (FPosition + 1 <= FLength) and
       (FText[FPosition] = '\') and (FText[FPosition + 1] = 'u') then
    begin
      Inc(FPosition, 2);
      HexStr := '';
      for I := 1 to 4 do
      begin
        if IsAtEnd then
        begin
          FPosition := SavedPos;
          Break;
        end;
        Ch := ReadChar;
        if not IsASCIIHexDigit(Ch) then
        begin
          FPosition := SavedPos;
          Break;
        end;
        HexStr := HexStr + Ch;
      end;
      if Length(HexStr) = 4 then
      begin
        Low := StrToInt('$' + HexStr);
        if (Low >= $DC00) and (Low <= $DFFF) then
          CodePoint := $10000 + ((High - $D800) shl 10) + (Low - $DC00)
        else
          FPosition := SavedPos;
      end;
    end;
  end;

  Result := Goccia.TextEncoding.CodePointToUTF16(CodePoint);
end;

function TAbstractJSONParser.MatchSequence(const ASequence: string): Boolean;
begin
  Result := (ASequence <> '') and (FPosition + Length(ASequence) - 1 <= FLength) and
    (Copy(FText, FPosition, Length(ASequence)) = ASequence);
end;

function TAbstractJSONParser.ConsumeSequence(const ASequence: string): Boolean;
begin
  Result := MatchSequence(ASequence);
  if Result then
    Inc(FPosition, Length(ASequence));
end;

function TAbstractJSONParser.TryMatchAdditionalWhitespace(
  out AByteLength: Integer): Boolean;
const
  JSON5_WHITESPACE_SEQUENCES: array[0..16] of string = (
    JSON5_NO_BREAK_SPACE,
    JSON5_OGHAM_SPACE_MARK,
    JSON5_EN_QUAD,
    JSON5_EM_QUAD,
    JSON5_EN_SPACE,
    JSON5_EM_SPACE,
    JSON5_THREE_PER_EM_SPACE,
    JSON5_FOUR_PER_EM_SPACE,
    JSON5_SIX_PER_EM_SPACE,
    JSON5_FIGURE_SPACE,
    JSON5_PUNCTUATION_SPACE,
    JSON5_THIN_SPACE,
    JSON5_HAIR_SPACE,
    JSON5_NARROW_NO_BREAK_SPACE,
    JSON5_MEDIUM_MATHEMATICAL_SPACE,
    JSON5_IDEOGRAPHIC_SPACE,
    JSON5_BYTE_ORDER_MARK
  );
var
  Sequence: string;
begin
  for Sequence in JSON5_WHITESPACE_SEQUENCES do
    if MatchSequence(Sequence) then
    begin
      AByteLength := Length(Sequence);
      Exit(True);
    end;
  AByteLength := 0;
  Result := False;
end;

function TAbstractJSONParser.TryMatchLineTerminator(
  out AByteLength: Integer): Boolean;
begin
  if MatchSequence(#13#10) then
  begin
    AByteLength := 2;
    Exit(True);
  end;

  if not IsAtEnd and (PeekChar in [#10, #13]) then
  begin
    AByteLength := 1;
    Exit(True);
  end;

  if MatchSequence(JSON5_LINE_SEPARATOR) then
  begin
    AByteLength := Length(JSON5_LINE_SEPARATOR);
    Exit(True);
  end;

  if MatchSequence(JSON5_PARAGRAPH_SEPARATOR) then
  begin
    AByteLength := Length(JSON5_PARAGRAPH_SEPARATOR);
    Exit(True);
  end;

  AByteLength := 0;
  Result := False;
end;

function TAbstractJSONParser.ConsumeWhitespace: Boolean;
var
  ByteLength: Integer;
begin
  Result := False;

  if not IsAtEnd and (PeekChar in [' ', #9, #10, #13]) then
  begin
    Inc(FPosition);
    Exit(True);
  end;

  if Supports(jpcAllowAdditionalWhitespace) and not IsAtEnd and
     (PeekChar in [#11, #12]) then
  begin
    Inc(FPosition);
    Exit(True);
  end;

  if Supports(jpcAllowAdditionalWhitespace) and
     TryMatchLineTerminator(ByteLength) then
  begin
    Inc(FPosition, ByteLength);
    Exit(True);
  end;

  if Supports(jpcAllowAdditionalWhitespace) and
     TryMatchAdditionalWhitespace(ByteLength) then
  begin
    Inc(FPosition, ByteLength);
    Exit(True);
  end;
end;

function TAbstractJSONParser.ConsumeComment: Boolean;
var
  ByteLength: Integer;
begin
  Result := False;
  if not Supports(jpcAllowComments) or IsAtEnd or (PeekChar <> '/') then
    Exit;

  if MatchSequence('//') then
  begin
    Inc(FPosition, 2);
    while not IsAtEnd do
    begin
      if TryMatchLineTerminator(ByteLength) then
      begin
        Inc(FPosition, ByteLength);
        Break;
      end;
      Inc(FPosition);
    end;
    Exit(True);
  end;

  if MatchSequence('/*') then
  begin
    Inc(FPosition, 2);
    while not IsAtEnd do
    begin
      if MatchSequence('*/') then
      begin
        Inc(FPosition, 2);
        Exit(True);
      end;
      Inc(FPosition);
    end;
    RaiseParseError('Unexpected end of JSON input');
  end;
end;

procedure TAbstractJSONParser.SkipWhitespace;
begin
  while not IsAtEnd do
  begin
    if ConsumeWhitespace then
      Continue;
    if ConsumeComment then
      Continue;
    Break;
  end;
end;

function TAbstractJSONParser.PeekChar: Char;
begin
  if FPosition > FLength then
    Result := #0
  else
    Result := FText[FPosition];
end;

function TAbstractJSONParser.ReadChar: Char;
begin
  Result := FText[FPosition];
  Inc(FPosition);
end;

function TAbstractJSONParser.ExpectChar(const AExpected: Char): Boolean;
begin
  SkipWhitespace;
  if IsAtEnd or (FText[FPosition] <> AExpected) then
    Exit(False);
  Inc(FPosition);
  Result := True;
end;

function TAbstractJSONParser.IsAtEnd: Boolean;
begin
  Result := FPosition > FLength;
end;

procedure TAbstractJSONParser.RaiseParseError(const AMessage: string);
begin
  raise EJSONParseError.Create(AMessage + ' at position ' + IntToStr(FPosition));
end;

end.
