unit Goccia.JSX.CharacterReferences;

{$I Goccia.inc}

interface

{ Decodes HTML character references in a JSX attribute string or JSX text:
  decimal (`&#65;`), lowercase-x hexadecimal (`&#x42;`), and the 253 named
  character references (HTML 4.01's 252 entities plus XML's `apos`, matching
  TypeScript and Babel). Any sequence that is not a valid reference — an
  unknown name, a missing semicolon, malformed digits, uppercase `&#X`, or a
  numeric code point above U+10FFFF — stays as written. }
function DecodeJSXCharacterReferences(const AText: string): string;

implementation

uses
  StringBuffer,
  TextSemantics,

  Goccia.NativeLimits;

type
  THTMLNamedCharacterReference = record
    Name: string;
    CodePoint: Word;
  end;

const
  NAMED_CHARACTER_REFERENCE_COUNT = 253;
  MIN_NAMED_REFERENCE_LENGTH = 2;
  MAX_NAMED_REFERENCE_LENGTH = 8;
  DECIMAL_BASE = 10;
  HEX_BASE = 16;
  HEX_ALPHA_OFFSET = 10;
  BMP_MAX_CODE_POINT = $FFFF;
  SUPPLEMENTARY_BASE = $10000;
  HIGH_SURROGATE_BASE = $D800;
  LOW_SURROGATE_BASE = $DC00;
  SURROGATE_SHIFT = 10;
  SURROGATE_LOW_MASK = $3FF;

  // Sorted by ASCII code-unit order for zero-allocation binary search.
  // 252 HTML 4.01 character entity references plus XML's apos (U+0027).
  HTML_NAMED_CHARACTER_REFERENCES:
    array[0..NAMED_CHARACTER_REFERENCE_COUNT - 1] of THTMLNamedCharacterReference = (
    (Name: 'AElig'; CodePoint: $00C6),
    (Name: 'Aacute'; CodePoint: $00C1),
    (Name: 'Acirc'; CodePoint: $00C2),
    (Name: 'Agrave'; CodePoint: $00C0),
    (Name: 'Alpha'; CodePoint: $0391),
    (Name: 'Aring'; CodePoint: $00C5),
    (Name: 'Atilde'; CodePoint: $00C3),
    (Name: 'Auml'; CodePoint: $00C4),
    (Name: 'Beta'; CodePoint: $0392),
    (Name: 'Ccedil'; CodePoint: $00C7),
    (Name: 'Chi'; CodePoint: $03A7),
    (Name: 'Dagger'; CodePoint: $2021),
    (Name: 'Delta'; CodePoint: $0394),
    (Name: 'ETH'; CodePoint: $00D0),
    (Name: 'Eacute'; CodePoint: $00C9),
    (Name: 'Ecirc'; CodePoint: $00CA),
    (Name: 'Egrave'; CodePoint: $00C8),
    (Name: 'Epsilon'; CodePoint: $0395),
    (Name: 'Eta'; CodePoint: $0397),
    (Name: 'Euml'; CodePoint: $00CB),
    (Name: 'Gamma'; CodePoint: $0393),
    (Name: 'Iacute'; CodePoint: $00CD),
    (Name: 'Icirc'; CodePoint: $00CE),
    (Name: 'Igrave'; CodePoint: $00CC),
    (Name: 'Iota'; CodePoint: $0399),
    (Name: 'Iuml'; CodePoint: $00CF),
    (Name: 'Kappa'; CodePoint: $039A),
    (Name: 'Lambda'; CodePoint: $039B),
    (Name: 'Mu'; CodePoint: $039C),
    (Name: 'Ntilde'; CodePoint: $00D1),
    (Name: 'Nu'; CodePoint: $039D),
    (Name: 'OElig'; CodePoint: $0152),
    (Name: 'Oacute'; CodePoint: $00D3),
    (Name: 'Ocirc'; CodePoint: $00D4),
    (Name: 'Ograve'; CodePoint: $00D2),
    (Name: 'Omega'; CodePoint: $03A9),
    (Name: 'Omicron'; CodePoint: $039F),
    (Name: 'Oslash'; CodePoint: $00D8),
    (Name: 'Otilde'; CodePoint: $00D5),
    (Name: 'Ouml'; CodePoint: $00D6),
    (Name: 'Phi'; CodePoint: $03A6),
    (Name: 'Pi'; CodePoint: $03A0),
    (Name: 'Prime'; CodePoint: $2033),
    (Name: 'Psi'; CodePoint: $03A8),
    (Name: 'Rho'; CodePoint: $03A1),
    (Name: 'Scaron'; CodePoint: $0160),
    (Name: 'Sigma'; CodePoint: $03A3),
    (Name: 'THORN'; CodePoint: $00DE),
    (Name: 'Tau'; CodePoint: $03A4),
    (Name: 'Theta'; CodePoint: $0398),
    (Name: 'Uacute'; CodePoint: $00DA),
    (Name: 'Ucirc'; CodePoint: $00DB),
    (Name: 'Ugrave'; CodePoint: $00D9),
    (Name: 'Upsilon'; CodePoint: $03A5),
    (Name: 'Uuml'; CodePoint: $00DC),
    (Name: 'Xi'; CodePoint: $039E),
    (Name: 'Yacute'; CodePoint: $00DD),
    (Name: 'Yuml'; CodePoint: $0178),
    (Name: 'Zeta'; CodePoint: $0396),
    (Name: 'aacute'; CodePoint: $00E1),
    (Name: 'acirc'; CodePoint: $00E2),
    (Name: 'acute'; CodePoint: $00B4),
    (Name: 'aelig'; CodePoint: $00E6),
    (Name: 'agrave'; CodePoint: $00E0),
    (Name: 'alefsym'; CodePoint: $2135),
    (Name: 'alpha'; CodePoint: $03B1),
    (Name: 'amp'; CodePoint: $0026),
    (Name: 'and'; CodePoint: $2227),
    (Name: 'ang'; CodePoint: $2220),
    (Name: 'apos'; CodePoint: $0027),
    (Name: 'aring'; CodePoint: $00E5),
    (Name: 'asymp'; CodePoint: $2248),
    (Name: 'atilde'; CodePoint: $00E3),
    (Name: 'auml'; CodePoint: $00E4),
    (Name: 'bdquo'; CodePoint: $201E),
    (Name: 'beta'; CodePoint: $03B2),
    (Name: 'brvbar'; CodePoint: $00A6),
    (Name: 'bull'; CodePoint: $2022),
    (Name: 'cap'; CodePoint: $2229),
    (Name: 'ccedil'; CodePoint: $00E7),
    (Name: 'cedil'; CodePoint: $00B8),
    (Name: 'cent'; CodePoint: $00A2),
    (Name: 'chi'; CodePoint: $03C7),
    (Name: 'circ'; CodePoint: $02C6),
    (Name: 'clubs'; CodePoint: $2663),
    (Name: 'cong'; CodePoint: $2245),
    (Name: 'copy'; CodePoint: $00A9),
    (Name: 'crarr'; CodePoint: $21B5),
    (Name: 'cup'; CodePoint: $222A),
    (Name: 'curren'; CodePoint: $00A4),
    (Name: 'dArr'; CodePoint: $21D3),
    (Name: 'dagger'; CodePoint: $2020),
    (Name: 'darr'; CodePoint: $2193),
    (Name: 'deg'; CodePoint: $00B0),
    (Name: 'delta'; CodePoint: $03B4),
    (Name: 'diams'; CodePoint: $2666),
    (Name: 'divide'; CodePoint: $00F7),
    (Name: 'eacute'; CodePoint: $00E9),
    (Name: 'ecirc'; CodePoint: $00EA),
    (Name: 'egrave'; CodePoint: $00E8),
    (Name: 'empty'; CodePoint: $2205),
    (Name: 'emsp'; CodePoint: $2003),
    (Name: 'ensp'; CodePoint: $2002),
    (Name: 'epsilon'; CodePoint: $03B5),
    (Name: 'equiv'; CodePoint: $2261),
    (Name: 'eta'; CodePoint: $03B7),
    (Name: 'eth'; CodePoint: $00F0),
    (Name: 'euml'; CodePoint: $00EB),
    (Name: 'euro'; CodePoint: $20AC),
    (Name: 'exist'; CodePoint: $2203),
    (Name: 'fnof'; CodePoint: $0192),
    (Name: 'forall'; CodePoint: $2200),
    (Name: 'frac12'; CodePoint: $00BD),
    (Name: 'frac14'; CodePoint: $00BC),
    (Name: 'frac34'; CodePoint: $00BE),
    (Name: 'frasl'; CodePoint: $2044),
    (Name: 'gamma'; CodePoint: $03B3),
    (Name: 'ge'; CodePoint: $2265),
    (Name: 'gt'; CodePoint: $003E),
    (Name: 'hArr'; CodePoint: $21D4),
    (Name: 'harr'; CodePoint: $2194),
    (Name: 'hearts'; CodePoint: $2665),
    (Name: 'hellip'; CodePoint: $2026),
    (Name: 'iacute'; CodePoint: $00ED),
    (Name: 'icirc'; CodePoint: $00EE),
    (Name: 'iexcl'; CodePoint: $00A1),
    (Name: 'igrave'; CodePoint: $00EC),
    (Name: 'image'; CodePoint: $2111),
    (Name: 'infin'; CodePoint: $221E),
    (Name: 'int'; CodePoint: $222B),
    (Name: 'iota'; CodePoint: $03B9),
    (Name: 'iquest'; CodePoint: $00BF),
    (Name: 'isin'; CodePoint: $2208),
    (Name: 'iuml'; CodePoint: $00EF),
    (Name: 'kappa'; CodePoint: $03BA),
    (Name: 'lArr'; CodePoint: $21D0),
    (Name: 'lambda'; CodePoint: $03BB),
    (Name: 'lang'; CodePoint: $2329),
    (Name: 'laquo'; CodePoint: $00AB),
    (Name: 'larr'; CodePoint: $2190),
    (Name: 'lceil'; CodePoint: $2308),
    (Name: 'ldquo'; CodePoint: $201C),
    (Name: 'le'; CodePoint: $2264),
    (Name: 'lfloor'; CodePoint: $230A),
    (Name: 'lowast'; CodePoint: $2217),
    (Name: 'loz'; CodePoint: $25CA),
    (Name: 'lrm'; CodePoint: $200E),
    (Name: 'lsaquo'; CodePoint: $2039),
    (Name: 'lsquo'; CodePoint: $2018),
    (Name: 'lt'; CodePoint: $003C),
    (Name: 'macr'; CodePoint: $00AF),
    (Name: 'mdash'; CodePoint: $2014),
    (Name: 'micro'; CodePoint: $00B5),
    (Name: 'middot'; CodePoint: $00B7),
    (Name: 'minus'; CodePoint: $2212),
    (Name: 'mu'; CodePoint: $03BC),
    (Name: 'nabla'; CodePoint: $2207),
    (Name: 'nbsp'; CodePoint: $00A0),
    (Name: 'ndash'; CodePoint: $2013),
    (Name: 'ne'; CodePoint: $2260),
    (Name: 'ni'; CodePoint: $220B),
    (Name: 'not'; CodePoint: $00AC),
    (Name: 'notin'; CodePoint: $2209),
    (Name: 'nsub'; CodePoint: $2284),
    (Name: 'ntilde'; CodePoint: $00F1),
    (Name: 'nu'; CodePoint: $03BD),
    (Name: 'oacute'; CodePoint: $00F3),
    (Name: 'ocirc'; CodePoint: $00F4),
    (Name: 'oelig'; CodePoint: $0153),
    (Name: 'ograve'; CodePoint: $00F2),
    (Name: 'oline'; CodePoint: $203E),
    (Name: 'omega'; CodePoint: $03C9),
    (Name: 'omicron'; CodePoint: $03BF),
    (Name: 'oplus'; CodePoint: $2295),
    (Name: 'or'; CodePoint: $2228),
    (Name: 'ordf'; CodePoint: $00AA),
    (Name: 'ordm'; CodePoint: $00BA),
    (Name: 'oslash'; CodePoint: $00F8),
    (Name: 'otilde'; CodePoint: $00F5),
    (Name: 'otimes'; CodePoint: $2297),
    (Name: 'ouml'; CodePoint: $00F6),
    (Name: 'para'; CodePoint: $00B6),
    (Name: 'part'; CodePoint: $2202),
    (Name: 'permil'; CodePoint: $2030),
    (Name: 'perp'; CodePoint: $22A5),
    (Name: 'phi'; CodePoint: $03C6),
    (Name: 'pi'; CodePoint: $03C0),
    (Name: 'piv'; CodePoint: $03D6),
    (Name: 'plusmn'; CodePoint: $00B1),
    (Name: 'pound'; CodePoint: $00A3),
    (Name: 'prime'; CodePoint: $2032),
    (Name: 'prod'; CodePoint: $220F),
    (Name: 'prop'; CodePoint: $221D),
    (Name: 'psi'; CodePoint: $03C8),
    (Name: 'quot'; CodePoint: $0022),
    (Name: 'rArr'; CodePoint: $21D2),
    (Name: 'radic'; CodePoint: $221A),
    (Name: 'rang'; CodePoint: $232A),
    (Name: 'raquo'; CodePoint: $00BB),
    (Name: 'rarr'; CodePoint: $2192),
    (Name: 'rceil'; CodePoint: $2309),
    (Name: 'rdquo'; CodePoint: $201D),
    (Name: 'real'; CodePoint: $211C),
    (Name: 'reg'; CodePoint: $00AE),
    (Name: 'rfloor'; CodePoint: $230B),
    (Name: 'rho'; CodePoint: $03C1),
    (Name: 'rlm'; CodePoint: $200F),
    (Name: 'rsaquo'; CodePoint: $203A),
    (Name: 'rsquo'; CodePoint: $2019),
    (Name: 'sbquo'; CodePoint: $201A),
    (Name: 'scaron'; CodePoint: $0161),
    (Name: 'sdot'; CodePoint: $22C5),
    (Name: 'sect'; CodePoint: $00A7),
    (Name: 'shy'; CodePoint: $00AD),
    (Name: 'sigma'; CodePoint: $03C3),
    (Name: 'sigmaf'; CodePoint: $03C2),
    (Name: 'sim'; CodePoint: $223C),
    (Name: 'spades'; CodePoint: $2660),
    (Name: 'sub'; CodePoint: $2282),
    (Name: 'sube'; CodePoint: $2286),
    (Name: 'sum'; CodePoint: $2211),
    (Name: 'sup'; CodePoint: $2283),
    (Name: 'sup1'; CodePoint: $00B9),
    (Name: 'sup2'; CodePoint: $00B2),
    (Name: 'sup3'; CodePoint: $00B3),
    (Name: 'supe'; CodePoint: $2287),
    (Name: 'szlig'; CodePoint: $00DF),
    (Name: 'tau'; CodePoint: $03C4),
    (Name: 'there4'; CodePoint: $2234),
    (Name: 'theta'; CodePoint: $03B8),
    (Name: 'thetasym'; CodePoint: $03D1),
    (Name: 'thinsp'; CodePoint: $2009),
    (Name: 'thorn'; CodePoint: $00FE),
    (Name: 'tilde'; CodePoint: $02DC),
    (Name: 'times'; CodePoint: $00D7),
    (Name: 'trade'; CodePoint: $2122),
    (Name: 'uArr'; CodePoint: $21D1),
    (Name: 'uacute'; CodePoint: $00FA),
    (Name: 'uarr'; CodePoint: $2191),
    (Name: 'ucirc'; CodePoint: $00FB),
    (Name: 'ugrave'; CodePoint: $00F9),
    (Name: 'uml'; CodePoint: $00A8),
    (Name: 'upsih'; CodePoint: $03D2),
    (Name: 'upsilon'; CodePoint: $03C5),
    (Name: 'uuml'; CodePoint: $00FC),
    (Name: 'weierp'; CodePoint: $2118),
    (Name: 'xi'; CodePoint: $03BE),
    (Name: 'yacute'; CodePoint: $00FD),
    (Name: 'yen'; CodePoint: $00A5),
    (Name: 'yuml'; CodePoint: $00FF),
    (Name: 'zeta'; CodePoint: $03B6),
    (Name: 'zwj'; CodePoint: $200D),
    (Name: 'zwnj'; CodePoint: $200C)
  );

procedure CountStep(var ASteps: Integer); {$IFDEF FPC}inline;{$ENDIF}
begin
  Dec(ASteps);
  if ASteps <= 0 then
    CheckCompileLimits(ASteps);
end;

procedure AppendCodePoint(var ABuffer: TStringBuffer;
  const ACodePoint: Cardinal);
var
  Supplementary: Cardinal;
begin
  if ACodePoint <= BMP_MAX_CODE_POINT then
    ABuffer.AppendChar(Char(ACodePoint))
  else
  begin
    Supplementary := ACodePoint - SUPPLEMENTARY_BASE;
    ABuffer.AppendChar(Char(HIGH_SURROGATE_BASE + (Supplementary shr SURROGATE_SHIFT)));
    ABuffer.AppendChar(Char(LOW_SURROGATE_BASE + (Supplementary and SURROGATE_LOW_MASK)));
  end;
end;

procedure AppendRange(var ABuffer: TStringBuffer; const AText: string;
  const AStart, AEndExclusive: Integer);
var
  I: Integer;
begin
  for I := AStart to AEndExclusive - 1 do
    ABuffer.AppendChar(AText[I]);
end;

function CompareNamedReference(const AText: string;
  const AStart, ALength: Integer; const AEntryName: string): Integer;
var
  I, SharedLength, EntryLength: Integer;
begin
  EntryLength := Length(AEntryName);
  if ALength < EntryLength then
    SharedLength := ALength
  else
    SharedLength := EntryLength;
  for I := 0 to SharedLength - 1 do
  begin
    Result := Ord(AText[AStart + I]) - Ord(AEntryName[I + 1]);
    if Result <> 0 then
      Exit;
  end;
  Result := ALength - EntryLength;
end;

function TryLookupNamedReference(const AText: string;
  const AStart, ALength: Integer; out ACodePoint: Cardinal): Boolean;
var
  LowIndex, HighIndex, MidIndex, Comparison: Integer;
begin
  Result := False;
  ACodePoint := 0;
  if (ALength < MIN_NAMED_REFERENCE_LENGTH) or
     (ALength > MAX_NAMED_REFERENCE_LENGTH) then
    Exit;

  LowIndex := 0;
  HighIndex := NAMED_CHARACTER_REFERENCE_COUNT - 1;
  while LowIndex <= HighIndex do
  begin
    MidIndex := LowIndex + ((HighIndex - LowIndex) shr 1);
    Comparison := CompareNamedReference(AText, AStart, ALength,
      HTML_NAMED_CHARACTER_REFERENCES[MidIndex].Name);
    if Comparison = 0 then
    begin
      ACodePoint := HTML_NAMED_CHARACTER_REFERENCES[MidIndex].CodePoint;
      Exit(True);
    end;
    if Comparison < 0 then
      HighIndex := MidIndex - 1
    else
      LowIndex := MidIndex + 1;
  end;
end;

function TryDecodeReferenceAt(const AText: string;
  const AStart, ATextLength: Integer; var ASteps: Integer;
  out ACodePoint: Cardinal; out ANextIndex: Integer): Boolean;
var
  Scan, DigitCount, NameStart, NameLimit: Integer;
  Base, Digit, Value: Cardinal;
  IsHex, Overflowed: Boolean;
  C: Char;
begin
  Result := False;
  ACodePoint := 0;
  Scan := AStart + 1;
  if Scan > ATextLength then
  begin
    ANextIndex := Scan;
    Exit;
  end;

  if AText[Scan] = '#' then
  begin
    Inc(Scan);
    if Scan > ATextLength then
    begin
      ANextIndex := Scan;
      Exit;
    end;

    if AText[Scan] = 'x' then
    begin
      IsHex := True;
      Base := HEX_BASE;
      Inc(Scan);
    end
    else
    begin
      IsHex := False;
      Base := DECIMAL_BASE;
    end;

    DigitCount := 0;
    Value := 0;
    Overflowed := False;
    while Scan <= ATextLength do
    begin
      CountStep(ASteps);
      C := AText[Scan];
      if (C >= '0') and (C <= '9') then
        Digit := Ord(C) - Ord('0')
      else if IsHex and (C >= 'a') and (C <= 'f') then
        Digit := Ord(C) - Ord('a') + HEX_ALPHA_OFFSET
      else if IsHex and (C >= 'A') and (C <= 'F') then
        Digit := Ord(C) - Ord('A') + HEX_ALPHA_OFFSET
      else
        Break;

      Inc(DigitCount);
      if not Overflowed then
      begin
        if Value > (MAX_UNICODE_CODE_POINT - Digit) div Base then
          Overflowed := True
        else
          Value := Value * Base + Digit;
      end;
      Inc(Scan);
    end;

    if (DigitCount > 0) and (not Overflowed) and (Scan <= ATextLength) and
       (AText[Scan] = ';') then
    begin
      ACodePoint := Value;
      ANextIndex := Scan + 1;
      Exit(True);
    end;

    ANextIndex := Scan;
    Exit;
  end;

  C := AText[Scan];
  if not (((C >= 'a') and (C <= 'z')) or
          ((C >= 'A') and (C <= 'Z'))) then
  begin
    ANextIndex := Scan;
    Exit;
  end;

  NameStart := Scan;
  NameLimit := NameStart + MAX_NAMED_REFERENCE_LENGTH;
  if NameLimit > ATextLength + 1 then
    NameLimit := ATextLength + 1;

  while Scan < NameLimit do
  begin
    C := AText[Scan];
    if ((C >= 'a') and (C <= 'z')) or
       ((C >= 'A') and (C <= 'Z')) or
       ((C >= '0') and (C <= '9')) then
      Inc(Scan)
    else
      Break;
  end;

  if (Scan <= ATextLength) and (AText[Scan] = ';') and
     TryLookupNamedReference(AText, NameStart, Scan - NameStart, ACodePoint) then
  begin
    ANextIndex := Scan + 1;
    Exit(True);
  end;

  ANextIndex := Scan;
end;

function DecodeJSXCharacterReferences(const AText: string): string;
var
  AmpIndex, ChunkStart, Index, NextIndex, Steps, TextLength: Integer;
  CodePoint: Cardinal;
  Buffer: TStringBuffer;
  DecodedAny: Boolean;
begin
  TextLength := Length(AText);
  AmpIndex := 0;
  for Index := 1 to TextLength do
    if AText[Index] = '&' then
    begin
      AmpIndex := Index;
      Break;
    end;
  if AmpIndex = 0 then
    Exit(AText);

  Steps := COMPILE_LIMIT_STEPS;
  DecodedAny := False;
  ChunkStart := 1;
  Index := AmpIndex;

  while Index <= TextLength do
  begin
    CountStep(Steps);
    if AText[Index] <> '&' then
    begin
      Inc(Index);
      Continue;
    end;

    if TryDecodeReferenceAt(AText, Index, TextLength, Steps, CodePoint,
         NextIndex) then
    begin
      if not DecodedAny then
      begin
        Buffer := TStringBuffer.Create(TextLength);
        DecodedAny := True;
      end;
      AppendRange(Buffer, AText, ChunkStart, Index);
      AppendCodePoint(Buffer, CodePoint);
      Index := NextIndex;
      ChunkStart := Index;
    end
    else
      Index := NextIndex;
  end;

  if not DecodedAny then
    Exit(AText);

  AppendRange(Buffer, AText, ChunkStart, TextLength + 1);
  Result := Buffer.ToString;
end;

end.
