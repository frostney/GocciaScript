unit Goccia.URL.IDNA;

{$I Goccia.inc}

// UTS #46 Unicode IDNA Compatibility Processing (revision 35, Unicode 17.0.0)
// for the URL parser's host parser. Its loops whose work grows with the
// square of a label's length poll the run's limits (CheckNativeWork), and a
// refusal raises ENativeWorkStopped through its callers.
// https://www.unicode.org/reports/tr46/tr46-35.html
// with the RFC 3492 Punycode encoding and the RFC 5892 Appendix A ContextJ
// and RFC 5893 §2 Bidi rules it refers to.

interface

// UTS #46 §4.2 ToASCII with the flags the WHATWG URL Standard's domain parser
// ToASCII passes when beStrict is false (§3.3): CheckHyphens false, CheckBidi
// true, CheckJoiners true, UseSTD3ASCIIRules false, Transitional_Processing
// false, VerifyDnsLength false and IgnoreInvalidPunycode false. ADomain is a
// scalar value string. Returns false when processing records an error.
function TryDomainToASCII(const ADomain: string; out AResult: string): Boolean;

// RFC 3492 §6.3 Punycode encoding of a label's code points: its basic
// (ASCII) code points, then the encoded deltas of the rest. False on
// overflow.
function TryPunycodeEncode(const AInput: array of Cardinal;
  out AResult: string): Boolean;
// RFC 3492 §6.2 Punycode decoding. False when AInput is not ASCII, when the
// part after its last '-' (all of it, without one) holds a character that is
// not a digit or ends inside a delta, on overflow, or when it decodes to a
// code point that is not a scalar value.
function TryPunycodeDecode(const AInput: string;
  out AResult: TArray<Cardinal>): Boolean;

implementation

uses
  SysUtils,

  Generated.IDNAData,
  Generated.UnicodeNormalizationData,

  Goccia.NativeLimits,
  Goccia.StringBuffer,
  Goccia.TextSemantics,
  Goccia.UnicodeNormalization;

type
  TCodePoints = TArray<Cardinal>;

  // UTS #46 §5 status under Nontransitional_Processing: deviation is valid.
  TIDNAStatus = (idnaValid, idnaIgnored, idnaMapped, idnaDisallowed);

const
  // RFC 3492 §5 parameter values for Punycode
  PUNYCODE_BASE = 36;
  PUNYCODE_TMIN = 1;
  PUNYCODE_TMAX = 26;
  PUNYCODE_SKEW = 38;
  PUNYCODE_DAMP = 700;
  PUNYCODE_INITIAL_BIAS = 72;
  PUNYCODE_INITIAL_N = $80;
  PUNYCODE_MAX = $7FFFFFFF;

  ACE_PREFIX = 'xn--';
  CANONICAL_COMBINING_CLASS_VIRAMA = 9;
  ZERO_WIDTH_NON_JOINER = $200C;
  ZERO_WIDTH_JOINER = $200D;

// ---------------------------------------------------------------------------
// Code points
// ---------------------------------------------------------------------------

function ToCodePoints(const AText: string): TCodePoints;
var
  I, Count, CodeUnits: Integer;
  CodePoint: Cardinal;
begin
  SetLength(Result, Length(AText));
  Count := 0;
  I := 1;
  while I <= Length(AText) do
  begin
    TryReadCodePointAtAllowSurrogates(AText, I, CodePoint, CodeUnits);
    Result[Count] := CodePoint;
    Inc(Count);
    Inc(I, CodeUnits);
  end;
  SetLength(Result, Count);
end;

procedure AppendCodePoint(var ABuffer: TStringBuffer;
  const ACodePoint: Cardinal);
begin
  if ACodePoint <= $FFFF then
    ABuffer.AppendChar(Char(ACodePoint))
  else
  begin
    ABuffer.AppendChar(Char($D800 + ((ACodePoint - $10000) shr 10)));
    ABuffer.AppendChar(Char($DC00 + ((ACodePoint - $10000) and $3FF)));
  end;
end;

function FromCodePoints(const ACodePoints: array of Cardinal): string;
var
  Buffer: TStringBuffer;
  I: Integer;
begin
  Buffer := TStringBuffer.Create(Length(ACodePoints) + 4);
  for I := 0 to High(ACodePoints) do
    AppendCodePoint(Buffer, ACodePoints[I]);
  Result := Buffer.ToString;
end;

// ---------------------------------------------------------------------------
// UTS #46 §5 IDNA Mapping Table and the validity criteria's properties
// (Generated.IDNAData)
// ---------------------------------------------------------------------------

// The index of the last entry of AStarts at or below ACodePoint; AStarts
// begins at 0, so there is one.
function FindRange(const ACodePoint: Cardinal;
  const AStarts: array of Cardinal): Integer;
var
  LowIndex, HighIndex, MiddleIndex: Integer;
begin
  LowIndex := 0;
  HighIndex := High(AStarts);
  while LowIndex < HighIndex do
  begin
    MiddleIndex := LowIndex + (HighIndex - LowIndex + 1) div 2;
    if AStarts[MiddleIndex] <= ACodePoint then
      LowIndex := MiddleIndex
    else
      HighIndex := MiddleIndex - 1;
  end;
  Result := LowIndex;
end;

// The status of ACodePoint and, when it is mapped, what it maps to.
function IDNAStatus(const ACodePoint: Cardinal;
  out AMapping: string): TIDNAStatus;
var
  Data, Payload, Offset, Count, I: Cardinal;
  Buffer: TStringBuffer;
begin
  AMapping := '';
  if ACodePoint > $10FFFF then
    Exit(idnaDisallowed);
  Data := IDNA_RANGE_DATA[FindRange(ACodePoint, IDNA_RANGE_STARTS)];
  Payload := Data and IDNA_PAYLOAD_MASK;
  case Data shr IDNA_KIND_SHIFT of
    IDNA_KIND_VALID:
      Result := idnaValid;
    IDNA_KIND_IGNORED:
      Result := idnaIgnored;
    IDNA_KIND_MAPPED_DELTA:
      begin
        Result := idnaMapped;
        Buffer := TStringBuffer.Create(2);
        AppendCodePoint(Buffer, Cardinal(Int64(ACodePoint) + Int64(Payload) -
          IDNA_DELTA_BIAS));
        AMapping := Buffer.ToString;
      end;
    IDNA_KIND_MAPPED_POOL:
      begin
        Result := idnaMapped;
        Offset := Payload shr IDNA_POOL_LENGTH_BITS;
        Count := Payload and ((1 shl IDNA_POOL_LENGTH_BITS) - 1);
        SetLength(AMapping, Count);
        for I := 0 to Count - 1 do
          AMapping[I + 1] := Char(IDNA_MAPPING_CODE_UNITS[Offset + I]);
      end;
  else
    Result := idnaDisallowed;
  end;
end;

// The properties of a code point whose status is valid (IDNA_BIDI_*,
// IDNA_JOINING_* and IDNA_MARK); meaningless for any other code point.
function IDNAProperties(const ACodePoint: Cardinal): Byte;
begin
  if ACodePoint > $10FFFF then
    Exit(0);
  Result := IDNA_PROPERTY_VALUES[FindRange(ACodePoint, IDNA_PROPERTY_STARTS)];
end;

function IsASCIILabel(const ALabel: array of Cardinal): Boolean;
var
  I: Integer;
begin
  for I := 0 to High(ALabel) do
    if ALabel[I] > $7F then
      Exit(False);
  Result := True;
end;

function StartsWithACEPrefix(const ALabel: array of Cardinal): Boolean;
begin
  // The mapping step has lowercased the prefix, as Punycode labels are
  // compared (UTS #46 §4 step 4).
  Result := (Length(ALabel) >= 4) and (ALabel[0] = Ord('x')) and
    (ALabel[1] = Ord('n')) and (ALabel[2] = Ord('-')) and (ALabel[3] = Ord('-'));
end;

// ---------------------------------------------------------------------------
// RFC 3492 Punycode
// ---------------------------------------------------------------------------

// RFC 3492 §6.1 bias adaptation
function Adapt(ADelta: Cardinal; const ANumPoints: Cardinal;
  const AFirstTime: Boolean): Cardinal;
var
  K: Cardinal;
begin
  if AFirstTime then
    ADelta := ADelta div PUNYCODE_DAMP
  else
    ADelta := ADelta div 2;
  ADelta := ADelta + ADelta div ANumPoints;
  K := 0;
  while ADelta > ((PUNYCODE_BASE - PUNYCODE_TMIN) * PUNYCODE_TMAX) div 2 do
  begin
    ADelta := ADelta div (PUNYCODE_BASE - PUNYCODE_TMIN);
    Inc(K, PUNYCODE_BASE);
  end;
  Result := K + (((PUNYCODE_BASE - PUNYCODE_TMIN) + 1) * ADelta) div
    (ADelta + PUNYCODE_SKEW);
end;

function Threshold(const AK, ABias: Cardinal): Cardinal;
begin
  if AK <= ABias then
    Result := PUNYCODE_TMIN
  else if AK >= ABias + PUNYCODE_TMAX then
    Result := PUNYCODE_TMAX
  else
    Result := AK - ABias;
end;

function EncodeDigit(const ADigit: Cardinal): Char;
begin
  // 0..25 are a..z and 26..35 are 0..9
  if ADigit < 26 then
    Result := Char(Ord('a') + ADigit)
  else
    Result := Char(Ord('0') + ADigit - 26);
end;

function DecodeDigit(const AChar: Char; out ADigit: Cardinal): Boolean;
begin
  Result := True;
  if (AChar >= 'a') and (AChar <= 'z') then
    ADigit := Ord(AChar) - Ord('a')
  else if (AChar >= 'A') and (AChar <= 'Z') then
    ADigit := Ord(AChar) - Ord('A')
  else if (AChar >= '0') and (AChar <= '9') then
    ADigit := Ord(AChar) - Ord('0') + 26
  else
    Result := False;
end;

// RFC 3492 §6.3 encoding procedure
function TryPunycodeEncode(const AInput: array of Cardinal;
  out AResult: string): Boolean;
var
  Buffer: TStringBuffer;
  N, Delta, Bias, H, B, M, Q, K, T: Cardinal;
  I: Integer;
begin
  AResult := '';
  Result := False;
  Buffer := TStringBuffer.Create(Length(AInput) * 2);
  N := PUNYCODE_INITIAL_N;
  Delta := 0;
  Bias := PUNYCODE_INITIAL_BIAS;
  B := 0;
  for I := 0 to High(AInput) do
    if AInput[I] < $80 then
    begin
      Buffer.AppendChar(Char(AInput[I]));
      Inc(B);
    end;
  H := B;
  if B > 0 then
    Buffer.AppendChar('-');
  while H < Cardinal(Length(AInput)) do
  begin
    // Each code point value takes a pass over the label.
    CheckNativeWork;
    M := PUNYCODE_MAX;
    for I := 0 to High(AInput) do
      if (AInput[I] >= N) and (AInput[I] < M) then
        M := AInput[I];
    if (M - N) > (PUNYCODE_MAX - Delta) div (H + 1) then
      Exit;
    Delta := Delta + (M - N) * (H + 1);
    N := M;
    for I := 0 to High(AInput) do
    begin
      if AInput[I] < N then
      begin
        if Delta = PUNYCODE_MAX then
          Exit;
        Inc(Delta);
      end;
      if AInput[I] = N then
      begin
        Q := Delta;
        K := PUNYCODE_BASE;
        while True do
        begin
          T := Threshold(K, Bias);
          if Q < T then
            Break;
          Buffer.AppendChar(EncodeDigit(T + (Q - T) mod (PUNYCODE_BASE - T)));
          Q := (Q - T) div (PUNYCODE_BASE - T);
          Inc(K, PUNYCODE_BASE);
        end;
        Buffer.AppendChar(EncodeDigit(Q));
        Bias := Adapt(Delta, H + 1, H = B);
        Delta := 0;
        Inc(H);
      end;
    end;
    Inc(Delta);
    Inc(N);
  end;
  AResult := Buffer.ToString;
  Result := True;
end;

// RFC 3492 §6.2 decoding procedure
function TryPunycodeDecode(const AInput: string;
  out AResult: TArray<Cardinal>): Boolean;
var
  N, I, Bias, OldI, W, K, T, Digit, OutCount: Cardinal;
  BasicEnd, Position, J: Integer;
begin
  Result := False;
  SetLength(AResult, 0);
  for J := 1 to Length(AInput) do
    if Ord(AInput[J]) >= $80 then
      Exit;
  // RFC 3492 §6.2: the last delimiter ends the basic code points only when
  // some precede it; a leading one is read as a digit, and is not one.
  BasicEnd := 0;
  for J := Length(AInput) downto 2 do
    if AInput[J] = '-' then
    begin
      BasicEnd := J;
      Break;
    end;
  SetLength(AResult, Length(AInput));
  OutCount := 0;
  for J := 1 to BasicEnd - 1 do
  begin
    AResult[OutCount] := Ord(AInput[J]);
    Inc(OutCount);
  end;
  N := PUNYCODE_INITIAL_N;
  I := 0;
  Bias := PUNYCODE_INITIAL_BIAS;
  if BasicEnd > 0 then
    Position := BasicEnd + 1
  else
    Position := 1;
  while Position <= Length(AInput) do
  begin
    OldI := I;
    W := 1;
    K := PUNYCODE_BASE;
    while True do
    begin
      if Position > Length(AInput) then
        Exit;
      if not DecodeDigit(AInput[Position], Digit) then
        Exit;
      Inc(Position);
      if Digit > (PUNYCODE_MAX - I) div W then
        Exit;
      I := I + Digit * W;
      T := Threshold(K, Bias);
      if Digit < T then
        Break;
      if W > PUNYCODE_MAX div (PUNYCODE_BASE - T) then
        Exit;
      W := W * (PUNYCODE_BASE - T);
      Inc(K, PUNYCODE_BASE);
    end;
    Bias := Adapt(I - OldI, OutCount + 1, OldI = 0);
    if I div (OutCount + 1) > PUNYCODE_MAX - N then
      Exit;
    N := N + I div (OutCount + 1);
    I := I mod (OutCount + 1);
    // A decoded code point is a scalar value past the basic ones.
    if (N > $10FFFF) or ((N >= $D800) and (N <= $DFFF)) then
      Exit;
    // Each insertion moves the code points after it.
    CheckNativeWork;
    for J := Integer(OutCount) downto Integer(I) + 1 do
      AResult[J] := AResult[J - 1];
    AResult[I] := N;
    Inc(OutCount);
    Inc(I);
  end;
  SetLength(AResult, OutCount);
  Result := True;
end;

// ---------------------------------------------------------------------------
// UTS #46 §4.1 validity criteria
// ---------------------------------------------------------------------------

function BidiClassOf(const ACodePoint: Cardinal): Byte;
begin
  Result := IDNAProperties(ACodePoint) and IDNA_BIDI_MASK;
end;

function JoiningTypeOf(const ACodePoint: Cardinal): Byte;
begin
  Result := IDNAProperties(ACodePoint) and IDNA_JOINING_MASK;
end;

// RFC 5892 Appendix A.1 and A.2: a ZERO WIDTH NON-JOINER follows a virama or
// sits between a left- or dual-joining and a right- or dual-joining code
// point, transparent ones skipped; a ZERO WIDTH JOINER follows a virama.
function SatisfiesContextJ(const ALabel: array of Cardinal): Boolean;
var
  I, J: Integer;
  JoinsBefore, JoinsAfter: Boolean;
  JoiningType: Byte;
begin
  for I := 0 to High(ALabel) do
  begin
    if (ALabel[I] <> ZERO_WIDTH_NON_JOINER) and
       (ALabel[I] <> ZERO_WIDTH_JOINER) then
      Continue;
    if (I > 0) and (UnicodeCanonicalCombiningClass(ALabel[I - 1]) =
       CANONICAL_COMBINING_CLASS_VIRAMA) then
      Continue;
    if ALabel[I] = ZERO_WIDTH_JOINER then
      Exit(False);
    // Each joiner may look across the whole label.
    CheckNativeWork;
    JoinsBefore := False;
    J := I - 1;
    while J >= 0 do
    begin
      JoiningType := JoiningTypeOf(ALabel[J]);
      if JoiningType = IDNA_JOINING_T then
      begin
        Dec(J);
        Continue;
      end;
      JoinsBefore := (JoiningType = IDNA_JOINING_L) or
        (JoiningType = IDNA_JOINING_D);
      Break;
    end;
    JoinsAfter := False;
    J := I + 1;
    while J <= High(ALabel) do
    begin
      JoiningType := JoiningTypeOf(ALabel[J]);
      if JoiningType = IDNA_JOINING_T then
      begin
        Inc(J);
        Continue;
      end;
      JoinsAfter := (JoiningType = IDNA_JOINING_R) or
        (JoiningType = IDNA_JOINING_D);
      Break;
    end;
    if not (JoinsBefore and JoinsAfter) then
      Exit(False);
  end;
  Result := True;
end;

function IsRTLCodePoint(const ACodePoint: Cardinal): Boolean;
var
  BidiClass: Byte;
begin
  BidiClass := BidiClassOf(ACodePoint);
  Result := (BidiClass = IDNA_BIDI_R) or (BidiClass = IDNA_BIDI_AL) or
    (BidiClass = IDNA_BIDI_AN);
end;

// RFC 5893 §2, the six conditions for a label of a Bidi domain name
function SatisfiesBidiRule(const ALabel: array of Cardinal): Boolean;
var
  I, Last: Integer;
  BidiClass: Byte;
  RTL, HasEN, HasAN: Boolean;
begin
  if Length(ALabel) = 0 then
    Exit(True);
  // 1. The first code point is L, R or AL.
  BidiClass := BidiClassOf(ALabel[0]);
  if BidiClass = IDNA_BIDI_L then
    RTL := False
  else if (BidiClass = IDNA_BIDI_R) or (BidiClass = IDNA_BIDI_AL) then
    RTL := True
  else
    Exit(False);
  HasEN := False;
  HasAN := False;
  for I := 0 to High(ALabel) do
  begin
    BidiClass := BidiClassOf(ALabel[I]);
    if RTL then
    begin
      // 2. An RTL label holds only R, AL, AN, EN, ES, CS, ET, ON, BN, NSM.
      if not (BidiClass in [IDNA_BIDI_R, IDNA_BIDI_AL, IDNA_BIDI_AN,
         IDNA_BIDI_EN, IDNA_BIDI_ES, IDNA_BIDI_CS, IDNA_BIDI_ET, IDNA_BIDI_ON,
         IDNA_BIDI_BN, IDNA_BIDI_NSM]) then
        Exit(False);
    end
    else if not (BidiClass in [IDNA_BIDI_L, IDNA_BIDI_EN, IDNA_BIDI_ES,
       IDNA_BIDI_CS, IDNA_BIDI_ET, IDNA_BIDI_ON, IDNA_BIDI_BN,
       IDNA_BIDI_NSM]) then
      // 5. An LTR label holds only L, EN, ES, CS, ET, ON, BN, NSM.
      Exit(False);
    if BidiClass = IDNA_BIDI_EN then
      HasEN := True;
    if BidiClass = IDNA_BIDI_AN then
      HasAN := True;
  end;
  // 3. and 6. The last code point other than NSM is R, AL, EN or AN in an
  // RTL label, and L or EN in an LTR one.
  Last := High(ALabel);
  while (Last >= 0) and (BidiClassOf(ALabel[Last]) = IDNA_BIDI_NSM) do
    Dec(Last);
  if Last < 0 then
    Exit(False);
  BidiClass := BidiClassOf(ALabel[Last]);
  if RTL then
  begin
    if not (BidiClass in [IDNA_BIDI_R, IDNA_BIDI_AL, IDNA_BIDI_EN,
       IDNA_BIDI_AN]) then
      Exit(False);
    // 4. An RTL label does not hold both EN and AN.
    if HasEN and HasAN then
      Exit(False);
  end
  else if not (BidiClass in [IDNA_BIDI_L, IDNA_BIDI_EN]) then
    Exit(False);
  Result := True;
end;

// UTS #46 §4.1 criteria 1 and 4-8 with CheckHyphens false and
// UseSTD3ASCIIRules false; criterion 9, CheckBidi, needs the whole domain
// and is applied by the caller. ACheckNFC is set for a label decoded from
// Punycode, the only kind that can fail criterion 1.
function IsValidLabel(const ALabel: TCodePoints;
  const ACheckNFC: Boolean): Boolean;
var
  I: Integer;
  Mapping, Text: string;
begin
  if Length(ALabel) = 0 then
    Exit(True);
  if ACheckNFC then
  begin
    Text := FromCodePoints(ALabel);
    if NormalizeUnicode(Text, unfNFC) <> Text then
      Exit(False);
  end;
  // 4. Without CheckHyphens, a label does not begin with "xn--".
  if StartsWithACEPrefix(ALabel) then
    Exit(False);
  // 6. A label does not begin with a combining mark.
  if IDNAStatus(ALabel[0], Mapping) = idnaValid then
    if (IDNAProperties(ALabel[0]) and IDNA_MARK) <> 0 then
      Exit(False);
  for I := 0 to High(ALabel) do
  begin
    // 5. A label holds no U+002E FULL STOP.
    if ALabel[I] = Ord('.') then
      Exit(False);
    // 7. Each code point is valid or deviation.
    if IDNAStatus(ALabel[I], Mapping) <> idnaValid then
      Exit(False);
  end;
  // 8. CheckJoiners
  Result := SatisfiesContextJ(ALabel);
end;

// ---------------------------------------------------------------------------
// UTS #46 §4 processing and §4.2 ToASCII
// ---------------------------------------------------------------------------

function TryDomainToASCII(const ADomain: string; out AResult: string): Boolean;
var
  Mapped: TStringBuffer;
  Input, Domain: TCodePoints;
  Labels: array of TCodePoints;
  Decoded: TCodePoints;
  I, Start, Count: Integer;
  Mapping, Encoded: string;
  BidiDomain: Boolean;
  Output: TStringBuffer;
begin
  AResult := '';
  Result := False;

  // Step 1, Map: ignored code points are removed, mapped ones replaced and
  // disallowed ones kept, for the validity criteria to refuse.
  Input := ToCodePoints(ADomain);
  Mapped := TStringBuffer.Create(Length(ADomain) + 4);
  for I := 0 to High(Input) do
    case IDNAStatus(Input[I], Mapping) of
      idnaIgnored:
        ;
      idnaMapped:
        Mapped.Append(Mapping);
    else
      AppendCodePoint(Mapped, Input[I]);
    end;

  // Step 2, Normalize to NFC; step 3, Break into labels at U+002E.
  Domain := ToCodePoints(NormalizeUnicode(Mapped.ToString, unfNFC));
  Count := 1;
  for I := 0 to High(Domain) do
    if Domain[I] = Ord('.') then
      Inc(Count);
  SetLength(Labels, Count);
  Count := 0;
  Start := 0;
  for I := 0 to Length(Domain) do
    if (I = Length(Domain)) or (Domain[I] = Ord('.')) then
    begin
      Labels[Count] := Copy(Domain, Start, I - Start);
      Inc(Count);
      Start := I + 1;
    end;

  // Step 4, Convert/Validate each label.
  for I := 0 to High(Labels) do
  begin
    if StartsWithACEPrefix(Labels[I]) then
    begin
      if not IsASCIILabel(Labels[I]) then
        Exit;
      if not TryPunycodeDecode(
         FromCodePoints(Copy(Labels[I], 4, Length(Labels[I]) - 4)),
         Decoded) then
        Exit;
      if (Length(Decoded) = 0) or IsASCIILabel(Decoded) then
        Exit;
      Labels[I] := Decoded;
      if not IsValidLabel(Labels[I], True) then
        Exit;
    end
    else if not IsValidLabel(Labels[I], False) then
      Exit;
  end;

  // Criterion 9, CheckBidi: a domain with an R, AL or AN code point is a Bidi
  // domain name (RFC 5893 §1.4), and each of its labels follows §2.
  BidiDomain := False;
  for I := 0 to High(Labels) do
    for Start := 0 to High(Labels[I]) do
      if IsRTLCodePoint(Labels[I][Start]) then
        BidiDomain := True;
  if BidiDomain then
    for I := 0 to High(Labels) do
      if not SatisfiesBidiRule(Labels[I]) then
        Exit;

  // ToASCII step 3: a label with a non-ASCII code point becomes Punycode.
  Output := TStringBuffer.Create(Length(Domain) + 8);
  for I := 0 to High(Labels) do
  begin
    if I > 0 then
      Output.AppendChar('.');
    if IsASCIILabel(Labels[I]) then
      Output.Append(FromCodePoints(Labels[I]))
    else
    begin
      if not TryPunycodeEncode(Labels[I], Encoded) then
        Exit;
      Output.Append(ACE_PREFIX);
      Output.Append(Encoded);
    end;
  end;
  AResult := Output.ToString;
  Result := True;
end;

end.
