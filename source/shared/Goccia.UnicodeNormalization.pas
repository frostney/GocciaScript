unit Goccia.UnicodeNormalization;

{$I Goccia.inc}

interface

type
  TUnicodeNormalizationForm = (
    unfNFC,
    unfNFD,
    unfNFKC,
    unfNFKD
  );
  TUnicodeNormalizationCancelCheck = function: Boolean;

function NormalizeUnicode(const AText: string;
  const AForm: TUnicodeNormalizationForm): string;
function TryNormalizeUnicodeChars(const AChars: PWideChar;
  const ALength: Integer; const AForm: TUnicodeNormalizationForm;
  const ACancel: TUnicodeNormalizationCancelCheck;
  out AResult: string): Boolean;

implementation

uses
  Generated.UnicodeNormalizationData;

type
  TUnicodeCodePoints = array of Cardinal;
  TCombiningClassArray = array of Byte;

const
  HANGUL_S_BASE = $AC00;
  HANGUL_L_BASE = $1100;
  HANGUL_V_BASE = $1161;
  HANGUL_T_BASE = $11A7;
  HANGUL_L_COUNT = 19;
  HANGUL_V_COUNT = 21;
  HANGUL_T_COUNT = 28;
  HANGUL_N_COUNT = HANGUL_V_COUNT * HANGUL_T_COUNT;
  HANGUL_S_COUNT = HANGUL_L_COUNT * HANGUL_N_COUNT;
  NORMALIZE_PIECE_TARGET = 4096;
  NORMALIZE_POLL_STEPS = 4096;
  INITIAL_OUTPUT_CAPACITY_CAP = 65536;
  { above the longest string a caller makes: a result is not read on past it, so its length stays an Integer }
  LONGEST_OUTPUT_UNITS = 1 shl 29;

procedure AppendCodePoint(var ACodePoints: TUnicodeCodePoints;
  var ACount: Integer; const ACodePoint: Cardinal);
var
  NewCapacity: Integer;
begin
  if ACount = Length(ACodePoints) then
  begin
    NewCapacity := Length(ACodePoints) * 2;
    if NewCapacity < 16 then
      NewCapacity := 16;
    SetLength(ACodePoints, NewCapacity);
  end;
  ACodePoints[ACount] := ACodePoint;
  Inc(ACount);
end;

procedure ReadCodePointAt(const AChars: PWideChar; const ALength,
  AIndex: Integer; out ACodePoint: Cardinal; out ACodeUnitLength: Integer); {$IFDEF FPC}inline;{$ENDIF}
var
  FirstCodeUnit, SecondCodeUnit: Cardinal;
begin
  FirstCodeUnit := Ord(AChars[AIndex]);
  ACodePoint := FirstCodeUnit;
  ACodeUnitLength := 1;
  if (FirstCodeUnit < $D800) or (FirstCodeUnit > $DBFF) or
     (AIndex + 1 >= ALength) then
    Exit;
  SecondCodeUnit := Ord(AChars[AIndex + 1]);
  if (SecondCodeUnit < $DC00) or (SecondCodeUnit > $DFFF) then
    Exit;
  ACodePoint := $10000 + ((FirstCodeUnit - $D800) shl 10) +
    (SecondCodeUnit - $DC00);
  ACodeUnitLength := 2;
end;

// A piece boundary before ACodePoint is exact when its first decomposed code
// point d_1 is a starter (Canonical_Combining_Class = 0, so canonical ordering
// never moves any code point across it) and, under composing forms (NFC/NFKC),
// d_1 cannot be the second code point of any canonical or Hangul composition
// (so composition resets cleanly at d_1, matching NFC_Quick_Check=Yes starters
// and precomposed starters whose decomposition begins with one).
function IsSafeNormalizationBoundary(const ACodePoint: Cardinal;
  const ACompatibility, ACompose: Boolean): Boolean;
var
  Current: Cardinal;
  HangulIndex, MappingLength, Offset: Integer;
begin
  if ACodePoint < $0080 then
    Exit(True);
  Current := ACodePoint;
  while True do
  begin
    HangulIndex := Integer(Current) - HANGUL_S_BASE;
    if (HangulIndex >= 0) and (HangulIndex < HANGUL_S_COUNT) then
      Exit(True);
    if not TryGetUnicodeDecomposition(Current, ACompatibility, Offset,
      MappingLength) then
      Break;
    Current := UnicodeDecompositionCodePoint(Offset);
  end;
  if UnicodeCanonicalCombiningClass(Current) <> 0 then
    Exit(False);
  if ACompose then
  begin
    if ((Current >= HANGUL_V_BASE) and
        (Current < HANGUL_V_BASE + HANGUL_V_COUNT)) or
       ((Current > HANGUL_T_BASE) and
        (Current < HANGUL_T_BASE + HANGUL_T_COUNT)) or
       UnicodeIsCompositionSecond(Current) then
      Exit(False);
  end;
  Result := True;
end;

procedure DecomposeCodePoint(const ACodePoint: Cardinal;
  const ACompatibility: Boolean; var ACodePoints: TUnicodeCodePoints;
  var ACount: Integer);
var
  HangulIndex, MappingIndex, MappingLength, Offset: Integer;
begin
  HangulIndex := Integer(ACodePoint) - HANGUL_S_BASE;
  if (HangulIndex >= 0) and (HangulIndex < HANGUL_S_COUNT) then
  begin
    AppendCodePoint(ACodePoints, ACount,
      HANGUL_L_BASE + Cardinal(HangulIndex div HANGUL_N_COUNT));
    AppendCodePoint(ACodePoints, ACount,
      HANGUL_V_BASE + Cardinal((HangulIndex mod HANGUL_N_COUNT) div
        HANGUL_T_COUNT));
    Offset := HangulIndex mod HANGUL_T_COUNT;
    if Offset <> 0 then
      AppendCodePoint(ACodePoints, ACount,
        HANGUL_T_BASE + Cardinal(Offset));
    Exit;
  end;

  if TryGetUnicodeDecomposition(ACodePoint, ACompatibility, Offset,
    MappingLength) then
  begin
    for MappingIndex := 0 to MappingLength - 1 do
      DecomposeCodePoint(
        UnicodeDecompositionCodePoint(Offset + MappingIndex),
        ACompatibility, ACodePoints, ACount);
    Exit;
  end;
  AppendCodePoint(ACodePoints, ACount, ACodePoint);
end;

const
  // A run of non-starters this long or shorter is ordered in place; a longer
  // one by counting, so a run of any length takes time in proportion to it.
  SHORT_NON_STARTER_RUN = 16;

// Unicode §3.11 canonical ordering: each maximal run of code points whose
// Canonical_Combining_Class is not 0 is sorted, stably, by that class.
function TryCanonicallyOrder(var ACodePoints: TUnicodeCodePoints;
  var AClasses: TCombiningClassArray; var ASorted: TUnicodeCodePoints;
  const ACount: Integer;
  const ACancel: TUnicodeNormalizationCancelCheck): Boolean;
var
  Counts: array[0..256] of Integer;
  RunStart, RunEnd, RunLength, Index, Position, ClassValue, PollLeft: Integer;
  CodePoint: Cardinal;
  CombiningClass: Byte;
begin
  if Length(AClasses) < ACount then
    SetLength(AClasses, ACount);
  PollLeft := NORMALIZE_POLL_STEPS;
  for Index := 0 to ACount - 1 do
  begin
    AClasses[Index] := UnicodeCanonicalCombiningClass(ACodePoints[Index]);
    Dec(PollLeft);
    if PollLeft = 0 then
    begin
      PollLeft := NORMALIZE_POLL_STEPS;
      if Assigned(ACancel) and ACancel() then
        Exit(False);
    end;
  end;
  RunStart := 0;
  while RunStart < ACount do
  begin
    if AClasses[RunStart] = 0 then
    begin
      Inc(RunStart);
      Continue;
    end;
    RunEnd := RunStart;
    while (RunEnd + 1 < ACount) and (AClasses[RunEnd + 1] <> 0) do
      Inc(RunEnd);
    RunLength := RunEnd - RunStart + 1;
    if RunLength <= SHORT_NON_STARTER_RUN then
      for Index := RunStart + 1 to RunEnd do
      begin
        CodePoint := ACodePoints[Index];
        CombiningClass := AClasses[Index];
        Position := Index;
        while (Position > RunStart) and
              (AClasses[Position - 1] > CombiningClass) do
        begin
          ACodePoints[Position] := ACodePoints[Position - 1];
          AClasses[Position] := AClasses[Position - 1];
          Dec(Position);
        end;
        ACodePoints[Position] := CodePoint;
        AClasses[Position] := CombiningClass;
      end
    else
    begin
      FillChar(Counts, SizeOf(Counts), 0);
      PollLeft := NORMALIZE_POLL_STEPS;
      for Index := RunStart to RunEnd do
      begin
        Inc(Counts[AClasses[Index] + 1]);
        Dec(PollLeft);
        if PollLeft = 0 then
        begin
          PollLeft := NORMALIZE_POLL_STEPS;
          if Assigned(ACancel) and ACancel() then
            Exit(False);
        end;
      end;
      for ClassValue := 1 to 256 do
        Inc(Counts[ClassValue], Counts[ClassValue - 1]);
      if Length(ASorted) < RunLength then
        SetLength(ASorted, RunLength);
      PollLeft := NORMALIZE_POLL_STEPS;
      for Index := RunStart to RunEnd do
      begin
        ASorted[Counts[AClasses[Index]]] := ACodePoints[Index];
        Inc(Counts[AClasses[Index]]);
        Dec(PollLeft);
        if PollLeft = 0 then
        begin
          PollLeft := NORMALIZE_POLL_STEPS;
          if Assigned(ACancel) and ACancel() then
            Exit(False);
        end;
      end;
      PollLeft := NORMALIZE_POLL_STEPS;
      for Index := RunStart to RunEnd do
      begin
        ACodePoints[Index] := ASorted[Index - RunStart];
        Dec(PollLeft);
        if PollLeft = 0 then
        begin
          PollLeft := NORMALIZE_POLL_STEPS;
          if Assigned(ACancel) and ACancel() then
            Exit(False);
        end;
      end;
    end;
    RunStart := RunEnd + 1;
  end;
  Result := True;
end;

function TryComposeHangul(const AFirst, ASecond: Cardinal;
  out AComposite: Cardinal): Boolean;
var
  FirstIndex, LIndex, TIndex, VIndex: Integer;
begin
  LIndex := Integer(AFirst) - HANGUL_L_BASE;
  VIndex := Integer(ASecond) - HANGUL_V_BASE;
  if (LIndex >= 0) and (LIndex < HANGUL_L_COUNT) and
     (VIndex >= 0) and (VIndex < HANGUL_V_COUNT) then
  begin
    AComposite := HANGUL_S_BASE + Cardinal(
      (LIndex * HANGUL_V_COUNT + VIndex) * HANGUL_T_COUNT);
    Exit(True);
  end;

  FirstIndex := Integer(AFirst) - HANGUL_S_BASE;
  TIndex := Integer(ASecond) - HANGUL_T_BASE;
  if (FirstIndex >= 0) and (FirstIndex < HANGUL_S_COUNT) and
     ((FirstIndex mod HANGUL_T_COUNT) = 0) and
     (TIndex > 0) and (TIndex < HANGUL_T_COUNT) then
  begin
    AComposite := AFirst + Cardinal(TIndex);
    Exit(True);
  end;
  AComposite := 0;
  Result := False;
end;

function TryComposePair(const AFirst, ASecond: Cardinal;
  out AComposite: Cardinal): Boolean;
begin
  Result := TryComposeHangul(AFirst, ASecond, AComposite) or
    TryGetUnicodeComposition(AFirst, ASecond, AComposite);
end;

function TryCanonicallyCompose(var ACodePoints: TUnicodeCodePoints;
  var ACount: Integer;
  const ACancel: TUnicodeNormalizationCancelCheck): Boolean;
var
  CodePoint, Composite, Starter: Cardinal;
  CombiningClass, LastCombiningClass: Byte;
  HasStarter: Boolean;
  Index, OutputCount, StarterPosition, PollLeft: Integer;
begin
  HasStarter := False;
  LastCombiningClass := 0;
  OutputCount := 0;
  Starter := 0;
  StarterPosition := 0;
  PollLeft := NORMALIZE_POLL_STEPS;
  for Index := 0 to ACount - 1 do
  begin
    CodePoint := ACodePoints[Index];
    CombiningClass := UnicodeCanonicalCombiningClass(CodePoint);
    if HasStarter and
       ((LastCombiningClass = 0) or
        (LastCombiningClass < CombiningClass)) and
       TryComposePair(Starter, CodePoint, Composite) then
    begin
      ACodePoints[StarterPosition] := Composite;
      Starter := Composite;
    end
    else
    begin
      ACodePoints[OutputCount] := CodePoint;
      if CombiningClass = 0 then
      begin
        StarterPosition := OutputCount;
        Starter := CodePoint;
        HasStarter := True;
      end;
      LastCombiningClass := CombiningClass;
      Inc(OutputCount);
    end;
    Dec(PollLeft);
    if PollLeft = 0 then
    begin
      PollLeft := NORMALIZE_POLL_STEPS;
      if Assigned(ACancel) and ACancel() then
        Exit(False);
    end;
  end;
  ACount := OutputCount;
  Result := True;
end;

procedure EnsureOutputCapacity(var AResult: string; var ACapacity: Integer;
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

function TryNormalizeUnicodeChars(const AChars: PWideChar;
  const ALength: Integer; const AForm: TUnicodeNormalizationForm;
  const ACancel: TUnicodeNormalizationCancelCheck;
  out AResult: string): Boolean;
var
  CodePoint, Supplementary: Cardinal;
  CodePoints, Sorted: TUnicodeCodePoints;
  Classes: TCombiningClassArray;
  Compatibility, Compose: Boolean;
  CodePointLength, Count, Index, OutLen, OutCap, PieceCodePoints,
    PollLeft, EmitIndex: Integer;
begin
  AResult := '';
  if ALength <= 0 then
    Exit(True);

  Compatibility := AForm in [unfNFKC, unfNFKD];
  Compose := AForm in [unfNFC, unfNFKC];
  OutCap := ALength;
  if OutCap > INITIAL_OUTPUT_CAPACITY_CAP then
    OutCap := INITIAL_OUTPUT_CAPACITY_CAP;
  SetLength(AResult, OutCap);
  OutLen := 0;

  Index := 0;
  while Index < ALength do
  begin
    Count := 0;
    PieceCodePoints := 0;
    PollLeft := NORMALIZE_POLL_STEPS;
    while Index < ALength do
    begin
      ReadCodePointAt(AChars, ALength, Index, CodePoint, CodePointLength);
      if (PieceCodePoints >= NORMALIZE_PIECE_TARGET) and
         IsSafeNormalizationBoundary(CodePoint, Compatibility, Compose) then
        Break;
      DecomposeCodePoint(CodePoint, Compatibility, CodePoints, Count);
      Inc(Index, CodePointLength);
      Inc(PieceCodePoints);
      Dec(PollLeft);
      if PollLeft = 0 then
      begin
        PollLeft := NORMALIZE_POLL_STEPS;
        if Assigned(ACancel) and ACancel() then
        begin
          AResult := '';
          Exit(False);
        end;
      end;
    end;

    if not TryCanonicallyOrder(CodePoints, Classes, Sorted, Count, ACancel) then
    begin
      AResult := '';
      Exit(False);
    end;
    if Compose and
       not TryCanonicallyCompose(CodePoints, Count, ACancel) then
    begin
      AResult := '';
      Exit(False);
    end;

    PollLeft := NORMALIZE_POLL_STEPS;
    for EmitIndex := 0 to Count - 1 do
    begin
      CodePoint := CodePoints[EmitIndex];
      if CodePoint <= $FFFF then
      begin
        if OutLen + 1 > OutCap then
          EnsureOutputCapacity(AResult, OutCap, OutLen + 1);
        Inc(OutLen);
        AResult[OutLen] := Char(CodePoint);
      end
      else
      begin
        if OutLen + 2 > OutCap then
          EnsureOutputCapacity(AResult, OutCap, OutLen + 2);
        Supplementary := CodePoint - $10000;
        Inc(OutLen);
        AResult[OutLen] := Char($D800 + (Supplementary shr 10));
        Inc(OutLen);
        AResult[OutLen] := Char($DC00 + (Supplementary and $3FF));
      end;
      Dec(PollLeft);
      if PollLeft = 0 then
      begin
        PollLeft := NORMALIZE_POLL_STEPS;
        if Assigned(ACancel) and ACancel() then
        begin
          AResult := '';
          Exit(False);
        end;
      end;
    end;

    if (Index < ALength) and Assigned(ACancel) and ACancel() then
    begin
      AResult := '';
      Exit(False);
    end;
    if OutLen > LONGEST_OUTPUT_UNITS then
      Break;
  end;

  if OutLen <> OutCap then
    SetLength(AResult, OutLen);
  Result := True;
end;

function NormalizeUnicode(const AText: string;
  const AForm: TUnicodeNormalizationForm): string;
begin
  TryNormalizeUnicodeChars(PWideChar(AText), Length(AText), AForm, nil,
    Result);
end;

end.
