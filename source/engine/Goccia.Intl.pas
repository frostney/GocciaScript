unit Goccia.Intl;
{ ECMA-402 (Intl): the objects and their option processing are a JS prelude (prelude/intl.js -> Goccia.Intl.inc);
  the locale data and the formatting come from the shared units Goccia's Intl uses: Goccia.BCP47 and
  Goccia.IntlLocaleResolver (language tags), Goccia.IntlICU (ICU, loaded at run time) and Goccia.Intl.CLDRData (the CLDR data
  embedded in the binary), through one native, intlOp(op, ...), given to the prelude.
    0 isValidTag(tag)                       -> Boolean (IsStructurallyValidLanguageTag)
    1 canonicalize(tag)                     -> String, or null for a tag that is not valid
    2 isAvailableLocale(tag)                -> Boolean (a canonical tag without a Unicode extension)
    3 defaultLocale()                       -> String
    4 calendars(locale)                     -> Array (the locale's preferred first)
    5 collations(locale)                    -> Array
    6 numberingSystems(locale)              -> Array
    7 hourCycles(locale, region)            -> Array
    8 maximize(tag), 9 minimize(tag)        -> String, or null
    10 selectPlural(locale, x, ordinal)     -> category
    11 pluralCategories(locale, ordinal)    -> Array
    12 formatList(locale, items, type, style), 13 its parts
    14 formatRelativeTime(locale, x, unit, numeric, style), 15 its parts
    16 displayName(locale, code, type, style) -> String, or undefined
    17 primaryTimeZones()                   -> Array (IANA primary identifiers)
    20 formatNumber(locale, opts, x, isDecimalString, toParts) -> String or parts
    21 formatNumberRange(locale, opts, x, y, isDecimalString, toParts)
    22 currencyDigits(code)                 -> the currency's minor unit digits (2 if CLDR has none)
    23 regionTimeZones(region)              -> Array, or undefined
    24 textDirection(locale)                -> "ltr" or "rtl"
    25 weekInfo(region)                     -> [firstDay, weekendStart, weekendEnd, minimalDays], or undefined
    26 timeZoneId(tz)                       -> the identifier in its case from the time zone database, or null
    27 systemTimeZone()                     -> String
    28 selectPluralDecimal(locale, opts, decimalString, ordinal) -> category as opts round it, or undefined
    29 hasAvailableLocales()                -> Boolean, false without ICU
    32 isDate(value)                        -> Boolean (has [[DateValue]])
    33 listedLocale(tag)                    -> String (the tag ICU lists an available locale by)
    50 boundaries(locale, granularity, text) -> [end, wordLike, end, wordLike, ...] in UTF-16 units, or undefined
    41 relativeTimePattern(locale, unit)    -> [future, past] CLDR patterns with {0}, or undefined
    40 compare(locale, a, b, sensitivity, ignorePunctuation, numeric, caseFirst) -> -1, 0 or 1
    30 formatDateTime(locale, opts, ms, toParts)
    31 formatDateTimeRange(locale, opts, ms1, ms2, toParts)
  A date-time format's opts is an Array: dateStyle, timeStyle, calendar, numberingSystem, timeZone, hour12
  (-1 unset, 0, 1), hourCycle, weekday, era, year, month, day, dayPeriod, hour, minute, second,
  fractionalSecondDigits (-1 unset), timeZoneName.
  A number format's opts is an Array: style, currency, currencyDisplay, currencySign, unit, unitDisplay,
  notation, compactDisplay, signDisplay, useGrouping, roundingMode, trailingZeroDisplay, minimumIntegerDigits,
  minimumFractionDigits, maximumFractionDigits, minimumSignificantDigits, maximumSignificantDigits (-1 unset),
  roundingIncrement, roundingPriority, numberingSystem.
  Parts are Arrays of [type, value], or [type, value, source] for a range, [type, value, source, unit] with a unit. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}

interface

procedure InitIntl;

implementation

uses
  SysUtils, Math, Goccia.Core, Goccia.Instructions, Goccia.VM, Goccia.Snapshot, Goccia.IntlTypes, Goccia.BCP47, Goccia.IntlLocaleResolver,
  Goccia.IntlICU, Goccia.TextEncoding, Goccia.Intl.CLDRData, Goccia.Temporal.TimeZone, Goccia.Temporal, Goccia.Builtins, Goccia.TextSemantics, Goccia.LazySetup, Goccia.RegExpV;

{$I Goccia.Intl.inc}

const
  okDate = 18;

type
  TArgs = PValue;

function SArg(Args: TArgs; Argc, K: Integer): string;
begin
  if (K <= Argc) and IsString(Args[K]) then Result := StrToUnicode(StrOf(Args[K])) else Result := '';
end;

function DArg(Args: TArgs; Argc, K: Integer): Double;
begin
  if (K <= Argc) and IsNumber(Args[K]) then Result := NumOf(Args[K]) else Result := 0;
end;

function IArg(Args: TArgs; Argc, K: Integer): Integer;
begin
  if (K <= Argc) and IsNumber(Args[K]) then Result := Trunc(NumOf(Args[K])) else Result := 0;
end;

{ a string Intl made, often as long as one the script gave it (a list, a decimal, a locale's private use subtags):
  reserved, with the limit's RangeError when it does not fit (StrFromUnicodeChecked), after which Refused is set and
  every later one is undefined with nothing allocated; Intl_Op then fails }
function UStr(var Refused: Boolean; const S: string): TValue;
begin
  Result := VUndefined;
  if Refused then Exit;
  if not StrFromUnicodeChecked(S, Result) then
  begin
    Refused := True;
    Result := VUndefined;
  end;
end;

function StrArray(var Refused: Boolean; const A: Goccia.IntlTypes.TStringArray): TValue;
var I: Integer; V: TValue;
begin
  PushRoot(MkPtr(NewArray(0, Length(A) + 1)));
  { the string first, then the array from its root: UStr can collect }
  for I := 0 to High(A) do
  begin
    V := UStr(Refused, A[I]);
    ArrayPush(ObjOf(RootAt(TempTop - 1)), V);
  end;
  Result := RootAt(TempTop - 1);
  PopRoots(1);
end;

const
  { Tai Laing: each ICU the engine accepts has it, and its digits are one UTF-16 unit each. No locale has separators or
    patterns of its own for it, so they are those of the locale's Latin numbers, as they are for a system new to ICU. No
    name contains its digits, so that what MapDigits replaces is a number that ICU wrote. ASCII digits also stand in
    names, such as the month "M02" and the currency "Angolan readjusted kwanzas (1995-1999)" }
  BORROWED_NUMBERING_SYSTEM = 'mymrtlng';
  BORROWED_ZERO = WideChar($A9F0);
  BORROWED_NINE = WideChar($A9F9);

{ the numbering system whose digits MapDigits puts in the text, '' when ICU writes them itself. ICU fails with one that is
  newer than its data: it is then asked for the borrowed one, in NS and in Loc's numbers keyword (icuLocale) }
function BorrowDigits(var Loc, NS: string): string;
begin
  if ICUHasNumberingSystem(NS) then Exit('');
  Result := NS;
  NS := BORROWED_NUMBERING_SYSTEM;
  Loc := StringReplace(Loc, '@numbers=' + Result, '@numbers=' + NS, []);
end;

{ S with the borrowed digits replaced by those of NS }
function MapDigits(const S, NS: string): string;
var Z: string; Zero: Cardinal; I: Integer;
begin
  if NS = '' then Exit(S);
  Z := DateTimeZeroDigit(NS);
  if Length(Z) = 2 then Zero := $10000 + (Cardinal(Ord(Z[1])) - $D800) shl 10 + (Cardinal(Ord(Z[2])) - $DC00)
  else Zero := Ord(Z[1]);
  Result := '';
  for I := 1 to Length(S) do
    if (S[I] >= BORROWED_ZERO) and (S[I] <= BORROWED_NINE) then
      Result := Result + CodePointToUTF16(Zero + Cardinal(Ord(S[I]) - Ord(BORROWED_ZERO)))
    else Result := Result + S[I];
end;

procedure MapPartDigits(var P: TIntlFormatPartArray; const NS: string);
var I: Integer;
begin
  if NS <> '' then
    for I := 0 to High(P) do P[I].Value := MapDigits(P[I].Value, NS);
end;

function PartsArray(var Refused: Boolean; const P: TIntlFormatPartArray): TValue;
var I: Integer; V: TValue;
begin
  { ListFormat's list decides how many parts there are }
  if not ReserveElements(Length(P) + 1) then
  begin
    Refused := True;
    Exit(VUndefined);
  end;
  PushRoot(MkPtr(NewArray(0, Length(P) + 1)));
  for I := 0 to High(P) do
  begin
    { as many parts as the input has, with no safe point between them: each polls the limits, so that a memory
      refusal ends the loop (the RangeError pending, as a refused string's is) }
    if Refused or not PollInterrupt then
    begin
      Refused := True;
      Break;
    end;
    PushRoot(MkPtr(NewArray(0, 2)));
    { each string first, then the array from its root: UStr can collect }
    V := UStr(Refused, P[I].PartType);
    ArrayPush(ObjOf(RootAt(TempTop - 1)), V);
    V := UStr(Refused, P[I].Value);
    ArrayPush(ObjOf(RootAt(TempTop - 1)), V);
    if (P[I].Source <> '') or (P[I].UnitIdentifier <> '') then
    begin
      V := UStr(Refused, P[I].Source);
      ArrayPush(ObjOf(RootAt(TempTop - 1)), V);
    end;
    if P[I].UnitIdentifier <> '' then
    begin
      V := UStr(Refused, P[I].UnitIdentifier);
      ArrayPush(ObjOf(RootAt(TempTop - 1)), V);
    end;
    ArrayPush(ObjOf(RootAt(TempTop - 2)), RootAt(TempTop - 1));
    PopRoots(1);
  end;
  Result := RootAt(TempTop - 1);
  PopRoots(1);
end;

{ the strings of a JS Array (non-strings are skipped: the prelude passes strings) }
function ArgStrings(Args: TArgs; Argc, K: Integer): Goccia.IntlTypes.TStringArray;
var A: PObj; I, N: Integer;
begin
  SetLength(Result, 0);
  if (K > Argc) or not IsObject(Args[K]) or (ObjOf(Args[K])^.OKind <> okArray) then Exit;
  A := ObjOf(Args[K]);
  N := ArrayLen(A);
  SetLength(Result, N);
  for I := 0 to N - 1 do
    if IsString(A^.Elements^.Data[I]) then Result[I] := StrToUnicode(StrOf(A^.Elements^.Data[I]))
    else Result[I] := '';
end;

function ListType(const S: string): TIntlListFormatType;
begin
  if S = 'disjunction' then Result := ilftDisjunction
  else if S = 'unit' then Result := ilftUnit
  else Result := ilftConjunction;
end;

function ListStyle(const S: string): TIntlListFormatStyle;
begin
  if S = 'short' then Result := ilfsShort else if S = 'narrow' then Result := ilfsNarrow else Result := ilfsLong;
end;

function RelUnit(const S: string): TIntlRelativeTimeUnit;
begin
  if S = 'year' then Result := irtuYear
  else if S = 'quarter' then Result := irtuQuarter
  else if S = 'month' then Result := irtuMonth
  else if S = 'week' then Result := irtuWeek
  else if S = 'day' then Result := irtuDay
  else if S = 'hour' then Result := irtuHour
  else if S = 'minute' then Result := irtuMinute
  else Result := irtuSecond;
end;

function RelStyle(const S: string): TIntlRelativeTimeStyle;
begin
  if S = 'short' then Result := irtsShort else if S = 'narrow' then Result := irtsNarrow else Result := irtsLong;
end;

function DisplayType(const S: string): TIntlDisplayNameType;
begin
  if S = 'region' then Result := idntRegion
  else if S = 'script' then Result := idntScript
  else if S = 'calendar' then Result := idntCalendar
  else if S = 'currency' then Result := idntCurrency
  else if S = 'dateTimeField' then Result := idntDateTimeField
  else Result := idntLanguage;
end;

function DisplayStyle(const S: string): TIntlDisplayNameStyle;
begin
  if S = 'short' then Result := idnsShort else if S = 'narrow' then Result := idnsNarrow else Result := idnsLong;
end;

{ the opts Array of a number format (see above) }
function NumOpts(V: TValue): TIntlNumberFormatOptions;
var A: PObj;
  function E(I: Integer): TValue;
  begin
    if (A <> nil) and (I < ArrayLen(A)) then Result := A^.Elements^.Data[I] else Result := VUndefined;
  end;
  function S(I: Integer): string;
  begin
    if IsString(E(I)) then Result := StrToUnicode(StrOf(E(I))) else Result := '';
  end;
  function N(I: Integer): Integer;
  begin
    if IsNumber(E(I)) then Result := Trunc(NumOf(E(I))) else Result := -1;
  end;
begin
  Result := DefaultNumberFormatOptions;
  if IsObject(V) and (ObjOf(V)^.OKind = okArray) then A := ObjOf(V) else A := nil;
  if S(0) = 'percent' then Result.Style := insPercent
  else if S(0) = 'currency' then Result.Style := insCurrency
  else if S(0) = 'unit' then Result.Style := insUnit
  else Result.Style := insDecimal;
  Result.Currency := S(1);
  if S(2) = 'code' then Result.CurrencyDisplay := incdCode
  else if S(2) = 'narrowSymbol' then Result.CurrencyDisplay := incdNarrowSymbol
  else if S(2) = 'name' then Result.CurrencyDisplay := incdName
  else Result.CurrencyDisplay := incdSymbol;
  if S(3) = 'accounting' then Result.CurrencySign := incsAccounting else Result.CurrencySign := incsStandard;
  Result.UnitIdentifier := S(4);
  if S(5) = 'long' then Result.UnitDisplay := inudLong
  else if S(5) = 'narrow' then Result.UnitDisplay := inudNarrow
  else Result.UnitDisplay := inudShort;
  if S(6) = 'scientific' then Result.Notation := innScientific
  else if S(6) = 'engineering' then Result.Notation := innEngineering
  else if S(6) = 'compact' then Result.Notation := innCompact
  else Result.Notation := innStandard;
  if S(7) = 'long' then Result.CompactDisplay := incdLong else Result.CompactDisplay := incdShort;
  if S(8) = 'never' then Result.SignDisplay := insdNever
  else if S(8) = 'always' then Result.SignDisplay := insdAlways
  else if S(8) = 'exceptZero' then Result.SignDisplay := insdExceptZero
  else if S(8) = 'negative' then Result.SignDisplay := insdNegative
  else Result.SignDisplay := insdAuto;
  if S(9) = 'always' then Result.UseGrouping := inugAlways
  else if S(9) = 'min2' then Result.UseGrouping := inugMin2
  else if S(9) = 'false' then Result.UseGrouping := inugFalse
  else Result.UseGrouping := inugAuto;
  if S(10) = 'ceil' then Result.RoundingMode := inrmCeil
  else if S(10) = 'floor' then Result.RoundingMode := inrmFloor
  else if S(10) = 'expand' then Result.RoundingMode := inrmExpand
  else if S(10) = 'trunc' then Result.RoundingMode := inrmTrunc
  else if S(10) = 'halfCeil' then Result.RoundingMode := inrmHalfCeil
  else if S(10) = 'halfFloor' then Result.RoundingMode := inrmHalfFloor
  else if S(10) = 'halfTrunc' then Result.RoundingMode := inrmHalfTrunc
  else if S(10) = 'halfEven' then Result.RoundingMode := inrmHalfEven
  else Result.RoundingMode := inrmHalfExpand;
  if S(11) = 'stripIfInteger' then Result.TrailingZeroDisplay := intzStripIfInteger
  else Result.TrailingZeroDisplay := intzAuto;
  Result.MinimumIntegerDigits := N(12);
  Result.MinimumFractionDigits := N(13);
  Result.MaximumFractionDigits := N(14);
  Result.MinimumSignificantDigits := N(15);
  Result.MaximumSignificantDigits := N(16);
  Result.RoundingIncrement := N(17);
  if S(18) = 'morePrecision' then Result.RoundingPriority := inrpMorePrecision
  else if S(18) = 'lessPrecision' then Result.RoundingPriority := inrpLessPrecision
  else Result.RoundingPriority := inrpAuto;
  Result.NumberingSystem := S(19);
end;

function StyleOf(const S: string): TIntlDateTimeStyle;
begin
  if S = 'full' then Result := idtsFull
  else if S = 'long' then Result := idtsLong
  else if S = 'medium' then Result := idtsMedium
  else if S = 'short' then Result := idtsShort
  else Result := idtsNone;
end;

{ the opts Array of a date-time format (see above) }
function DTOpts(V: TValue): TIntlDateTimeFormatOptions;
var A: PObj;
  function E(I: Integer): TValue;
  begin
    if (A <> nil) and (I < ArrayLen(A)) then Result := A^.Elements^.Data[I] else Result := VUndefined;
  end;
  function S(I: Integer): string;
  begin
    if IsString(E(I)) then Result := StrToUnicode(StrOf(E(I))) else Result := '';
  end;
  function N(I: Integer): Integer;
  begin
    if IsNumber(E(I)) then Result := Trunc(NumOf(E(I))) else Result := -1;
  end;
begin
  FillChar(Result, SizeOf(Result), 0);
  if IsObject(V) and (ObjOf(V)^.OKind = okArray) then A := ObjOf(V) else A := nil;
  Result.DateStyle := StyleOf(S(0));
  Result.TimeStyle := StyleOf(S(1));
  Result.Calendar := S(2);
  Result.NumberingSystem := S(3);
  Result.TimeZone := S(4);
  Result.Hour12 := N(5);
  Result.HourCycle := S(6);
  Result.Weekday := S(7);
  Result.Era := S(8);
  Result.Year := S(9);
  Result.Month := S(10);
  Result.Day := S(11);
  Result.DayPeriod := S(12);
  Result.Hour := S(13);
  Result.Minute := S(14);
  Result.Second := S(15);
  Result.FractionalSecondDigits := N(16);
  Result.TimeZoneName := S(17);
end;

{ the case mapping entries of a language transformCase names: 'az', 'lt', 'tr', or '' for the default mapping }
function CaseMappingRulesOf(const Language: string): TCaseMappingRules;
begin
  if (Language = 'az') or (Language = 'tr') then Result := cmrTurkic
  else if Language = 'lt' then Result := cmrLithuanian
  else Result := cmrDefault;
end;

{ intlOp 20: a number (or a decimal string) formatted, as a string or parts }
procedure FormatNumberOp(var Refused: Boolean; Args: TArgs; Argc: Integer; var Res: TValue);
var Loc, Digits, S: string; Opts: TIntlNumberFormatOptions; P: TIntlFormatPartArray; Dec, Ok: Boolean;
begin
  Loc := SArg(Args, Argc, 2);
  Opts := NumOpts(Args[3]);
  Digits := BorrowDigits(Loc, Opts.NumberingSystem);
  Dec := (Argc >= 5) and ToBool(Args[5]);
  if (Argc >= 6) and ToBool(Args[6]) then
  begin
    if Dec then Ok := TryICUFormatNumberDecimalToParts(Loc, SArg(Args, Argc, 4), Opts, P)
    else Ok := TryICUFormatNumberToParts(Loc, DArg(Args, Argc, 4), Opts, P);
    MapPartDigits(P, Digits);
    if Ok then Res := PartsArray(Refused, P);
  end
  else
  begin
    if Dec then Ok := TryICUFormatNumberDecimal(Loc, SArg(Args, Argc, 4), Opts, S)
    else Ok := TryICUFormatNumber(Loc, DArg(Args, Argc, 4), Opts, S);
    if Ok then Res := UStr(Refused, MapDigits(S, Digits));
  end;
end;

{ intlOp 21: a range of numbers (or of decimal strings) formatted, as a string or parts }
procedure FormatNumberRangeOp(var Refused: Boolean; Args: TArgs; Argc: Integer; var Res: TValue);
var Loc, Digits, S: string; Opts: TIntlNumberFormatOptions; P: TIntlFormatPartArray; Dec, Ok: Boolean;
begin
  Loc := SArg(Args, Argc, 2);
  Opts := NumOpts(Args[3]);
  Digits := BorrowDigits(Loc, Opts.NumberingSystem);
  Dec := (Argc >= 6) and ToBool(Args[6]);
  if (Argc >= 7) and ToBool(Args[7]) then
  begin
    if Dec then Ok := TryICUFormatNumberDecimalRangeToParts(Loc, SArg(Args, Argc, 4), SArg(Args, Argc, 5), Opts, P)
    else Ok := TryICUFormatNumberRangeToParts(Loc, DArg(Args, Argc, 4), DArg(Args, Argc, 5), Opts, P);
    MapPartDigits(P, Digits);
    if Ok then Res := PartsArray(Refused, P);
  end
  else
  begin
    if Dec then Ok := TryICUFormatNumberDecimalRange(Loc, SArg(Args, Argc, 4), SArg(Args, Argc, 5), Opts, S)
    else Ok := TryICUFormatNumberRange(Loc, DArg(Args, Argc, 4), DArg(Args, Argc, 5), Opts, S);
    if Ok then Res := UStr(Refused, MapDigits(S, Digits));
  end;
end;

{ intlOps 30 and 31: a date, or a range of two, formatted as a string or parts }
procedure FormatDateOp(var Refused: Boolean; Args: TArgs; Argc: Integer; IsRange: Boolean; var Res: TValue);
var Loc, Digits, S: string; Opts: TIntlDateTimeFormatOptions; P: TIntlFormatPartArray; Ok: Boolean; PartsArg: Integer;
begin
  Loc := SArg(Args, Argc, 2);
  Opts := DTOpts(Args[3]);
  Digits := BorrowDigits(Loc, Opts.NumberingSystem);
  PartsArg := 5 + Ord(IsRange);
  if (Argc >= PartsArg) and ToBool(Args[PartsArg]) then
  begin
    if IsRange then Ok := TryICUFormatDateTimeRangeToParts(Loc, DArg(Args, Argc, 4), DArg(Args, Argc, 5), Opts, P)
    else Ok := TryICUFormatDateTimeToParts(Loc, DArg(Args, Argc, 4), Opts, P);
    MapPartDigits(P, Digits);
    if Ok then Res := PartsArray(Refused, P);
  end
  else
  begin
    if IsRange then Ok := TryICUFormatDateTimeRange(Loc, DArg(Args, Argc, 4), DArg(Args, Argc, 5), Opts, S)
    else Ok := TryICUFormatDateTime(Loc, DArg(Args, Argc, 4), Opts, S);
    if Ok then Res := UStr(Refused, MapDigits(S, Digits));
  end;
end;

function Intl_Op(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var S, T, Sym1, Sym2: string; U: UnicodeString; Sens: TIntlCollatorSensitivity; RP: TIntlRelativeTimePattern; BI: TIntlBreakIterator;
  G: TIntlSegmenterGranularity; Pos: Integer; Dg, W1, W2, W3, W4: Integer; WA: PObj; A: Goccia.IntlTypes.TStringArray; P: TIntlFormatPartArray; Rules: TIntlPluralRuleSet;
  Ordinal: Boolean; PluralType: TIntlPluralType; N: Integer; Refused: Boolean; V: TValue;
  procedure Add(const C: string);
  begin
    SetLength(A, N + 1);
    A[N] := C;
    Inc(N);
  end;
begin
  Result := True;
  Res := VUndefined;
  Refused := False;
  case IArg(Args, Argc, 1) of
    0: Res := MkBool(IsStructurallyValidLanguageTag(SArg(Args, Argc, 2)));
    1:
      begin
        S := CanonicalizeUnicodeLocaleId(SArg(Args, Argc, 2));
        if S = '' then Res := VNull else Res := UStr(Refused, S);
      end;
    { a host's locale in place of the system's: neither the default nor available for being the system's }
    2: Res := MkBool(IsAvailableLocale(SArg(Args, Argc, 2), LocaleOverride = ''));
    3:
      if LocaleOverride <> '' then Res := UStr(Refused, string(LocaleOverride))
      else Res := UStr(Refused, DefaultLocale);
    4:
      if TryICUGetLocaleCalendars(SArg(Args, Argc, 2), A) then Res := StrArray(Refused, A)
      else Res := StrArray(Refused, nil);
    5:
      if TryICUGetLocaleCollations(SArg(Args, Argc, 2), A) then Res := StrArray(Refused, A)
      else Res := StrArray(Refused, nil);
    6:
      if TryGetLocaleNumberingSystems(SArg(Args, Argc, 2), A) then Res := StrArray(Refused, A)
      else Res := StrArray(Refused, nil);
    7:
      if TryGetLocaleHourCycles(SArg(Args, Argc, 2), SArg(Args, Argc, 3), A) then Res := StrArray(Refused, A)
      else Res := StrArray(Refused, nil);
    8:
      if TryICUMaximizeLocale(SArg(Args, Argc, 2), S) then Res := UStr(Refused, S) else Res := VNull;
    9:
      if TryICUMinimizeLocale(SArg(Args, Argc, 2), S) then Res := UStr(Refused, S) else Res := VNull;
    10:
      begin
        if (Argc >= 4) and ToBool(Args[4]) then Ordinal := True else Ordinal := False;
        if Ordinal then
        begin
          if TryICUSelectPlural(SArg(Args, Argc, 2), DArg(Args, Argc, 3), iptOrdinal, S) then Res := UStr(Refused, S)
          else Res := UStr(Refused, 'other');
        end
        else if TryICUSelectPlural(SArg(Args, Argc, 2), DArg(Args, Argc, 3), iptCardinal, S) then Res := UStr(Refused, S)
        else Res := UStr(Refused, 'other');
      end;
    11:
      begin
        { from ICU, whose rules operations 10 and 28 select by: the embedded data can be another CLDR version's }
        if (Argc >= 3) and ToBool(Args[3]) then PluralType := iptOrdinal else PluralType := iptCardinal;
        if not TryICUGetPluralCategories(SArg(Args, Argc, 2), PluralType, A) then
        begin
          N := 0;
          SetLength(A, 0);
          if TryGetPluralRules(SArg(Args, Argc, 2), PluralType = iptCardinal, Rules) then
          begin
            if Rules.Zero <> '' then Add('zero');
            if Rules.One <> '' then Add('one');
            if Rules.Two <> '' then Add('two');
            if Rules.Few <> '' then Add('few');
            if Rules.Many <> '' then Add('many');
          end;
          Add('other');
        end;
        Res := StrArray(Refused, A);
      end;
    12:
      if TryICUFormatList(SArg(Args, Argc, 2), ArgStrings(Args, Argc, 3), ListType(SArg(Args, Argc, 4)),
         ListStyle(SArg(Args, Argc, 5)), S) then Res := UStr(Refused, S);
    13:
      if TryICUFormatListToParts(SArg(Args, Argc, 2), ArgStrings(Args, Argc, 3), ListType(SArg(Args, Argc, 4)),
         ListStyle(SArg(Args, Argc, 5)), P) then Res := PartsArray(Refused, P);
    14:
      if TryICUFormatRelativeTime(SArg(Args, Argc, 2), DArg(Args, Argc, 3), RelUnit(SArg(Args, Argc, 4)),
         TIntlRelativeTimeNumeric(Ord(SArg(Args, Argc, 5) = 'auto')), RelStyle(SArg(Args, Argc, 6)), S) then
        Res := UStr(Refused, S);
    15:
      if TryICUFormatRelativeTimeToParts(SArg(Args, Argc, 2), DArg(Args, Argc, 3), RelUnit(SArg(Args, Argc, 4)),
         TIntlRelativeTimeNumeric(Ord(SArg(Args, Argc, 5) = 'auto')), RelStyle(SArg(Args, Argc, 6)), P) then
        Res := PartsArray(Refused, P);
    16:
      begin
        T := SArg(Args, Argc, 4);
        if TryICUGetDisplayName(SArg(Args, Argc, 2), SArg(Args, Argc, 3), DisplayType(T),
           DisplayStyle(SArg(Args, Argc, 5)), S) and (S <> '') then Res := UStr(Refused, S);
      end;
    17: Res := StrArray(Refused, Goccia.IntlTypes.TStringArray(GetAvailablePrimaryTimeZoneIdentifiers));
    18:
      if TryICUGetCurrencyCodes(A) then Res := StrArray(Refused, A);
    20: FormatNumberOp(Refused, Args, Argc, Res);
    21: FormatNumberRangeOp(Refused, Args, Argc, Res);
    22:
      if TryGetCurrencyInfo('en', SArg(Args, Argc, 2), Sym1, Sym2, Dg) then Res := MkInt(Dg) else Res := MkInt(2);
    50:
      begin
        T := SArg(Args, Argc, 3);
        if T = 'word' then G := isgWord else if T = 'sentence' then G := isgSentence else G := isgGrapheme;
        { the text as UTF-16, lone surrogates and all (a UTF-8 round trip would merge them) }
        if (Argc >= 4) and IsString(Args[4]) then U := StrToUnicode(StrOf(Args[4])) else U := '';
        if TryICUCreateBreakIterator(SArg(Args, Argc, 2), G, U, BI) then
        begin
          PushRoot(MkPtr(NewArray(0, 16)));
          try
            { as many boundaries as the text has, with no safe point between them: each polls the limits and each
              growth is reserved, and a refusal is the limit's RangeError (Refused fails the operation) }
            while TryICUBreakIteratorNext(BI, Pos) do
            begin
              if not PollInterrupt then begin Refused := True; Break; end;
              if not ArrayPushChecked(ObjOf(RootAt(TempTop - 1)), MkInt(Pos)) then begin Refused := True; Break; end;
              if G = isgWord then V := MkBool(TryICUBreakIteratorGetRuleStatus(BI) >= 100) else V := VFalse;
              if not ArrayPushChecked(ObjOf(RootAt(TempTop - 1)), V) then begin Refused := True; Break; end;
            end;
          finally
            ICUBreakIteratorClose(BI);
          end;
          Res := RootAt(TempTop - 1);
          PopRoots(1);
        end;
      end;
    60:
      { the case mapping of String.prototype.toLocaleLowerCase / toLocaleUpperCase }
      Result := CaseConvert(Args[3], Args[4] = VTrue, Res, CaseMappingRulesOf(SArg(Args, Argc, 2)));
    41:
      if TryGetRelativeTimePattern(SArg(Args, Argc, 2), RelUnit(SArg(Args, Argc, 3)), RP) then
      begin
        PushRoot(MkPtr(NewArray(0, 2)));
        { each string first, then the array from its root: UStr can collect }
        V := UStr(Refused, RP.Future);
        ArrayPush(ObjOf(RootAt(TempTop - 1)), V);
        V := UStr(Refused, RP.Past);
        ArrayPush(ObjOf(RootAt(TempTop - 1)), V);
        Res := RootAt(TempTop - 1);
        PopRoots(1);
      end;
    40:
      begin
        T := SArg(Args, Argc, 5);
        if T = 'base' then Sens := icsBase else if T = 'accent' then Sens := icsAccent
        else if T = 'case' then Sens := icsCase else Sens := icsVariant;
        if TryICUCompareStrings(SArg(Args, Argc, 2), SArg(Args, Argc, 3), SArg(Args, Argc, 4), Sens,
           (Argc >= 6) and ToBool(Args[6]), (Argc >= 7) and ToBool(Args[7]), SArg(Args, Argc, 8), Dg) then
          Res := MkInt(Sign(Dg))
        else Res := MkInt(Sign(CompareStr(SArg(Args, Argc, 3), SArg(Args, Argc, 4))));
      end;
    26:
      begin
        S := SArg(Args, Argc, 2);
        if SameText(S, 'UTC') then Res := UStr(Refused, 'UTC')
        else if TryCanonicalizeTimeZoneIdentifierCase(S, T) and IsValidTimeZone(T) then Res := UStr(Refused, T)
        else if IsValidTimeZone(S) then Res := UStr(Refused, S)
        else Res := VNull;
      end;
    27:
      begin
        { the host's zone as Temporal.Now.timeZoneId reads it (Goccia.Temporal systemTZ): TZ first, then the system's }
        S := TimeZoneOverride;
        if S = '' then S := GetEnvironmentVariable('TZ');
        if (S <> '') and (S[1] = ':') then Delete(S, 1, 1);
        if SameText(S, 'UTC') then Res := UStr(Refused, 'UTC')
        else
        begin
          if not ((S <> '') and TryCanonicalizeTimeZoneIdentifierCase(S, T) and IsValidTimeZone(T)) then
            T := GetSystemTimeZoneId;
          { a link's primary identifier (Etc/UTC is UTC), as Temporal's SystemTimeZoneIdentifier gives it }
          if TryKnownPrimaryTimeZoneIdentifier(T, S) then T := S;
          Res := UStr(Refused, T);
        end;
      end;
    28:
      { the plural category of a decimal string as the digit options round it (ResolvePlural) }
      begin
        if (Argc >= 5) and ToBool(Args[5]) then PluralType := iptOrdinal else PluralType := iptCardinal;
        if TryICUSelectPluralDecimal(SArg(Args, Argc, 2), SArg(Args, Argc, 4), NumOpts(Args[3]), PluralType, S) then
          Res := UStr(Refused, S);
      end;
    29: Res := MkBool(HasAvailableLocales);
    30, 31: FormatDateOp(Refused, Args, Argc, IArg(Args, Argc, 1) = 31, Res);
    32: Res := MkBool((Argc >= 2) and IsObject(Args[2]) and (ObjOf(Args[2])^.OKind = okDate));
    33: Res := UStr(Refused, ListedLocale(StrToUnicode(StrOf(Args[2]))));
    23:
      if TryGetLocaleTimeZones(SArg(Args, Argc, 2), A) then Res := StrArray(Refused, A);
    24:
      if TryGetLocaleTextDirection(SArg(Args, Argc, 2), S) then Res := UStr(Refused, S) else Res := UStr(Refused, 'ltr');
    25:
      if TryGetLocaleWeekInfo(SArg(Args, Argc, 2), W1, W2, W3, W4) then
      begin
        WA := NewArray(4, 4);
        WA^.Elements^.Data[0] := MkInt(W1); WA^.Elements^.Data[1] := MkInt(W2);
        WA^.Elements^.Data[2] := MkInt(W3); WA^.Elements^.Data[3] := MkInt(W4);
        Res := MkPtr(WA);
      end;
  end;
  { a string refused on the way (UStr), or the growth of the segmenter's boundary array (operation 50): its RangeError
    is pending }
  if Refused then
  begin
    Res := VUndefined;
    Result := False;
  end;
end;

procedure InitIntl;
var T: PFuncTemplate; Err: UnicodeString; Clo, Fn, R: TValue; CA: array[0..5] of TValue; Ok: Boolean; Mark: Integer;
begin
  Mark := LazyMark;
  if not CompilePrelude('<intl>', IntlSrc, pkBuiltins, T, Err) then raise Exception.Create('intl prelude: ' + string(Err));
  if not MakeScriptClosure(T, Clo) then raise Exception.Create('intl prelude closure');
  if not CallValue(Clo, VUndefined, nil, 0, Fn) then raise Exception.Create('intl prelude run');
  PushRoot(Fn);
  PushRoot(NewNativeFunction(Intl_Op, 'intlOp', 8));
  PushRoot(NewNativeFunction(MarkIntrinsicClass, 'markIntrinsic', 1));
  PushRoot(LazyNatives);
  PushRoot(NewNativeFunction(RegExpInternalExec, 'regexpExec', 2));
  CA[0] := GlobalObj;
  CA[1] := RootAt(TempTop - 4);
  CA[2] := RootAt(TempTop - 3);
  CA[3] := TemporalInternals;
  CA[4] := RootAt(TempTop - 2);
  CA[5] := RootAt(TempTop - 1);
  Ok := CallValue(RootAt(TempTop - 5), VUndefined, @CA[0], 6, R);
  PopRoots(4);
  { the build now in eager mode (Goccia.LazySetup) }
  if Ok then Ok := LazyFinishInstall(Mark);
  if not Ok then
  begin
    PopRoots(1);
    if ToStringV(Pending, R) and IsString(R) then
      raise Exception.Create('intl prelude call: ' + string(StrToUnicode(StrOf(R))));
    raise Exception.Create('intl prelude call');
  end;
  PopRoots(1);
end;

end.
