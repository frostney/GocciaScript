unit Goccia.IntlICU;

{$I Goccia.inc}

interface

uses
  Goccia.CriticalSections,
  Goccia.IntlTypes;

type
  TIntlDateTimeFormatter = Pointer;

function IntlICUAvailable: Boolean;

function TryICUGetAvailableLocales(out ALocales: Goccia.IntlTypes.TStringArray): Boolean;
function TryICUMaximizeLocale(const ATag: string; out AMaximized: string): Boolean;
function TryICUMinimizeLocale(const ATag: string; out AMinimized: string): Boolean;
function TryICUGetLocaleCalendars(const ALocale: string;
  out ACalendars: Goccia.IntlTypes.TStringArray): Boolean;
function TryICUGetLocaleCollations(const ALocale: string;
  out ACollations: Goccia.IntlTypes.TStringArray): Boolean;

function TryICUCompareStrings(const ALocale: string; const AStr1, AStr2: string;
  ASensitivity: TIntlCollatorSensitivity; AIgnorePunctuation, ANumeric: Boolean;
  const ACaseFirst: string; out AResult: Integer): Boolean;

function TryICUFormatNumber(const ALocale: string; AValue: Double;
  const AOptions: TIntlNumberFormatOptions; out AFormatted: string): Boolean;
function TryICUFormatNumberDecimal(const ALocale, AValue: string;
  const AOptions: TIntlNumberFormatOptions; out AFormatted: string): Boolean;
function TryICUFormatNumberToParts(const ALocale: string; AValue: Double;
  const AOptions: TIntlNumberFormatOptions; out AParts: TIntlFormatPartArray): Boolean;
function TryICUFormatNumberDecimalToParts(const ALocale, AValue: string;
  const AOptions: TIntlNumberFormatOptions; out AParts: TIntlFormatPartArray): Boolean;
function TryICUFormatNumberRange(const ALocale: string; AStartValue, AEndValue: Double;
  const AOptions: TIntlNumberFormatOptions; out AFormatted: string): Boolean;
function TryICUFormatNumberRangeToParts(const ALocale: string; AStartValue, AEndValue: Double;
  const AOptions: TIntlNumberFormatOptions; out AParts: TIntlFormatPartArray): Boolean;
function TryICUFormatNumberDecimalRange(const ALocale, AStartValue, AEndValue: string;
  const AOptions: TIntlNumberFormatOptions; out AFormatted: string): Boolean;
function TryICUFormatNumberDecimalRangeToParts(const ALocale, AStartValue, AEndValue: string;
  const AOptions: TIntlNumberFormatOptions; out AParts: TIntlFormatPartArray): Boolean;

function TryICUFormatDateTime(const ALocale: string; AMillis: Double;
  const AOptions: TIntlDateTimeFormatOptions; out AFormatted: string): Boolean;
function TryICUFormatDateTimeToParts(const ALocale: string; AMillis: Double;
  const AOptions: TIntlDateTimeFormatOptions; out AParts: TIntlFormatPartArray): Boolean;
function TryICUOpenDateTimeFormatter(const ALocale: string;
  const AOptions: TIntlDateTimeFormatOptions;
  out AFormatter: TIntlDateTimeFormatter): Boolean;
procedure ICUCloseDateTimeFormatter(var AFormatter: TIntlDateTimeFormatter);
function TryICUFormatDateTimeWithFormatter(
  const AFormatter: TIntlDateTimeFormatter; AMillis: Double;
  const AOptions: TIntlDateTimeFormatOptions; out AFormatted: string): Boolean;
function TryICUFormatDateTimeToPartsWithFormatter(
  const AFormatter: TIntlDateTimeFormatter; AMillis: Double;
  const AOptions: TIntlDateTimeFormatOptions;
  out AParts: TIntlFormatPartArray): Boolean;
function TryICUFormatDateTimeRange(const ALocale: string; AStartMillis, AEndMillis: Double;
  const AOptions: TIntlDateTimeFormatOptions; out AFormatted: string): Boolean;
function TryICUFormatDateTimeRangeToParts(const ALocale: string; AStartMillis, AEndMillis: Double;
  const AOptions: TIntlDateTimeFormatOptions; out AParts: TIntlFormatPartArray): Boolean;

function TryICUSelectPlural(const ALocale: string; AValue: Double;
  APluralType: TIntlPluralType; out ACategory: string): Boolean;
// The plural category of the decimal string AValue as AOptions round and format
// it (ECMA-402 ResolvePlural: PluralRuleSelect on FormatNumericToString's result).
function TryICUSelectPluralDecimal(const ALocale, AValue: string;
  const AOptions: TIntlNumberFormatOptions; APluralType: TIntlPluralType;
  out ACategory: string): Boolean;
// The categories the locale's plural rules can select, "other" among them, in the
// order of ICU's rules.
function TryICUGetPluralCategories(const ALocale: string;
  const APluralType: TIntlPluralType;
  out ACategories: Goccia.IntlTypes.TStringArray): Boolean;

function TryICUGetDisplayName(const ALocale, ACode: string;
  ADisplayType: TIntlDisplayNameType; AStyle: TIntlDisplayNameStyle;
  out AName: string): Boolean;

{ the ISO 4217 codes the host ICU knows, current and historic }
function TryICUGetCurrencyCodes(out ACodes: Goccia.IntlTypes.TStringArray): Boolean;

function TryICUCreateBreakIterator(const ALocale: string;
  AGranularity: TIntlSegmenterGranularity; const AText: string;
  out AIterator: TIntlBreakIterator): Boolean;
function TryICUBreakIteratorNext(var AIterator: TIntlBreakIterator;
  out APosition: Integer): Boolean;
function TryICUBreakIteratorGetRuleStatus(var AIterator: TIntlBreakIterator): Integer;
procedure ICUBreakIteratorClose(var AIterator: TIntlBreakIterator);

function TryICUFormatList(const ALocale: string; const AItems: Goccia.IntlTypes.TStringArray;
  AListType: TIntlListFormatType; AListStyle: TIntlListFormatStyle;
  out AFormatted: string): Boolean;
function TryICUFormatListToParts(const ALocale: string; const AItems: Goccia.IntlTypes.TStringArray;
  AListType: TIntlListFormatType; AListStyle: TIntlListFormatStyle;
  out AParts: TIntlFormatPartArray): Boolean;

function TryICUFormatRelativeTime(const ALocale: string; AValue: Double;
  AUnit: TIntlRelativeTimeUnit; ANumeric: TIntlRelativeTimeNumeric;
  AStyle: TIntlRelativeTimeStyle; out AFormatted: string): Boolean;
function TryICUFormatRelativeTimeToParts(const ALocale: string; AValue: Double;
  AUnit: TIntlRelativeTimeUnit; ANumeric: TIntlRelativeTimeNumeric;
  AStyle: TIntlRelativeTimeStyle; out AParts: TIntlFormatPartArray): Boolean;

function TryICUGetDefaultLocale(out ALocale: string): Boolean;

function TryICUNormalize(const AForm, AStr: string; out AResult: string): Boolean;

// The zero digit of a numbering system with contiguous decimal digits (UTF-16,
// one code point). Lets a caller write the digits of a numbering system that the
// host ICU predates (ICUHasNumberingSystem).
function DateTimeZeroDigit(const ANumberingSystem: string): string;
// Whether the loaded ICU has the numbering system. One newer than its data
// fails every formatter that is opened with it. True when ICU cannot be asked.
function ICUHasNumberingSystem(const ANumberingSystem: string): Boolean;

type
  // Temporal's date in a Chinese or Dangi calendar (ACalendar) for an ISO
  // date: the related ISO year, the month code's number and leap flag, and
  // the day. The Temporal calendar sets it; its data corrects ICU's calendar
  // in some years, and date formatting then shows the same date.
  TIntlLunisolarDateHook = function(const ACalendar: string; AISOYear,
    AISOMonth, AISODay: Integer; out AYear, AMonth: Integer;
    out AIsLeapMonth: Boolean; out ADay: Integer): Boolean;

var
  IntlLunisolarDateHook: TIntlLunisolarDateHook = nil;

implementation

{$IFDEF LAKON}

{ Lakon's WASM lane has no dynamic libraries, so every probe answers False
  and Intl falls back to its portable tables. Keeping the unit (rather than
  IFDEF-ing the import out of every Goccia.Values.Intl* consumer) preserves
  the one shared surface. }

function IntlICUAvailable: Boolean;
begin
  Result := False;
end;

function TryICUGetAvailableLocales(out ALocales: Goccia.IntlTypes.TStringArray): Boolean;
begin
  SetLength(ALocales, 0);
  Result := False;
end;

function TryICUMaximizeLocale(const ATag: string; out AMaximized: string): Boolean;
begin
  AMaximized := '';
  Result := False;
end;

function TryICUMinimizeLocale(const ATag: string; out AMinimized: string): Boolean;
begin
  AMinimized := '';
  Result := False;
end;

function TryICUGetLocaleCalendars(const ALocale: string;
  out ACalendars: Goccia.IntlTypes.TStringArray): Boolean;
begin
  SetLength(ACalendars, 0);
  Result := False;
end;

function TryICUGetLocaleCollations(const ALocale: string;
  out ACollations: Goccia.IntlTypes.TStringArray): Boolean;
begin
  SetLength(ACollations, 0);
  Result := False;
end;

function TryICUCompareStrings(const ALocale: string; const AStr1, AStr2: string;
  ASensitivity: TIntlCollatorSensitivity; AIgnorePunctuation, ANumeric: Boolean;
  const ACaseFirst: string; out AResult: Integer): Boolean;
begin
  AResult := 0;
  Result := False;
end;

function TryICUFormatNumber(const ALocale: string; AValue: Double;
  const AOptions: TIntlNumberFormatOptions; out AFormatted: string): Boolean;
begin
  AFormatted := '';
  Result := False;
end;

function TryICUFormatNumberDecimal(const ALocale, AValue: string;
  const AOptions: TIntlNumberFormatOptions; out AFormatted: string): Boolean;
begin
  AFormatted := '';
  Result := False;
end;

function TryICUFormatNumberToParts(const ALocale: string; AValue: Double;
  const AOptions: TIntlNumberFormatOptions; out AParts: TIntlFormatPartArray): Boolean;
begin
  SetLength(AParts, 0);
  Result := False;
end;

function TryICUFormatNumberDecimalToParts(const ALocale, AValue: string;
  const AOptions: TIntlNumberFormatOptions; out AParts: TIntlFormatPartArray): Boolean;
begin
  SetLength(AParts, 0);
  Result := False;
end;

function TryICUFormatNumberRange(const ALocale: string; AStartValue, AEndValue: Double;
  const AOptions: TIntlNumberFormatOptions; out AFormatted: string): Boolean;
begin
  AFormatted := '';
  Result := False;
end;

function TryICUFormatNumberRangeToParts(const ALocale: string; AStartValue, AEndValue: Double;
  const AOptions: TIntlNumberFormatOptions; out AParts: TIntlFormatPartArray): Boolean;
begin
  SetLength(AParts, 0);
  Result := False;
end;

function TryICUFormatNumberDecimalRange(const ALocale, AStartValue, AEndValue: string;
  const AOptions: TIntlNumberFormatOptions; out AFormatted: string): Boolean;
begin
  AFormatted := '';
  Result := False;
end;

function TryICUFormatNumberDecimalRangeToParts(const ALocale, AStartValue, AEndValue: string;
  const AOptions: TIntlNumberFormatOptions; out AParts: TIntlFormatPartArray): Boolean;
begin
  SetLength(AParts, 0);
  Result := False;
end;

function TryICUFormatDateTime(const ALocale: string; AMillis: Double;
  const AOptions: TIntlDateTimeFormatOptions; out AFormatted: string): Boolean;
begin
  AFormatted := '';
  Result := False;
end;

function TryICUFormatDateTimeToParts(const ALocale: string; AMillis: Double;
  const AOptions: TIntlDateTimeFormatOptions; out AParts: TIntlFormatPartArray): Boolean;
begin
  SetLength(AParts, 0);
  Result := False;
end;

function TryICUOpenDateTimeFormatter(const ALocale: string;
  const AOptions: TIntlDateTimeFormatOptions;
  out AFormatter: TIntlDateTimeFormatter): Boolean;
begin
  AFormatter := nil;
  Result := False;
end;

procedure ICUCloseDateTimeFormatter(var AFormatter: TIntlDateTimeFormatter);
begin
  AFormatter := nil;
end;

function TryICUFormatDateTimeWithFormatter(
  const AFormatter: TIntlDateTimeFormatter; AMillis: Double;
  const AOptions: TIntlDateTimeFormatOptions; out AFormatted: string): Boolean;
begin
  AFormatted := '';
  Result := False;
end;

function TryICUFormatDateTimeToPartsWithFormatter(
  const AFormatter: TIntlDateTimeFormatter; AMillis: Double;
  const AOptions: TIntlDateTimeFormatOptions;
  out AParts: TIntlFormatPartArray): Boolean;
begin
  SetLength(AParts, 0);
  Result := False;
end;

function TryICUFormatDateTimeRange(const ALocale: string; AStartMillis, AEndMillis: Double;
  const AOptions: TIntlDateTimeFormatOptions; out AFormatted: string): Boolean;
begin
  AFormatted := '';
  Result := False;
end;

function TryICUFormatDateTimeRangeToParts(const ALocale: string; AStartMillis, AEndMillis: Double;
  const AOptions: TIntlDateTimeFormatOptions; out AParts: TIntlFormatPartArray): Boolean;
begin
  SetLength(AParts, 0);
  Result := False;
end;

function TryICUSelectPlural(const ALocale: string; AValue: Double;
  APluralType: TIntlPluralType; out ACategory: string): Boolean;
begin
  ACategory := '';
  Result := False;
end;

function TryICUSelectPluralDecimal(const ALocale, AValue: string;
  const AOptions: TIntlNumberFormatOptions; APluralType: TIntlPluralType;
  out ACategory: string): Boolean;
begin
  ACategory := '';
  Result := False;
end;

function TryICUGetPluralCategories(const ALocale: string;
  const APluralType: TIntlPluralType;
  out ACategories: Goccia.IntlTypes.TStringArray): Boolean;
begin
  SetLength(ACategories, 0);
  Result := False;
end;

function TryICUGetDisplayName(const ALocale, ACode: string;
  ADisplayType: TIntlDisplayNameType; AStyle: TIntlDisplayNameStyle;
  out AName: string): Boolean;
begin
  AName := '';
  Result := False;
end;

function TryICUGetCurrencyCodes(out ACodes: Goccia.IntlTypes.TStringArray): Boolean;
begin
  SetLength(ACodes, 0);
  Result := False;
end;

function TryICUCreateBreakIterator(const ALocale: string;
  AGranularity: TIntlSegmenterGranularity; const AText: string;
  out AIterator: TIntlBreakIterator): Boolean;
begin
  AIterator := Default(TIntlBreakIterator);
  Result := False;
end;

function TryICUBreakIteratorNext(var AIterator: TIntlBreakIterator;
  out APosition: Integer): Boolean;
begin
  APosition := 0;
  Result := False;
end;

function TryICUBreakIteratorGetRuleStatus(var AIterator: TIntlBreakIterator): Integer;
begin
  Result := 0;
end;

procedure ICUBreakIteratorClose(var AIterator: TIntlBreakIterator);
begin
  { no-op }
end;

function TryICUFormatList(const ALocale: string; const AItems: Goccia.IntlTypes.TStringArray;
  AListType: TIntlListFormatType; AListStyle: TIntlListFormatStyle;
  out AFormatted: string): Boolean;
begin
  AFormatted := '';
  Result := False;
end;

function TryICUFormatListToParts(const ALocale: string; const AItems: Goccia.IntlTypes.TStringArray;
  AListType: TIntlListFormatType; AListStyle: TIntlListFormatStyle;
  out AParts: TIntlFormatPartArray): Boolean;
begin
  SetLength(AParts, 0);
  Result := False;
end;

function TryICUFormatRelativeTime(const ALocale: string; AValue: Double;
  AUnit: TIntlRelativeTimeUnit; ANumeric: TIntlRelativeTimeNumeric;
  AStyle: TIntlRelativeTimeStyle; out AFormatted: string): Boolean;
begin
  AFormatted := '';
  Result := False;
end;

function TryICUFormatRelativeTimeToParts(const ALocale: string; AValue: Double;
  AUnit: TIntlRelativeTimeUnit; ANumeric: TIntlRelativeTimeNumeric;
  AStyle: TIntlRelativeTimeStyle; out AParts: TIntlFormatPartArray): Boolean;
begin
  SetLength(AParts, 0);
  Result := False;
end;

function TryICUGetDefaultLocale(out ALocale: string): Boolean;
begin
  ALocale := '';
  Result := False;
end;

function TryICUNormalize(const AForm, AStr: string; out AResult: string): Boolean;
begin
  AResult := '';
  Result := False;
end;

function DateTimeZeroDigit(const ANumberingSystem: string): string;
begin
  Result := '';
end;

function ICUHasNumberingSystem(const ANumberingSystem: string): Boolean;
begin
  Result := True;
end;

{$ELSE}

uses
  Math,
  SysUtils,

  Goccia.BCP47,
  Goccia.DynamicLibraries,
  Goccia.ICU,
  Goccia.NumberBits,
  Goccia.NumericText,
  Goccia.TextEncoding,
  Goccia.ThreadCleanupRegistry,
  Goccia.ThreadState;

const
  ICU_SUCCESS = 0;
  ICU_BUFFER_OVERFLOW = 15;
  LOCALE_ID_CAPACITY = 256;
  FORMAT_BUFFER_CAPACITY = 512;
  PLURAL_KEYWORD_CAPACITY = 64;
  DISPLAY_BUFFER_CAPACITY = 256;
  UNUM_DECIMAL_NUMBER_STYLE = 1;
  UNUM_CURRENCY_STYLE = 2;
  UNUM_PERCENT_STYLE = 3;
  UNUM_SCIENTIFIC_STYLE = 4;
  UNUM_PATTERN_DECIMAL = 0;
  UNUM_GROUPING_USED = 1;
  UNUM_MAX_INTEGER_DIGITS = 3;
  UNUM_MIN_INTEGER_DIGITS = 4;
  UNUM_MAX_FRACTION_DIGITS = 6;
  UNUM_MIN_FRACTION_DIGITS = 7;
  UNUM_ROUNDING_MODE = 11;
  UNUM_MIN_SIGNIFICANT_DIGITS = 23;
  UNUM_MAX_SIGNIFICANT_DIGITS = 24;
  UNUM_ROUND_CEILING = 0;
  UNUM_ROUND_FLOOR = 1;
  UNUM_ROUND_DOWN = 2;
  UNUM_ROUND_UP = 3;
  UNUM_ROUND_HALFEVEN = 4;
  UNUM_ROUND_HALFDOWN = 5;
  UNUM_ROUND_HALFUP = 6;
  UNUM_ROUND_HALF_CEILING = 9;
  UNUM_ROUND_HALF_FLOOR = 10;
  UNUM_DATTR_ROUNDING_INCREMENT = 0;
  UNUM_CURRENCY_CODE = 5;
  UNUM_INTEGER_FIELD = 0;
  UNUM_FRACTION_FIELD = 1;
  UNUM_DECIMAL_SEPARATOR_FIELD = 2;
  UNUM_EXPONENT_SYMBOL_FIELD = 3;
  UNUM_EXPONENT_SIGN_FIELD = 4;
  UNUM_EXPONENT_FIELD = 5;
  UNUM_GROUPING_SEPARATOR_FIELD = 6;
  UNUM_CURRENCY_FIELD = 7;
  UNUM_PERCENT_FIELD = 8;
  UNUM_PERMILL_FIELD = 9;
  UNUM_SIGN_FIELD = 10;
  UNUM_MEASURE_UNIT_FIELD = 11;
  UNUM_COMPACT_FIELD = 12;
  UNUM_APPROXIMATELY_SIGN_FIELD = 13;
  UDAT_FULL = 0;
  UDAT_LONG = 1;
  UDAT_MEDIUM = 2;
  UDAT_SHORT = 3;
  UDAT_NONE = -1;
  UDAT_PATTERN = -2;
  UDAT_ERA_FIELD = 0;
  UDAT_YEAR_FIELD = 1;
  UDAT_MONTH_FIELD = 2;
  UDAT_DATE_FIELD = 3;
  UDAT_HOUR_OF_DAY1_FIELD = 4;
  UDAT_HOUR_OF_DAY0_FIELD = 5;
  UDAT_MINUTE_FIELD = 6;
  UDAT_SECOND_FIELD = 7;
  UDAT_FRACTIONAL_SECOND_FIELD = 8;
  UDAT_DAY_OF_WEEK_FIELD = 9;
  UDAT_AM_PM_FIELD = 14;
  UDAT_HOUR1_FIELD = 15;
  UDAT_HOUR0_FIELD = 16;
  UDAT_TIMEZONE_FIELD = 17;
  UDAT_TIMEZONE_RFC_FIELD = 23;
  UDAT_TIMEZONE_GENERIC_FIELD = 24;
  UDAT_STANDALONE_MONTH_FIELD = 26;
  UDAT_TIMEZONE_SPECIAL_FIELD = 29;
  UDAT_YEAR_NAME_FIELD = 30;
  UDAT_TIMEZONE_LOCALIZED_GMT_OFFSET_FIELD = 31;
  UDAT_TIMEZONE_ISO_FIELD = 32;
  UDAT_TIMEZONE_ISO_LOCAL_FIELD = 33;
  UDAT_RELATED_YEAR_FIELD = 34;
  UDAT_AM_PM_MIDNIGHT_NOON_FIELD = 35;
  UDAT_FLEXIBLE_DAY_PERIOD_FIELD = 36;
  UDAT_TIME_SEPARATOR_FIELD = 37;
  UFIELD_CATEGORY_DATE = 1;
  UFIELD_CATEGORY_NUMBER = 2;
  UFIELD_CATEGORY_LIST = 3;
  UFIELD_CATEGORY_RELATIVE_DATETIME = 4;
  UFIELD_CATEGORY_LIST_SPAN = 4099;
  UFIELD_CATEGORY_DATE_INTERVAL_SPAN = 4101;
  UFIELD_CATEGORY_NUMBER_RANGE_SPAN = 4098;
  UNUM_RANGE_COLLAPSE_AUTO = 0;
  UNUM_IDENTITY_FALLBACK_APPROXIMATELY = 2;
  UBRK_CHARACTER = 0;
  UBRK_WORD = 1;
  UBRK_LINE = 2;
  UBRK_SENTENCE = 3;
  UBRK_DONE = -1;
  UBRK_WORD_NONE = 0;
  UBRK_WORD_NUMBER = 100;
  UBRK_WORD_LETTER = 200;
  UBRK_WORD_KANA = 300;
  UBRK_WORD_IDEO = 400;
  UCOL_DEFAULT = -1;
  UCOL_PRIMARY = 0;
  UCOL_SECONDARY = 1;
  UCOL_TERTIARY = 2;
  UCOL_QUATERNARY = 3;
  UCOL_IDENTICAL = 15;
  UCOL_NORMALIZATION_MODE = 4;
  UCOL_STRENGTH = 5;
  UCOL_CASE_FIRST = 2;
  UCOL_CASE_LEVEL = 3;
  UCOL_ALTERNATE_HANDLING = 1;
  UCOL_NUMERIC_COLLATION = 7;
  UCOL_OFF = 16;
  UCOL_SHIFTED = 20;
  UCOL_NON_IGNORABLE = 21;
  UCOL_ON = 17;
  UCOL_LOWER_FIRST = 24;
  UCOL_UPPER_FIRST = 25;
  UCOL_LESS = -1;
  UCOL_EQUAL = 0;
  UCOL_GREATER = 1;
  UPLURAL_TYPE_CARDINAL = 0;
  UPLURAL_TYPE_ORDINAL = 1;
  ULISTFMT_TYPE_AND = 0;
  ULISTFMT_TYPE_OR = 1;
  ULISTFMT_TYPE_UNITS = 2;
  ULISTFMT_WIDTH_WIDE = 0;
  ULISTFMT_WIDTH_SHORT = 1;
  ULISTFMT_WIDTH_NARROW = 2;
  ULISTFMT_LITERAL_FIELD = 0;
  ULISTFMT_ELEMENT_FIELD = 1;
  URELDATEFMT_STYLE_LONG = 0;
  URELDATEFMT_STYLE_SHORT = 1;
  URELDATEFMT_STYLE_NARROW = 2;
  UDAT_REL_LITERAL_FIELD = 0;
  UDAT_REL_NUMERIC_FIELD = 1;
  UDAT_RELATIVE_SECONDS = 0;
  UDAT_RELATIVE_MINUTES = 1;
  UDAT_RELATIVE_HOURS = 2;
  UDAT_RELATIVE_DAYS = 3;
  UDAT_RELATIVE_WEEKS = 4;
  UDAT_RELATIVE_MONTHS = 5;
  UDAT_RELATIVE_YEARS = 6;
  UDAT_RELATIVE_QUARTERS = 7;
  UCURR_LONG_NAME = 1;

type
  TICUErrorCode = LongInt;
  TICUCollationResult = LongInt;
  PUChar = PWideChar;
  PPUChar = ^PUChar;
  PLongInt = ^LongInt;
  PByteBool = ^ByteBool;

  TUlocGetDefault = function: PAnsiChar; cdecl;
  TUlocForLanguageTag = function(const ATag: PAnsiChar; ALocaleId: PAnsiChar;
    ALocaleIdCapacity: LongInt; var AParsedLength: LongInt;
    var AStatus: TICUErrorCode): LongInt; cdecl;
  TUlocToLanguageTag = function(const ALocaleId: PAnsiChar; ATag: PAnsiChar;
    ATagCapacity: LongInt; AStrict: ByteBool;
    var AStatus: TICUErrorCode): LongInt; cdecl;
  TUlocGetAvailable = function(AIndex: LongInt): PAnsiChar; cdecl;
  TUlocCountAvailable = function: LongInt; cdecl;
  TUlocAddLikelySubtags = function(const ALocaleId: PAnsiChar; AMaximized: PAnsiChar;
    AMaximizedCapacity: LongInt; var AStatus: TICUErrorCode): LongInt; cdecl;
  TUlocMinimizeSubtags = function(const ALocaleId: PAnsiChar; AMinimized: PAnsiChar;
    AMinimizedCapacity: LongInt; var AStatus: TICUErrorCode): LongInt; cdecl;
  TUlocGetDisplayName = function(const ALocaleId: PAnsiChar; const AInLocaleId: PAnsiChar;
    AResult: PUChar; AMaxResultSize: LongInt;
    var AStatus: TICUErrorCode): LongInt; cdecl;
  TUlocGetDisplayLanguage = function(const ALocaleId: PAnsiChar; const AInLocaleId: PAnsiChar;
    AResult: PUChar; AMaxResultSize: LongInt;
    var AStatus: TICUErrorCode): LongInt; cdecl;
  TUlocGetDisplayScript = function(const ALocaleId: PAnsiChar; const AInLocaleId: PAnsiChar;
    AResult: PUChar; AMaxResultSize: LongInt;
    var AStatus: TICUErrorCode): LongInt; cdecl;
  TUlocGetDisplayCountry = function(const ALocaleId: PAnsiChar; const AInLocaleId: PAnsiChar;
    AResult: PUChar; AMaxResultSize: LongInt;
    var AStatus: TICUErrorCode): LongInt; cdecl;
  TUcurrOpenISOCurrencies = function(ACurrencyType: LongWord;
    var AStatus: TICUErrorCode): Pointer; cdecl;
  TUcurrGetName = function(const ACurrency: PUChar; const ALocale: PAnsiChar;
    ANameStyle: LongInt; AIsChoiceFormat: PByteBool; ALength: PLongInt;
    var AStatus: TICUErrorCode): PUChar; cdecl;
  TUcolOpen = function(const ALocale: PAnsiChar;
    var AStatus: TICUErrorCode): Pointer; cdecl;
  TUcolClose = procedure(ACollator: Pointer); cdecl;
  TUcolStrcoll = function(ACollator: Pointer; const ASource: PUChar;
    ASourceLength: LongInt; const ATarget: PUChar;
    ATargetLength: LongInt): TICUCollationResult; cdecl;
  TUcolSetAttribute = procedure(ACollator: Pointer; AAttr: LongInt;
    AValue: LongInt; var AStatus: TICUErrorCode); cdecl;
  TUcalGetKeywordValuesForLocale = function(const AKey: PAnsiChar;
    const ALocale: PAnsiChar; ACommonlyUsed: ByteBool;
    var AStatus: TICUErrorCode): Pointer; cdecl;
  TUcolGetKeywordValuesForLocale = function(const AKey: PAnsiChar;
    const ALocale: PAnsiChar; ACommonlyUsed: ByteBool;
    var AStatus: TICUErrorCode): Pointer; cdecl;
  TUenumNext = function(AEnumeration: Pointer; AResultLength: PLongInt;
    var AStatus: TICUErrorCode): PAnsiChar; cdecl;
  TUenumClose = procedure(AEnumeration: Pointer); cdecl;
  TUnumOpen = function(AStyle: LongInt; const APattern: PUChar;
    APatternLength: LongInt; const ALocale: PAnsiChar;
    AParseErr: Pointer; var AStatus: TICUErrorCode): Pointer; cdecl;
  TUnumClose = procedure(AFormat: Pointer); cdecl;
  TUnumFormatDouble = function(AFormat: Pointer; ANumber: Double;
    AResult: PUChar; AResultLength: LongInt; APos: Pointer;
    var AStatus: TICUErrorCode): LongInt; cdecl;
  TUnumFormatDoubleForFields = function(AFormat: Pointer; ANumber: Double;
    AResult: PUChar; AResultLength: LongInt; AFposIter: Pointer;
    var AStatus: TICUErrorCode): LongInt; cdecl;
  TUnumSetAttribute = procedure(AFormat: Pointer; AAttr: LongInt;
    ANewValue: LongInt); cdecl;
  TUnumSetDoubleAttribute = procedure(AFormat: Pointer; AAttr: LongInt;
    ANewValue: Double); cdecl;
  TUnumApplyPattern = procedure(AFormat: Pointer; ALocalized: ByteBool;
    const APattern: PUChar; APatternLength: LongInt;
    AParseError: Pointer; var AStatus: TICUErrorCode); cdecl;
  TUnumSetTextAttribute = procedure(AFormat: Pointer; ATag: LongInt;
    const ANewValue: PUChar; ANewValueLength: LongInt;
    var AStatus: TICUErrorCode); cdecl;
  TUnumfOpenForSkeletonAndLocale = function(const ASkeleton: PUChar;
    ASkeletonLength: LongInt; const ALocale: PAnsiChar;
    var AStatus: TICUErrorCode): Pointer; cdecl;
  TUnumfOpenResult = function(var AStatus: TICUErrorCode): Pointer; cdecl;
  TUnumfFormatDouble = procedure(AFormatter: Pointer; AValue: Double;
    AResult: Pointer; var AStatus: TICUErrorCode); cdecl;
  TUnumfFormatDecimal = procedure(AFormatter: Pointer; const AValue: PAnsiChar;
    AValueLength: LongInt; AResult: Pointer; var AStatus: TICUErrorCode); cdecl;
  TUnumfResultToString = function(AResult: Pointer; ABuffer: PUChar;
    ABufferCapacity: LongInt; var AStatus: TICUErrorCode): LongInt; cdecl;
  TUnumfResultAsValue = function(AResult: Pointer;
    var AStatus: TICUErrorCode): Pointer; cdecl;
  TUnumfClose = procedure(AFormatter: Pointer); cdecl;
  TUnumfCloseResult = procedure(AResult: Pointer); cdecl;
  TUdatOpen = function(ATimeStyle: LongInt; ADateStyle: LongInt;
    const ALocale: PAnsiChar; const ATzId: PUChar; ATzIdLength: LongInt;
    const APattern: PUChar; APatternLength: LongInt;
    var AStatus: TICUErrorCode): Pointer; cdecl;
  TUdatClose = procedure(AFormat: Pointer); cdecl;
  TUdatGetCalendar = function(AFormat: Pointer): Pointer; cdecl;
  TUdatSetCalendar = procedure(AFormat: Pointer; const ACalendar: Pointer); cdecl;
  TUcalClone = function(const ACalendar: Pointer; var AStatus: TICUErrorCode): Pointer; cdecl;
  TUcalClose = procedure(ACalendar: Pointer); cdecl;
  TUcalSetGregorianChange = procedure(ACalendar: Pointer; ADate: Double;
    var AStatus: TICUErrorCode); cdecl;
  TUdatFormat = function(AFormat: Pointer; ADateToFormat: Double;
    AResult: PUChar; AResultLength: LongInt; APosition: Pointer;
    var AStatus: TICUErrorCode): LongInt; cdecl;
  TUdatFormatForFields = function(AFormat: Pointer; ADateToFormat: Double;
    AResult: PUChar; AResultLength: LongInt; AFposIter: Pointer;
    var AStatus: TICUErrorCode): LongInt; cdecl;
  TUdatpgOpen = function(const ALocale: PAnsiChar;
    var AStatus: TICUErrorCode): Pointer; cdecl;
  TUdatpgClose = procedure(APatternGenerator: Pointer); cdecl;
  TUdatpgGetBestPattern = function(APatternGenerator: Pointer;
    const ASkeleton: PUChar; ASkeletonLength: LongInt;
    ABestPattern: PUChar; ABestPatternCapacity: LongInt;
    var AStatus: TICUErrorCode): LongInt; cdecl;
  TUFieldPosIterOpen = function(var AStatus: TICUErrorCode): Pointer; cdecl;
  TUFieldPosIterClose = procedure(AIterator: Pointer); cdecl;
  TUFieldPosIterNext = function(AIterator: Pointer; ABeginIndex, AEndIndex: PLongInt): LongInt; cdecl;
  TUdtitvfmtOpen = function(const ALocale: PAnsiChar;
    const ASkeleton: PUChar; ASkeletonLength: LongInt;
    const ATzId: PUChar; ATzIdLength: LongInt;
    var AStatus: TICUErrorCode): Pointer; cdecl;
  TUdtitvfmtClose = procedure(AFormatter: Pointer); cdecl;
  TUdtitvfmtFormat = function(AFormatter: Pointer; AFromDate, AToDate: Double;
    AResult: PUChar; AResultCapacity: LongInt; APosition: Pointer;
    var AStatus: TICUErrorCode): LongInt; cdecl;
  TUdtitvfmtOpenResult = function(var AStatus: TICUErrorCode): Pointer; cdecl;
  TUdtitvfmtFormatCalendarToResult = procedure(AFormatter: Pointer;
    AFromCalendar, AToCalendar: Pointer; AResult: Pointer;
    var AStatus: TICUErrorCode); cdecl;
  TUcalOpen = function(const AZoneId: PUChar; AZoneIdLength: LongInt;
    const ALocale: PAnsiChar; ACalendarType: LongInt;
    var AStatus: TICUErrorCode): Pointer; cdecl;
  TUcalSetMillis = procedure(ACalendar: Pointer; ADate: Double;
    var AStatus: TICUErrorCode); cdecl;
  TUcalGet = function(const ACalendar: Pointer; AField: LongInt;
    var AStatus: TICUErrorCode): LongInt; cdecl;
  TUcalGetType = function(const ACalendar: Pointer;
    var AStatus: TICUErrorCode): PAnsiChar; cdecl;
  TUdatCountSymbols = function(const AFormat: Pointer; AType: LongInt): LongInt; cdecl;
  TUdatToPattern = function(const AFormat: Pointer; ALocalized: ShortInt;
    AResult: PUChar; AResultLength: LongInt; var AStatus: TICUErrorCode): LongInt; cdecl;
  TUdatGetSymbols = function(const AFormat: Pointer; AType, AIndex: LongInt;
    AResult: PUChar; AResultLength: LongInt; var AStatus: TICUErrorCode): LongInt; cdecl;
  TUdtitvfmtFormatToResult = procedure(AFormatter: Pointer; AFromDate, AToDate: Double;
    AResult: Pointer; var AStatus: TICUErrorCode); cdecl;
  TUdtitvfmtResultAsValue = function(AResult: Pointer; var AStatus: TICUErrorCode): Pointer; cdecl;
  TUdtitvfmtCloseResult = procedure(AResult: Pointer); cdecl;
  TUcfposOpen = function(var AStatus: TICUErrorCode): Pointer; cdecl;
  TUcfposClose = procedure(APosition: Pointer); cdecl;
  TUcfposGetCategory = function(APosition: Pointer; var AStatus: TICUErrorCode): LongInt; cdecl;
  TUcfposGetField = function(APosition: Pointer; var AStatus: TICUErrorCode): LongInt; cdecl;
  TUcfposGetIndexes = procedure(APosition: Pointer; AStart, ALimit: PLongInt;
    var AStatus: TICUErrorCode); cdecl;
  TUfmtvalGetString = function(AFormattedValue: Pointer; ALength: PLongInt;
    var AStatus: TICUErrorCode): PUChar; cdecl;
  TUfmtvalNextPosition = function(AFormattedValue, APosition: Pointer;
    var AStatus: TICUErrorCode): ByteBool; cdecl;
  TUnumrfOpenForSkeletonWithCollapseAndIdentityFallback = function(
    const ASkeleton: PUChar; ASkeletonLength: LongInt; ACollapse: LongInt;
    AIdentityFallback: LongInt; const ALocale: PAnsiChar; AParseError: Pointer;
    var AStatus: TICUErrorCode): Pointer; cdecl;
  TUnumrfOpenResult = function(var AStatus: TICUErrorCode): Pointer; cdecl;
  TUnumrfFormatDoubleRange = procedure(AFormatter: Pointer; AFirst, ASecond: Double;
    AResult: Pointer; var AStatus: TICUErrorCode); cdecl;
  TUnumrfFormatDecimalRange = procedure(AFormatter: Pointer; const AFirst: PAnsiChar;
    AFirstLength: LongInt; const ASecond: PAnsiChar; ASecondLength: LongInt;
    AResult: Pointer; var AStatus: TICUErrorCode); cdecl;
  TUnumrfResultAsValue = function(AResult: Pointer; var AStatus: TICUErrorCode): Pointer; cdecl;
  TUnumrfClose = procedure(AFormatter: Pointer); cdecl;
  TUnumrfCloseResult = procedure(AResult: Pointer); cdecl;
  TUplrulesOpen = function(const ALocale: PAnsiChar;
    var AStatus: TICUErrorCode): Pointer; cdecl;
  TUplrulesOpenForType = function(const ALocale: PAnsiChar; APluralType: LongInt;
    var AStatus: TICUErrorCode): Pointer; cdecl;
  TUplrulesClose = procedure(ARules: Pointer); cdecl;
  TUplrulesSelect = function(ARules: Pointer; ANumber: Double;
    AKeyword: PUChar; ACapacity: LongInt;
    var AStatus: TICUErrorCode): LongInt; cdecl;
  TUplrulesSelectFormatted = function(ARules: Pointer; const ANumber: Pointer;
    AKeyword: PUChar; ACapacity: LongInt;
    var AStatus: TICUErrorCode): LongInt; cdecl;
  TUplrulesGetKeywords = function(ARules: Pointer;
    var AStatus: TICUErrorCode): Pointer; cdecl;
  TUbrkOpen = function(AType: LongInt; const ALocale: PAnsiChar;
    const AText: PUChar; ATextLength: LongInt;
    var AStatus: TICUErrorCode): Pointer; cdecl;
  TUbrkClose = procedure(ABi: Pointer); cdecl;
  TUbrkNext = function(ABi: Pointer): LongInt; cdecl;
  TUbrkGetRuleStatus = function(ABi: Pointer): LongInt; cdecl;
  TUbrkSetText = procedure(ABi: Pointer; const AText: PUChar;
    ATextLength: LongInt; var AStatus: TICUErrorCode); cdecl;
  TUlistfmtOpenForType = function(const ALocale: PAnsiChar;
    AType: LongInt; AWidth: LongInt;
    var AStatus: TICUErrorCode): Pointer; cdecl;
  TUlistfmtClose = procedure(AListfmt: Pointer); cdecl;
  TUlistfmtFormat = function(AListfmt: Pointer;
    const AStrings: PPUChar; const AStringLengths: PLongInt;
    AStringCount: LongInt; AResult: PUChar; AResultCapacity: LongInt;
    var AStatus: TICUErrorCode): LongInt; cdecl;
  TUlistfmtOpenResult = function(var AStatus: TICUErrorCode): Pointer; cdecl;
  TUlistfmtCloseResult = procedure(AResult: Pointer); cdecl;
  TUlistfmtFormatStringsToResult = procedure(AListfmt: Pointer;
    const AStrings: PPUChar; const AStringLengths: PLongInt;
    AStringCount: LongInt; AResult: Pointer; var AStatus: TICUErrorCode); cdecl;
  TUlistfmtResultAsValue = function(AResult: Pointer;
    var AStatus: TICUErrorCode): Pointer; cdecl;
  TUreldatefmtOpen = function(const ALocale: PAnsiChar;
    ANfToAdopt: Pointer; AWidth: LongInt; ACapitalizationContext: LongInt;
    var AStatus: TICUErrorCode): Pointer; cdecl;
  TUreldatefmtClose = procedure(AReldatefmt: Pointer); cdecl;
  TUreldatefmtFormatNumeric = function(AReldatefmt: Pointer;
    AOffset: Double; ADirection: LongInt;
    AResult: PUChar; AResultCapacity: LongInt;
    var AStatus: TICUErrorCode): LongInt; cdecl;
  TUreldatefmtFormat = function(AReldatefmt: Pointer;
    AOffset: Double; ADirection: LongInt;
    AResult: PUChar; AResultCapacity: LongInt;
    var AStatus: TICUErrorCode): LongInt; cdecl;
  TUreldatefmtOpenResult = function(var AStatus: TICUErrorCode): Pointer; cdecl;
  TUreldatefmtCloseResult = procedure(AResult: Pointer); cdecl;
  TUreldatefmtFormatNumericToResult = procedure(AReldatefmt: Pointer;
    AOffset: Double; AUnit: LongInt; AResult: Pointer;
    var AStatus: TICUErrorCode); cdecl;
  TUreldatefmtFormatToResult = procedure(AReldatefmt: Pointer;
    AOffset: Double; AUnit: LongInt; AResult: Pointer;
    var AStatus: TICUErrorCode); cdecl;
  TUreldatefmtResultAsValue = function(AResult: Pointer;
    var AStatus: TICUErrorCode): Pointer; cdecl;
  TUnorm2GetInstance = function(var AStatus: TICUErrorCode): Pointer; cdecl;
  TUnorm2Normalize = function(ANormalizer: Pointer; const ASrc: PUChar;
    ASrcLength: LongInt; ADest: PUChar; ADestCapacity: LongInt;
    var AStatus: TICUErrorCode): LongInt; cdecl;
  TIntlICUFunctions = record
    UlocGetDefault: TUlocGetDefault;
    UlocForLanguageTag: TUlocForLanguageTag;
    UlocToLanguageTag: TUlocToLanguageTag;
    UlocGetAvailable: TUlocGetAvailable;
    UlocCountAvailable: TUlocCountAvailable;
    UlocAddLikelySubtags: TUlocAddLikelySubtags;
    UlocMinimizeSubtags: TUlocMinimizeSubtags;
    UlocGetDisplayName: TUlocGetDisplayName;
    UlocGetDisplayLanguage: TUlocGetDisplayLanguage;
    UlocGetDisplayScript: TUlocGetDisplayScript;
    UlocGetDisplayCountry: TUlocGetDisplayCountry;
    UcurrGetName: TUcurrGetName;
    UcurrOpenISOCurrencies: TUcurrOpenISOCurrencies;
    UcolOpen: TUcolOpen;
    UcolClose: TUcolClose;
    UcolStrcoll: TUcolStrcoll;
    UcolSetAttribute: TUcolSetAttribute;
    UcalGetKeywordValuesForLocale: TUcalGetKeywordValuesForLocale;
    UcolGetKeywordValuesForLocale: TUcolGetKeywordValuesForLocale;
    UenumNext: TUenumNext;
    UenumClose: TUenumClose;
    UnumOpen: TUnumOpen;
    UnumClose: TUnumClose;
    UnumFormatDouble: TUnumFormatDouble;
    UnumFormatDoubleForFields: TUnumFormatDoubleForFields;
    UnumSetAttribute: TUnumSetAttribute;
    UnumSetDoubleAttribute: TUnumSetDoubleAttribute;
    UnumApplyPattern: TUnumApplyPattern;
    UnumSetTextAttribute: TUnumSetTextAttribute;
    UnumfOpenForSkeletonAndLocale: TUnumfOpenForSkeletonAndLocale;
    UnumfOpenResult: TUnumfOpenResult;
    UnumfFormatDouble: TUnumfFormatDouble;
    UnumfFormatDecimal: TUnumfFormatDecimal;
    UnumfResultToString: TUnumfResultToString;
    UnumfResultAsValue: TUnumfResultAsValue;
    UnumfClose: TUnumfClose;
    UnumfCloseResult: TUnumfCloseResult;
    UdatOpen: TUdatOpen;
    UdatGetCalendar: TUdatGetCalendar;
    UdatSetCalendar: TUdatSetCalendar;
    UcalClone: TUcalClone;
    UcalClose: TUcalClose;
    UcalSetGregorianChange: TUcalSetGregorianChange;
    UdatClose: TUdatClose;
    UdatFormat: TUdatFormat;
    UdatFormatForFields: TUdatFormatForFields;
    UdatpgOpen: TUdatpgOpen;
    UdatpgClose: TUdatpgClose;
    UdatpgGetBestPattern: TUdatpgGetBestPattern;
    UfieldpositerOpen: TUFieldPosIterOpen;
    UfieldpositerClose: TUFieldPosIterClose;
    UfieldpositerNext: TUFieldPosIterNext;
    UdtitvfmtOpen: TUdtitvfmtOpen;
    UdtitvfmtClose: TUdtitvfmtClose;
    UdtitvfmtFormat: TUdtitvfmtFormat;
    UdtitvfmtOpenResult: TUdtitvfmtOpenResult;
    UdtitvfmtFormatToResult: TUdtitvfmtFormatToResult;
    UdtitvfmtFormatCalendarToResult: TUdtitvfmtFormatCalendarToResult;
    UcalOpen: TUcalOpen;
    UcalSetMillis: TUcalSetMillis;
    UcalGet: TUcalGet;
    UcalGetType: TUcalGetType;
    UdatCountSymbols: TUdatCountSymbols;
    UdatToPattern: TUdatToPattern;
    UdatGetSymbols: TUdatGetSymbols;
    UdtitvfmtResultAsValue: TUdtitvfmtResultAsValue;
    UdtitvfmtCloseResult: TUdtitvfmtCloseResult;
    UcfposOpen: TUcfposOpen;
    UcfposClose: TUcfposClose;
    UcfposGetCategory: TUcfposGetCategory;
    UcfposGetField: TUcfposGetField;
    UcfposGetIndexes: TUcfposGetIndexes;
    UfmtvalGetString: TUfmtvalGetString;
    UfmtvalNextPosition: TUfmtvalNextPosition;
    UnumrfOpenForSkeletonWithCollapseAndIdentityFallback: TUnumrfOpenForSkeletonWithCollapseAndIdentityFallback;
    UnumrfOpenResult: TUnumrfOpenResult;
    UnumrfFormatDoubleRange: TUnumrfFormatDoubleRange;
    UnumrfFormatDecimalRange: TUnumrfFormatDecimalRange;
    UnumrfResultAsValue: TUnumrfResultAsValue;
    UnumrfClose: TUnumrfClose;
    UnumrfCloseResult: TUnumrfCloseResult;
    UplrulesOpen: TUplrulesOpen;
    UplrulesOpenForType: TUplrulesOpenForType;
    UplrulesClose: TUplrulesClose;
    UplrulesSelect: TUplrulesSelect;
    UplrulesSelectFormatted: TUplrulesSelectFormatted;
    UplrulesGetKeywords: TUplrulesGetKeywords;
    UbrkOpen: TUbrkOpen;
    UbrkClose: TUbrkClose;
    UbrkNext: TUbrkNext;
    UbrkGetRuleStatus: TUbrkGetRuleStatus;
    UbrkSetText: TUbrkSetText;
    UlistfmtOpenForType: TUlistfmtOpenForType;
    UlistfmtClose: TUlistfmtClose;
    UlistfmtFormat: TUlistfmtFormat;
    UlistfmtOpenResult: TUlistfmtOpenResult;
    UlistfmtCloseResult: TUlistfmtCloseResult;
    UlistfmtFormatStringsToResult: TUlistfmtFormatStringsToResult;
    UlistfmtResultAsValue: TUlistfmtResultAsValue;
    UreldatefmtOpen: TUreldatefmtOpen;
    UreldatefmtClose: TUreldatefmtClose;
    UreldatefmtFormatNumeric: TUreldatefmtFormatNumeric;
    UreldatefmtFormat: TUreldatefmtFormat;
    UreldatefmtOpenResult: TUreldatefmtOpenResult;
    UreldatefmtCloseResult: TUreldatefmtCloseResult;
    UreldatefmtFormatNumericToResult: TUreldatefmtFormatNumericToResult;
    UreldatefmtFormatToResult: TUreldatefmtFormatToResult;
    UreldatefmtResultAsValue: TUreldatefmtResultAsValue;
    Unorm2GetNFCInstance: TUnorm2GetInstance;
    Unorm2GetNFDInstance: TUnorm2GetInstance;
    Unorm2GetNFKCInstance: TUnorm2GetInstance;
    Unorm2GetNFKDInstance: TUnorm2GetInstance;
    Unorm2Normalize: TUnorm2Normalize;
  end;

  TICUFieldSpan = record
    Category: Integer;
    Field: Integer;
    StartIndex: Integer;
    EndIndex: Integer;
  end;
  TICUFieldSpanArray = array of TICUFieldSpan;
  TIndexArray = array of Integer;
  TSortKeyArray = array of Int64;
  TICUFieldTypeMapper = function(AField: Integer): string;
  TICUClose = procedure(AHandle: Pointer); cdecl;

var
  IntlFunctions: TIntlICUFunctions;
  IntlLoadAttempted: Boolean;
  IntlLoadSucceeded: Boolean;
  IntlInitLock: TGocciaCriticalSection;
  // Whether the loaded ICU lacks some of the iso8601 calendar's era or month
  // names. Decided once, under IntlInitLock; see ICUISO8601NamesMissing.
  IntlISO8601NamesProbed: Boolean;
  IntlISO8601NamesMissing: Boolean;

const
  DATE_TIME_FORMATTER_CACHE_SIZE = 8;

type
  TCachedDateTimeFormatter = record
    Key: string;
    Formatter: TIntlDateTimeFormatter;
  end;

threadvar
  { the formatters TryAcquireDateTimeFormatter keeps, each for its locale and
    options, and the slot the next one takes; each thread closes its own when
    it ends (CloseCachedDateTimeFormatters) }
  { thread-owned: ICU formatters, which hold no engine memory and format alike
    for every engine, so the engines of a thread share the eight }
  DateTimeFormatterCache: array[0..DATE_TIME_FORMATTER_CACHE_SIZE - 1] of
    TCachedDateTimeFormatter;
  { thread-owned: DateTimeFormatterCache's next slot }
  DateTimeFormatterCacheNext: Integer;
  { thread-owned: the last numbering system ICUHasNumberingSystem was asked for;
    cleared with the cache above }
  LastNumberingSystem: string;
  { thread-owned: the answer for LastNumberingSystem }
  LastNumberingSystemKnown: Boolean;

function ICUSucceeded(const AStatus: TICUErrorCode): Boolean;
begin
  Result := AStatus <= ICU_SUCCESS;
end;

{ Whether ICU opened AHandle. ICU can return an object together with an error,
  as unumf_openForSkeletonAndLocale does: that object is closed here. }
function ICUOpened(const AStatus: TICUErrorCode; var AHandle: Pointer;
  const AClose: TICUClose): Boolean;
begin
  Result := ICUSucceeded(AStatus) and Assigned(AHandle);
  if not Result and Assigned(AHandle) then
  begin
    AClose(AHandle);
    AHandle := nil;
  end;
end;

function TryEncodeASCIIBytes(const AText: string;
  out ABytes: TBytes): Boolean;
var
  I: Integer;
begin
  SetLength(ABytes, Length(AText) + 1);
  for I := 1 to Length(AText) do
  begin
    if Ord(AText[I]) > $7F then
    begin
      SetLength(ABytes, 0);
      Exit(False);
    end;
    ABytes[I - 1] := Byte(Ord(AText[I]));
  end;
  ABytes[Length(AText)] := 0;
  Result := True;
end;

function BytePointer(const ABytes: TBytes): PAnsiChar; {$IFDEF FPC}inline;{$ENDIF}
begin
  if Length(ABytes) = 0 then
    Result := nil
  else
    Result := PAnsiChar(@ABytes[0]);
end;

function DecodeASCIIBytes(const ABytes: PAnsiChar;
  const ALength: Integer): string;
var
  I: Integer;
begin
  if (not Assigned(ABytes)) or (ALength <= 0) then
    Exit('');
  SetLength(Result, ALength);
  for I := 0 to ALength - 1 do
    Result[I + 1] := Char(Ord(ABytes[I]));
end;

function DecodeASCIIZ(const ABytes: PAnsiChar): string;
begin
  if not Assigned(ABytes) then
    Exit('');
  Result := DecodeASCIIBytes(ABytes, StrLen(ABytes));
end;

function ResolveSymbol(const AHandle: TLibHandle; const AName: string): Pointer;
begin
  Result := ICUGetProcAddress(AName);
end;

function TryLoadIntlFunctions(const AHandle: TLibHandle): Boolean;
var
  F: TIntlICUFunctions;
  S: Pointer;
begin
  Result := False;
  FillChar(F, SizeOf(F), 0);

  S := ResolveSymbol(AHandle, 'uloc_forLanguageTag');
  if not Assigned(S) then Exit;
  F.UlocForLanguageTag := TUlocForLanguageTag(S);

  S := ResolveSymbol(AHandle, 'uloc_toLanguageTag');
  if not Assigned(S) then Exit;
  F.UlocToLanguageTag := TUlocToLanguageTag(S);

  S := ResolveSymbol(AHandle, 'uloc_getAvailable');
  if not Assigned(S) then Exit;
  F.UlocGetAvailable := TUlocGetAvailable(S);

  S := ResolveSymbol(AHandle, 'uloc_countAvailable');
  if not Assigned(S) then Exit;
  F.UlocCountAvailable := TUlocCountAvailable(S);

  S := ResolveSymbol(AHandle, 'uloc_addLikelySubtags');
  if not Assigned(S) then Exit;
  F.UlocAddLikelySubtags := TUlocAddLikelySubtags(S);

  S := ResolveSymbol(AHandle, 'uloc_minimizeSubtags');
  if not Assigned(S) then Exit;
  F.UlocMinimizeSubtags := TUlocMinimizeSubtags(S);

  S := ResolveSymbol(AHandle, 'uloc_getDisplayName');
  if not Assigned(S) then Exit;
  F.UlocGetDisplayName := TUlocGetDisplayName(S);

  S := ResolveSymbol(AHandle, 'uloc_getDisplayLanguage');
  if not Assigned(S) then Exit;
  F.UlocGetDisplayLanguage := TUlocGetDisplayLanguage(S);

  S := ResolveSymbol(AHandle, 'uloc_getDisplayScript');
  if not Assigned(S) then Exit;
  F.UlocGetDisplayScript := TUlocGetDisplayScript(S);

  S := ResolveSymbol(AHandle, 'uloc_getDisplayCountry');
  if not Assigned(S) then Exit;
  F.UlocGetDisplayCountry := TUlocGetDisplayCountry(S);

  S := ResolveSymbol(AHandle, 'ucurr_getName');
  if not Assigned(S) then Exit;
  F.UcurrGetName := TUcurrGetName(S);
  // optional: Intl.supportedValuesOf("currency") adds the codes it lists
  S := ResolveSymbol(AHandle, 'ucurr_openISOCurrencies');
  if Assigned(S) then F.UcurrOpenISOCurrencies := TUcurrOpenISOCurrencies(S);

  S := ResolveSymbol(AHandle, 'ucol_open');
  if not Assigned(S) then Exit;
  F.UcolOpen := TUcolOpen(S);

  S := ResolveSymbol(AHandle, 'ucol_close');
  if not Assigned(S) then Exit;
  F.UcolClose := TUcolClose(S);

  S := ResolveSymbol(AHandle, 'ucol_strcoll');
  if not Assigned(S) then Exit;
  F.UcolStrcoll := TUcolStrcoll(S);

  S := ResolveSymbol(AHandle, 'ucol_setAttribute');
  if not Assigned(S) then Exit;
  F.UcolSetAttribute := TUcolSetAttribute(S);

  S := ResolveSymbol(AHandle, 'ucal_getKeywordValuesForLocale');
  if Assigned(S) then F.UcalGetKeywordValuesForLocale := TUcalGetKeywordValuesForLocale(S);

  S := ResolveSymbol(AHandle, 'ucol_getKeywordValuesForLocale');
  if Assigned(S) then F.UcolGetKeywordValuesForLocale := TUcolGetKeywordValuesForLocale(S);

  S := ResolveSymbol(AHandle, 'uenum_next');
  if Assigned(S) then F.UenumNext := TUenumNext(S);

  S := ResolveSymbol(AHandle, 'uenum_close');
  if Assigned(S) then F.UenumClose := TUenumClose(S);

  S := ResolveSymbol(AHandle, 'unum_open');
  if not Assigned(S) then Exit;
  F.UnumOpen := TUnumOpen(S);

  S := ResolveSymbol(AHandle, 'unum_close');
  if not Assigned(S) then Exit;
  F.UnumClose := TUnumClose(S);

  S := ResolveSymbol(AHandle, 'unum_formatDouble');
  if not Assigned(S) then Exit;
  F.UnumFormatDouble := TUnumFormatDouble(S);

  S := ResolveSymbol(AHandle, 'udat_open');
  if not Assigned(S) then Exit;
  F.UdatOpen := TUdatOpen(S);

  S := ResolveSymbol(AHandle, 'udat_close');
  if not Assigned(S) then Exit;
  F.UdatClose := TUdatClose(S);

  // optional: the proleptic Gregorian calendar ECMA-402 requires
  S := ResolveSymbol(AHandle, 'udat_getCalendar');
  if Assigned(S) then F.UdatGetCalendar := TUdatGetCalendar(S);
  S := ResolveSymbol(AHandle, 'udat_setCalendar');
  if Assigned(S) then F.UdatSetCalendar := TUdatSetCalendar(S);
  S := ResolveSymbol(AHandle, 'ucal_clone');
  if Assigned(S) then F.UcalClone := TUcalClone(S);
  S := ResolveSymbol(AHandle, 'ucal_close');
  if Assigned(S) then F.UcalClose := TUcalClose(S);
  S := ResolveSymbol(AHandle, 'ucal_setGregorianChange');
  if Assigned(S) then F.UcalSetGregorianChange := TUcalSetGregorianChange(S);

  S := ResolveSymbol(AHandle, 'udat_format');
  if not Assigned(S) then Exit;
  F.UdatFormat := TUdatFormat(S);

  S := ResolveSymbol(AHandle, 'uloc_getDefault');
  if Assigned(S) then F.UlocGetDefault := TUlocGetDefault(S);

  S := ResolveSymbol(AHandle, 'unum_setAttribute');
  if Assigned(S) then F.UnumSetAttribute := TUnumSetAttribute(S);
  S := ResolveSymbol(AHandle, 'unum_setDoubleAttribute');
  if Assigned(S) then F.UnumSetDoubleAttribute := TUnumSetDoubleAttribute(S);
  S := ResolveSymbol(AHandle, 'unum_applyPattern');
  if Assigned(S) then F.UnumApplyPattern := TUnumApplyPattern(S);
  S := ResolveSymbol(AHandle, 'unum_setTextAttribute');
  if Assigned(S) then F.UnumSetTextAttribute := TUnumSetTextAttribute(S);
  S := ResolveSymbol(AHandle, 'unum_formatDoubleForFields');
  if Assigned(S) then F.UnumFormatDoubleForFields := TUnumFormatDoubleForFields(S);
  S := ResolveSymbol(AHandle, 'unumf_openForSkeletonAndLocale');
  if Assigned(S) then F.UnumfOpenForSkeletonAndLocale := TUnumfOpenForSkeletonAndLocale(S);
  S := ResolveSymbol(AHandle, 'unumf_openResult');
  if Assigned(S) then F.UnumfOpenResult := TUnumfOpenResult(S);
  S := ResolveSymbol(AHandle, 'unumf_formatDouble');
  if Assigned(S) then F.UnumfFormatDouble := TUnumfFormatDouble(S);
  S := ResolveSymbol(AHandle, 'unumf_formatDecimal');
  if Assigned(S) then F.UnumfFormatDecimal := TUnumfFormatDecimal(S);
  S := ResolveSymbol(AHandle, 'unumf_resultToString');
  if Assigned(S) then F.UnumfResultToString := TUnumfResultToString(S);
  S := ResolveSymbol(AHandle, 'unumf_resultAsValue');
  if Assigned(S) then F.UnumfResultAsValue := TUnumfResultAsValue(S);
  S := ResolveSymbol(AHandle, 'unumf_close');
  if Assigned(S) then F.UnumfClose := TUnumfClose(S);
  S := ResolveSymbol(AHandle, 'unumf_closeResult');
  if Assigned(S) then F.UnumfCloseResult := TUnumfCloseResult(S);
  S := ResolveSymbol(AHandle, 'udat_formatForFields');
  if Assigned(S) then F.UdatFormatForFields := TUdatFormatForFields(S);
  S := ResolveSymbol(AHandle, 'udatpg_open');
  if Assigned(S) then F.UdatpgOpen := TUdatpgOpen(S);
  S := ResolveSymbol(AHandle, 'udatpg_close');
  if Assigned(S) then F.UdatpgClose := TUdatpgClose(S);
  S := ResolveSymbol(AHandle, 'udatpg_getBestPattern');
  if Assigned(S) then F.UdatpgGetBestPattern := TUdatpgGetBestPattern(S);
  S := ResolveSymbol(AHandle, 'ufieldpositer_open');
  if Assigned(S) then F.UfieldpositerOpen := TUFieldPosIterOpen(S);
  S := ResolveSymbol(AHandle, 'ufieldpositer_close');
  if Assigned(S) then F.UfieldpositerClose := TUFieldPosIterClose(S);
  S := ResolveSymbol(AHandle, 'ufieldpositer_next');
  if Assigned(S) then F.UfieldpositerNext := TUFieldPosIterNext(S);
  S := ResolveSymbol(AHandle, 'udtitvfmt_open');
  if Assigned(S) then F.UdtitvfmtOpen := TUdtitvfmtOpen(S);
  S := ResolveSymbol(AHandle, 'udtitvfmt_close');
  if Assigned(S) then F.UdtitvfmtClose := TUdtitvfmtClose(S);
  S := ResolveSymbol(AHandle, 'udtitvfmt_format');
  if Assigned(S) then F.UdtitvfmtFormat := TUdtitvfmtFormat(S);
  S := ResolveSymbol(AHandle, 'udtitvfmt_openResult');
  if Assigned(S) then F.UdtitvfmtOpenResult := TUdtitvfmtOpenResult(S);
  S := ResolveSymbol(AHandle, 'udtitvfmt_formatToResult');
  if Assigned(S) then F.UdtitvfmtFormatToResult := TUdtitvfmtFormatToResult(S);
  // optional (ICU 67+): ranges of calendars, made proleptic Gregorian
  S := ResolveSymbol(AHandle, 'udtitvfmt_formatCalendarToResult');
  if Assigned(S) then F.UdtitvfmtFormatCalendarToResult := TUdtitvfmtFormatCalendarToResult(S);
  S := ResolveSymbol(AHandle, 'ucal_open');
  if Assigned(S) then F.UcalOpen := TUcalOpen(S);
  S := ResolveSymbol(AHandle, 'ucal_setMillis');
  if Assigned(S) then F.UcalSetMillis := TUcalSetMillis(S);
  // optional: eras where ICU and CLDR differ (ApplyCLDREras)
  S := ResolveSymbol(AHandle, 'ucal_get');
  if Assigned(S) then F.UcalGet := TUcalGet(S);
  S := ResolveSymbol(AHandle, 'ucal_getType');
  if Assigned(S) then F.UcalGetType := TUcalGetType(S);
  S := ResolveSymbol(AHandle, 'udat_countSymbols');
  if Assigned(S) then F.UdatCountSymbols := TUdatCountSymbols(S);
  S := ResolveSymbol(AHandle, 'udat_toPattern');
  if Assigned(S) then F.UdatToPattern := TUdatToPattern(S);
  S := ResolveSymbol(AHandle, 'udat_getSymbols');
  if Assigned(S) then F.UdatGetSymbols := TUdatGetSymbols(S);
  S := ResolveSymbol(AHandle, 'udtitvfmt_resultAsValue');
  if Assigned(S) then F.UdtitvfmtResultAsValue := TUdtitvfmtResultAsValue(S);
  S := ResolveSymbol(AHandle, 'udtitvfmt_closeResult');
  if Assigned(S) then F.UdtitvfmtCloseResult := TUdtitvfmtCloseResult(S);
  S := ResolveSymbol(AHandle, 'ucfpos_open');
  if Assigned(S) then F.UcfposOpen := TUcfposOpen(S);
  S := ResolveSymbol(AHandle, 'ucfpos_close');
  if Assigned(S) then F.UcfposClose := TUcfposClose(S);
  S := ResolveSymbol(AHandle, 'ucfpos_getCategory');
  if Assigned(S) then F.UcfposGetCategory := TUcfposGetCategory(S);
  S := ResolveSymbol(AHandle, 'ucfpos_getField');
  if Assigned(S) then F.UcfposGetField := TUcfposGetField(S);
  S := ResolveSymbol(AHandle, 'ucfpos_getIndexes');
  if Assigned(S) then F.UcfposGetIndexes := TUcfposGetIndexes(S);
  S := ResolveSymbol(AHandle, 'ufmtval_getString');
  if Assigned(S) then F.UfmtvalGetString := TUfmtvalGetString(S);
  S := ResolveSymbol(AHandle, 'ufmtval_nextPosition');
  if Assigned(S) then F.UfmtvalNextPosition := TUfmtvalNextPosition(S);
  S := ResolveSymbol(AHandle, 'unumrf_openForSkeletonWithCollapseAndIdentityFallback');
  if Assigned(S) then
    F.UnumrfOpenForSkeletonWithCollapseAndIdentityFallback :=
      TUnumrfOpenForSkeletonWithCollapseAndIdentityFallback(S);
  S := ResolveSymbol(AHandle, 'unumrf_openResult');
  if Assigned(S) then F.UnumrfOpenResult := TUnumrfOpenResult(S);
  S := ResolveSymbol(AHandle, 'unumrf_formatDoubleRange');
  if Assigned(S) then F.UnumrfFormatDoubleRange := TUnumrfFormatDoubleRange(S);
  S := ResolveSymbol(AHandle, 'unumrf_formatDecimalRange');
  if Assigned(S) then F.UnumrfFormatDecimalRange := TUnumrfFormatDecimalRange(S);
  S := ResolveSymbol(AHandle, 'unumrf_resultAsValue');
  if Assigned(S) then F.UnumrfResultAsValue := TUnumrfResultAsValue(S);
  S := ResolveSymbol(AHandle, 'unumrf_close');
  if Assigned(S) then F.UnumrfClose := TUnumrfClose(S);
  S := ResolveSymbol(AHandle, 'unumrf_closeResult');
  if Assigned(S) then F.UnumrfCloseResult := TUnumrfCloseResult(S);
  S := ResolveSymbol(AHandle, 'uplrules_open');
  if Assigned(S) then F.UplrulesOpen := TUplrulesOpen(S);
  S := ResolveSymbol(AHandle, 'uplrules_openForType');
  if Assigned(S) then F.UplrulesOpenForType := TUplrulesOpenForType(S);
  S := ResolveSymbol(AHandle, 'uplrules_close');
  if Assigned(S) then F.UplrulesClose := TUplrulesClose(S);
  S := ResolveSymbol(AHandle, 'uplrules_select');
  if Assigned(S) then F.UplrulesSelect := TUplrulesSelect(S);
  S := ResolveSymbol(AHandle, 'uplrules_selectFormatted');
  if Assigned(S) then F.UplrulesSelectFormatted := TUplrulesSelectFormatted(S);
  S := ResolveSymbol(AHandle, 'uplrules_getKeywords');
  if Assigned(S) then F.UplrulesGetKeywords := TUplrulesGetKeywords(S);
  S := ResolveSymbol(AHandle, 'ubrk_open');
  if Assigned(S) then F.UbrkOpen := TUbrkOpen(S);
  S := ResolveSymbol(AHandle, 'ubrk_close');
  if Assigned(S) then F.UbrkClose := TUbrkClose(S);
  S := ResolveSymbol(AHandle, 'ubrk_next');
  if Assigned(S) then F.UbrkNext := TUbrkNext(S);
  S := ResolveSymbol(AHandle, 'ubrk_getRuleStatus');
  if Assigned(S) then F.UbrkGetRuleStatus := TUbrkGetRuleStatus(S);
  S := ResolveSymbol(AHandle, 'ubrk_setText');
  if Assigned(S) then F.UbrkSetText := TUbrkSetText(S);
  S := ResolveSymbol(AHandle, 'ulistfmt_openForType');
  if Assigned(S) then F.UlistfmtOpenForType := TUlistfmtOpenForType(S);
  S := ResolveSymbol(AHandle, 'ulistfmt_close');
  if Assigned(S) then F.UlistfmtClose := TUlistfmtClose(S);
  S := ResolveSymbol(AHandle, 'ulistfmt_format');
  if Assigned(S) then F.UlistfmtFormat := TUlistfmtFormat(S);
  S := ResolveSymbol(AHandle, 'ulistfmt_openResult');
  if Assigned(S) then F.UlistfmtOpenResult := TUlistfmtOpenResult(S);
  S := ResolveSymbol(AHandle, 'ulistfmt_closeResult');
  if Assigned(S) then F.UlistfmtCloseResult := TUlistfmtCloseResult(S);
  S := ResolveSymbol(AHandle, 'ulistfmt_formatStringsToResult');
  if Assigned(S) then F.UlistfmtFormatStringsToResult := TUlistfmtFormatStringsToResult(S);
  S := ResolveSymbol(AHandle, 'ulistfmt_resultAsValue');
  if Assigned(S) then F.UlistfmtResultAsValue := TUlistfmtResultAsValue(S);
  S := ResolveSymbol(AHandle, 'ureldatefmt_open');
  if Assigned(S) then F.UreldatefmtOpen := TUreldatefmtOpen(S);
  S := ResolveSymbol(AHandle, 'ureldatefmt_close');
  if Assigned(S) then F.UreldatefmtClose := TUreldatefmtClose(S);
  S := ResolveSymbol(AHandle, 'ureldatefmt_formatNumeric');
  if Assigned(S) then F.UreldatefmtFormatNumeric := TUreldatefmtFormatNumeric(S);
  S := ResolveSymbol(AHandle, 'ureldatefmt_format');
  if Assigned(S) then F.UreldatefmtFormat := TUreldatefmtFormat(S);
  S := ResolveSymbol(AHandle, 'ureldatefmt_openResult');
  if Assigned(S) then F.UreldatefmtOpenResult := TUreldatefmtOpenResult(S);
  S := ResolveSymbol(AHandle, 'ureldatefmt_closeResult');
  if Assigned(S) then F.UreldatefmtCloseResult := TUreldatefmtCloseResult(S);
  S := ResolveSymbol(AHandle, 'ureldatefmt_formatNumericToResult');
  if Assigned(S) then F.UreldatefmtFormatNumericToResult := TUreldatefmtFormatNumericToResult(S);
  S := ResolveSymbol(AHandle, 'ureldatefmt_formatToResult');
  if Assigned(S) then F.UreldatefmtFormatToResult := TUreldatefmtFormatToResult(S);
  S := ResolveSymbol(AHandle, 'ureldatefmt_resultAsValue');
  if Assigned(S) then F.UreldatefmtResultAsValue := TUreldatefmtResultAsValue(S);
  S := ResolveSymbol(AHandle, 'unorm2_getNFCInstance');
  if Assigned(S) then F.Unorm2GetNFCInstance := TUnorm2GetInstance(S);
  S := ResolveSymbol(AHandle, 'unorm2_getNFDInstance');
  if Assigned(S) then F.Unorm2GetNFDInstance := TUnorm2GetInstance(S);
  S := ResolveSymbol(AHandle, 'unorm2_getNFKCInstance');
  if Assigned(S) then F.Unorm2GetNFKCInstance := TUnorm2GetInstance(S);
  S := ResolveSymbol(AHandle, 'unorm2_getNFKDInstance');
  if Assigned(S) then F.Unorm2GetNFKDInstance := TUnorm2GetInstance(S);
  S := ResolveSymbol(AHandle, 'unorm2_normalize');
  if Assigned(S) then F.Unorm2Normalize := TUnorm2Normalize(S);

  IntlFunctions := F;
  Result := True;
end;

{ IntlLoadAttempted is set only once IntlFunctions is complete, behind a
  write barrier: a thread that sees it without taking the lock reads the whole
  table. Set first, a second worker thread found it while the first was still
  loading, and went on without ICU or with functions not yet assigned. }
function EnsureLoaded: Boolean;
var
  Handle: TLibHandle;
  Succeeded: Boolean;
begin
  if IntlLoadAttempted then
  begin
    ReadBarrier;
    Result := IntlLoadSucceeded;
    Exit;
  end;
  CriticalSectionEnter(IntlInitLock);
  try
    if not IntlLoadAttempted then
    begin
      Succeeded := False;
      if TryGetICULibraryHandle(Handle) then
        Succeeded := TryLoadIntlFunctions(Handle);
      IntlLoadSucceeded := Succeeded;
      WriteBarrier;
      IntlLoadAttempted := True;
    end;
    Result := IntlLoadSucceeded;
  finally
    CriticalSectionLeave(IntlInitLock);
  end;
end;

function IntlICUAvailable: Boolean;
begin
  Result := EnsureLoaded;
end;

function UnicodeToString(const ABuf: array of WideChar; ALen: Integer): string;
var
  U: string;
begin
  if ALen <= 0 then
  begin
    Result := '';
    Exit;
  end;
  SetLength(U, ALen);
  Move(ABuf[0], U[1], ALen * SizeOf(WideChar));
  Result := string(U);
end;

function UnicodePointerToString(AChars: PUChar; ALen: Integer): string;
var
  U: string;
begin
  if (ALen <= 0) or not Assigned(AChars) then
  begin
    Result := '';
    Exit;
  end;
  SetLength(U, ALen);
  Move(AChars^, U[1], ALen * SizeOf(WideChar));
  Result := string(U);
end;

{ AParts has room for one more after ACount }
procedure AddFormatPart(var AParts: TIntlFormatPartArray;
  var ACount: Integer; const APartType, AValue, ASource: string);
begin
  AParts[ACount].PartType := APartType;
  AParts[ACount].Value := AValue;
  AParts[ACount].Source := ASource;
  AParts[ACount].UnitIdentifier := '';
  Inc(ACount);
end;

{ adds the text to the last part when that is of the same type and source }
procedure AppendFormatPart(var AParts: TIntlFormatPartArray;
  var ACount: Integer; const APartType, AValue, ASource: string);
var
  Index: Integer;
begin
  Index := ACount - 1;
  if (Index >= 0) and (AParts[Index].PartType = APartType) and
     (AParts[Index].Source = ASource) then
    AParts[Index].Value := AParts[Index].Value + AValue
  else
    AddFormatPart(AParts, ACount, APartType, AValue, ASource);
end;

{ ASpans grows ahead of ACount: whoever collects the spans cuts it to ACount }
procedure AppendFieldSpan(var ASpans: TICUFieldSpanArray; var ACount: Integer;
  const ACategory, AField, AStartIndex, AEndIndex: Integer);
begin
  if AEndIndex <= AStartIndex then
    Exit;
  if ACount = Length(ASpans) then
    SetLength(ASpans, ACount * 2 + 8);
  ASpans[ACount].Category := ACategory;
  ASpans[ACount].Field := AField;
  ASpans[ACount].StartIndex := AStartIndex;
  ASpans[ACount].EndIndex := AEndIndex;
  Inc(ACount);
end;

function NumberFieldToPartType(AField: Integer): string;
begin
  case AField of
    UNUM_INTEGER_FIELD: Result := 'integer';
    UNUM_FRACTION_FIELD: Result := 'fraction';
    UNUM_DECIMAL_SEPARATOR_FIELD: Result := 'decimal';
    UNUM_EXPONENT_SYMBOL_FIELD: Result := 'exponentSeparator';
    UNUM_EXPONENT_SIGN_FIELD: Result := 'exponentMinusSign';
    UNUM_EXPONENT_FIELD: Result := 'exponentInteger';
    UNUM_GROUPING_SEPARATOR_FIELD: Result := 'group';
    UNUM_CURRENCY_FIELD: Result := 'currency';
    UNUM_PERCENT_FIELD: Result := 'percentSign';
    UNUM_PERMILL_FIELD: Result := 'literal';
    UNUM_SIGN_FIELD: Result := 'sign';
    UNUM_MEASURE_UNIT_FIELD: Result := 'unit';
    UNUM_COMPACT_FIELD: Result := 'compact';
    UNUM_APPROXIMATELY_SIGN_FIELD: Result := 'approximatelySign';
  else
    Result := 'literal';
  end;
end;

function DateFieldToPartType(AField: Integer): string;
begin
  case AField of
    UDAT_ERA_FIELD: Result := 'era';
    UDAT_YEAR_FIELD: Result := 'year';
    UDAT_MONTH_FIELD,
    UDAT_STANDALONE_MONTH_FIELD: Result := 'month';
    UDAT_YEAR_NAME_FIELD: Result := 'yearName';
    UDAT_RELATED_YEAR_FIELD: Result := 'relatedYear';
    UDAT_DATE_FIELD: Result := 'day';
    UDAT_HOUR_OF_DAY1_FIELD,
    UDAT_HOUR_OF_DAY0_FIELD,
    UDAT_HOUR1_FIELD,
    UDAT_HOUR0_FIELD: Result := 'hour';
    UDAT_MINUTE_FIELD: Result := 'minute';
    UDAT_SECOND_FIELD: Result := 'second';
    UDAT_FRACTIONAL_SECOND_FIELD: Result := 'fractionalSecond';
    UDAT_DAY_OF_WEEK_FIELD: Result := 'weekday';
    UDAT_AM_PM_FIELD,
    UDAT_AM_PM_MIDNIGHT_NOON_FIELD,
    UDAT_FLEXIBLE_DAY_PERIOD_FIELD: Result := 'dayPeriod';
    UDAT_TIMEZONE_FIELD,
    UDAT_TIMEZONE_RFC_FIELD,
    UDAT_TIMEZONE_GENERIC_FIELD,
    UDAT_TIMEZONE_SPECIAL_FIELD,
    UDAT_TIMEZONE_LOCALIZED_GMT_OFFSET_FIELD,
    UDAT_TIMEZONE_ISO_FIELD,
    UDAT_TIMEZONE_ISO_LOCAL_FIELD: Result := 'timeZoneName';
  else
    Result := 'literal';
  end;
end;

function ListFieldToPartType(AField: Integer): string;
begin
  case AField of
    ULISTFMT_ELEMENT_FIELD: Result := 'element';
  else
    Result := 'literal';
  end;
end;

{ Heap sort, whose time the order of the keys cannot raise }
procedure SortKeys(var AKeys: TSortKeyArray);
var
  Key: Int64;
  Count, Root, Parent, Child: Integer;
begin
  Count := Length(AKeys);
  Root := Count div 2;
  while Count > 1 do
  begin
    if Root > 0 then
    begin
      Dec(Root);
      Key := AKeys[Root];
    end
    else
    begin
      Dec(Count);
      Key := AKeys[Count];
      AKeys[Count] := AKeys[0];
    end;
    Parent := Root;
    Child := 2 * Parent + 1;
    while Child < Count do
    begin
      if (Child + 1 < Count) and (AKeys[Child + 1] > AKeys[Child]) then
        Inc(Child);
      if AKeys[Child] <= Key then
        Break;
      AKeys[Parent] := AKeys[Child];
      Parent := Child;
      Child := 2 * Parent + 1;
    end;
    AKeys[Parent] := Key;
  end;
end;

{ Where the spans cut a text of ALength characters: the start of each segment,
  then ALength }
function SegmentStarts(const ASpans: TICUFieldSpanArray;
  const ALength: Integer): TIndexArray;
var
  Cuts: TSortKeyArray;
  I, CutCount, Count: Integer;
begin
  SetLength(Cuts, 2 * Length(ASpans) + 2);
  Cuts[0] := 0;
  Cuts[1] := ALength;
  CutCount := 2;
  for I := 0 to High(ASpans) do
    if (ASpans[I].StartIndex >= 0) and (ASpans[I].EndIndex <= ALength) then
    begin
      Cuts[CutCount] := ASpans[I].StartIndex;
      Cuts[CutCount + 1] := ASpans[I].EndIndex;
      Inc(CutCount, 2);
    end;
  SetLength(Cuts, CutCount);
  SortKeys(Cuts);

  SetLength(Result, CutCount);
  Count := 0;
  for I := 0 to High(Cuts) do
    if (Count = 0) or (Cuts[I] <> Result[Count - 1]) then
    begin
      Result[Count] := Cuts[I];
      Inc(Count);
    end;
  SetLength(Result, Count);
end;

{ The first segment that starts at APosition or later }
function SegmentAt(const AStarts: TIndexArray;
  const APosition: Integer): Integer;
var
  After, Middle: Integer;
begin
  Result := 0;
  After := Length(AStarts);
  while Result < After do
  begin
    Middle := (Result + After) div 2;
    if AStarts[Middle] < APosition then
      Result := Middle + 1
    else
      After := Middle;
  end;
end;

{ The spans' indexes, the shortest span first and equal ones in their order }
function SpansByLength(const ASpans: TICUFieldSpanArray): TIndexArray;
var
  Keys: TSortKeyArray;
  I: Integer;
begin
  SetLength(Keys, Length(ASpans));
  for I := 0 to High(ASpans) do
    Keys[I] := (Int64(ASpans[I].EndIndex - ASpans[I].StartIndex) shl 32) or I;
  SortKeys(Keys);
  SetLength(Result, Length(ASpans));
  for I := 0 to High(Keys) do
    Result[I] := Integer(Keys[I] and $FFFFFFFF);
end;

{ For each segment the index of the span of ACategory, and of AField unless it
  is negative, that contains it, or -1. Of several the first in AOrder, or in
  ASpans when AOrder is nil: each span takes the segments no earlier one took,
  and Next leads past those, so no segment is looked at for every span }
function ContainingSpans(const ASpans: TICUFieldSpanArray;
  const AOrder: TIndexArray; const ACategory, AField: Integer;
  const AStarts: TIndexArray): TIndexArray;
var
  Next: TIndexArray;
  SegmentCount, I, SpanIndex, Segment: Integer;

  function NextFree(ASegment: Integer): Integer;
  begin
    while Next[ASegment] <> ASegment do
    begin
      Next[ASegment] := Next[Next[ASegment]];
      ASegment := Next[ASegment];
    end;
    Result := ASegment;
  end;

begin
  SegmentCount := Length(AStarts) - 1;
  SetLength(Result, SegmentCount);
  SetLength(Next, SegmentCount + 1);
  for I := 0 to SegmentCount - 1 do
    Result[I] := -1;
  for I := 0 to SegmentCount do
    Next[I] := I;

  for I := 0 to High(ASpans) do
  begin
    if AOrder = nil then
      SpanIndex := I
    else
      SpanIndex := AOrder[I];
    if (ASpans[SpanIndex].Category <> ACategory) or
       ((AField >= 0) and (ASpans[SpanIndex].Field <> AField)) or
       (ASpans[SpanIndex].StartIndex > AStarts[SegmentCount]) then
      Continue;
    Segment := NextFree(SegmentAt(AStarts, ASpans[SpanIndex].StartIndex));
    while (Segment < SegmentCount) and
      (AStarts[Segment + 1] <= ASpans[SpanIndex].EndIndex) do
    begin
      Result[Segment] := SpanIndex;
      Next[Segment] := Segment + 1;
      Segment := NextFree(Segment + 1);
    end;
  end;
end;

function SegmentPartType(const ASpans: TICUFieldSpanArray;
  const ASpanIndex: Integer; const AValue: string;
  const AMapper: TICUFieldTypeMapper): string;
begin
  if (ASpanIndex < 0) or (ASpans[ASpanIndex].Field < 0) then
    Exit('literal');
  Result := AMapper(ASpans[ASpanIndex].Field);
  if Result <> 'sign' then
    Exit;
  if Pos('+', AValue) > 0 then
    Result := 'plusSign'
  else
    Result := 'minusSign';
end;

function BuildPartsFromFieldSpans(const AFormatted: string;
  const ASpans: TICUFieldSpanArray; AFieldCategory, ARangeSpanCategory: Integer;
  AMapper: TICUFieldTypeMapper; out AParts: TIntlFormatPartArray): Boolean;
var
  Starts, FieldSpans, RangeSpans: TIndexArray;
  I, Count: Integer;
  PartType, Value, Source: string;
begin
  Starts := SegmentStarts(ASpans, Length(AFormatted));
  FieldSpans := ContainingSpans(ASpans, SpansByLength(ASpans), AFieldCategory,
    -1, Starts);
  if ARangeSpanCategory <> 0 then
    RangeSpans := ContainingSpans(ASpans, nil, ARangeSpanCategory, -1, Starts);

  SetLength(AParts, Length(FieldSpans));
  Count := 0;
  Source := '';
  for I := 0 to High(FieldSpans) do
  begin
    Value := Copy(AFormatted, Starts[I] + 1, Starts[I + 1] - Starts[I]);
    if ARangeSpanCategory <> 0 then
    begin
      Source := 'shared';
      if RangeSpans[I] >= 0 then
        case ASpans[RangeSpans[I]].Field of
          0: Source := 'startRange';
          1: Source := 'endRange';
        end;
    end;
    PartType := SegmentPartType(ASpans, FieldSpans[I], Value, AMapper);
    // two items of a list with nothing between them are two parts
    if (PartType = 'element') and (I > 0) and
       (FieldSpans[I] <> FieldSpans[I - 1]) then
      AddFormatPart(AParts, Count, PartType, Value, Source)
    else
      AppendFormatPart(AParts, Count, PartType, Value, Source);
  end;
  SetLength(AParts, Count);
  Result := True;
end;

function BuildRelativeTimePartsFromFieldSpans(const AFormatted: string;
  const ASpans: TICUFieldSpanArray; const AUnitIdentifier: string;
  out AParts: TIntlFormatPartArray): Boolean;
var
  Spans: TICUFieldSpanArray;
  Starts, NumberSpans, NumericSpans: TIndexArray;
  I, SpanCount, Count: Integer;
  PartType, Value: string;
begin
  { the number and its fields alone cut the text }
  SetLength(Spans, Length(ASpans));
  SpanCount := 0;
  for I := 0 to High(ASpans) do
    if (ASpans[I].Category = UFIELD_CATEGORY_NUMBER) or
       ((ASpans[I].Category = UFIELD_CATEGORY_RELATIVE_DATETIME) and
        (ASpans[I].Field = UDAT_REL_NUMERIC_FIELD)) then
    begin
      Spans[SpanCount] := ASpans[I];
      Inc(SpanCount);
    end;
  SetLength(Spans, SpanCount);

  Starts := SegmentStarts(Spans, Length(AFormatted));
  NumberSpans := ContainingSpans(Spans, SpansByLength(Spans),
    UFIELD_CATEGORY_NUMBER, -1, Starts);
  NumericSpans := ContainingSpans(Spans, nil, UFIELD_CATEGORY_RELATIVE_DATETIME,
    UDAT_REL_NUMERIC_FIELD, Starts);

  SetLength(AParts, Length(NumberSpans));
  Count := 0;
  for I := 0 to High(NumberSpans) do
  begin
    Value := Copy(AFormatted, Starts[I] + 1, Starts[I + 1] - Starts[I]);
    PartType := SegmentPartType(Spans, NumberSpans[I], Value,
      NumberFieldToPartType);
    if (PartType = 'literal') and (NumericSpans[I] >= 0) then
      PartType := 'integer';
    AppendFormatPart(AParts, Count, PartType, Value, '');
    if (NumericSpans[I] >= 0) and (PartType <> 'literal') then
      AParts[Count - 1].UnitIdentifier := AUnitIdentifier;
  end;
  SetLength(AParts, Count);
  Result := True;
end;

procedure CollectIteratorFieldSpans(AIterator: Pointer; ACategory: Integer;
  out ASpans: TICUFieldSpanArray);
var
  Field, StartIndex, EndIndex: LongInt;
  Count: Integer;
begin
  ASpans := nil;
  Count := 0;
  while True do
  begin
    StartIndex := 0;
    EndIndex := 0;
    Field := IntlFunctions.UfieldpositerNext(AIterator, @StartIndex, @EndIndex);
    if Field < 0 then
      Break;
    AppendFieldSpan(ASpans, Count, ACategory, Field, StartIndex, EndIndex);
  end;
  SetLength(ASpans, Count);
end;

function FormattedValueToFieldSpans(AFormattedValue: Pointer;
  out AFormatted: string; out ASpans: TICUFieldSpanArray): Boolean;
var
  Status: TICUErrorCode;
  Len, Category, Field, StartIndex, EndIndex: LongInt;
  Count: Integer;
  UText: PUChar;
  Position: Pointer;
begin
  Result := False;
  AFormatted := '';
  ASpans := nil;
  Count := 0;

  if not Assigned(IntlFunctions.UfmtvalGetString) or
     not Assigned(IntlFunctions.UfmtvalNextPosition) or
     not Assigned(IntlFunctions.UcfposOpen) or
     not Assigned(IntlFunctions.UcfposClose) or
     not Assigned(IntlFunctions.UcfposGetCategory) or
     not Assigned(IntlFunctions.UcfposGetField) or
     not Assigned(IntlFunctions.UcfposGetIndexes) then
    Exit;

  Status := ICU_SUCCESS;
  Len := 0;
  UText := IntlFunctions.UfmtvalGetString(AFormattedValue, @Len, Status);
  if not ICUSucceeded(Status) or not Assigned(UText) then
    Exit;

  AFormatted := UnicodePointerToString(UText, Len);

  Status := ICU_SUCCESS;
  Position := IntlFunctions.UcfposOpen(Status);
  if not ICUSucceeded(Status) or not Assigned(Position) then
    Exit;
  try
    while True do
    begin
      Status := ICU_SUCCESS;
      if not IntlFunctions.UfmtvalNextPosition(AFormattedValue, Position, Status) then
        Break;
      if not ICUSucceeded(Status) then
        Exit;

      Status := ICU_SUCCESS;
      Category := IntlFunctions.UcfposGetCategory(Position, Status);
      if not ICUSucceeded(Status) then Exit;
      Status := ICU_SUCCESS;
      Field := IntlFunctions.UcfposGetField(Position, Status);
      if not ICUSucceeded(Status) then Exit;
      Status := ICU_SUCCESS;
      StartIndex := 0;
      EndIndex := 0;
      IntlFunctions.UcfposGetIndexes(Position, @StartIndex, @EndIndex, Status);
      if not ICUSucceeded(Status) then Exit;
      AppendFieldSpan(ASpans, Count, Category, Field, StartIndex, EndIndex);
    end;
  finally
    IntlFunctions.UcfposClose(Position);
  end;

  SetLength(ASpans, Count);
  Result := True;
end;

function FormattedValueToParts(AFormattedValue: Pointer; AFieldCategory,
  ARangeSpanCategory: Integer; AMapper: TICUFieldTypeMapper;
  out AFormatted: string; out AParts: TIntlFormatPartArray): Boolean;
var
  Spans: TICUFieldSpanArray;
begin
  SetLength(AParts, 0);
  Result := FormattedValueToFieldSpans(AFormattedValue, AFormatted, Spans) and
    BuildPartsFromFieldSpans(AFormatted, Spans, AFieldCategory,
      ARangeSpanCategory, AMapper, AParts);
end;

// ICU's available locales as BCP 47 tags: uloc_getAvailable gives ICU locale
// IDs (ar_EG, zh_Hant_TW), which are not language tags (ar-EG, zh-Hant-TW). An
// ID of only a language, script and region is its tag once hyphenated;
// uloc_toLanguageTag, which would take milliseconds for all of them, converts
// the rest (en_US_POSIX), and an ID it cannot convert is ''.
function TryICUGetAvailableLocales(out ALocales: Goccia.IntlTypes.TStringArray): Boolean;
var
  Count, I, ResultLen: LongInt;
  LocalePtr: PAnsiChar;
  Status: TICUErrorCode;
  Tag: string;
  Parsed: TBcp47Tag;
  TagBuf: array[0..LOCALE_ID_CAPACITY - 1] of AnsiChar;
begin
  Result := False;
  SetLength(ALocales, 0);

  if not EnsureLoaded then
    Exit;

  Count := IntlFunctions.UlocCountAvailable;
  if Count <= 0 then
    Exit;

  SetLength(ALocales, Count);
  for I := 0 to Count - 1 do
  begin
    ALocales[I] := '';
    LocalePtr := IntlFunctions.UlocGetAvailable(I);
    if not Assigned(LocalePtr) then
      Continue;
    Tag := StringReplace(DecodeASCIIZ(LocalePtr), '_', '-', [rfReplaceAll]);
    Parsed := ParseBcp47Tag(Tag);
    if Parsed.IsValid and (Length(Parsed.Variants) = 0) and
       (Length(Parsed.Extensions) = 0) and (Parsed.PrivateUse = '') then
    begin
      ALocales[I] := Tag;
      Continue;
    end;
    FillChar(TagBuf, SizeOf(TagBuf), 0);
    Status := ICU_SUCCESS;
    ResultLen := IntlFunctions.UlocToLanguageTag(LocalePtr, @TagBuf[0],
      LOCALE_ID_CAPACITY, True, Status);
    if ICUSucceeded(Status) and (ResultLen > 0) then
      ALocales[I] := DecodeASCIIZ(@TagBuf[0]);
  end;

  Result := True;
end;

function TryICUMaximizeLocale(const ATag: string; out AMaximized: string): Boolean;
var
  Status: TICUErrorCode;
  LocaleId, MaxId: array[0..LOCALE_ID_CAPACITY - 1] of AnsiChar;
  TagBuf: array[0..LOCALE_ID_CAPACITY - 1] of AnsiChar;
  ParsedLen, ResultLen: LongInt;
  TagBytes: TBytes;
begin
  Result := False;
  AMaximized := '';

  if not EnsureLoaded then
    Exit;

  if not TryEncodeASCIIBytes(ATag, TagBytes) then
    Exit;
  FillChar(LocaleId, SizeOf(LocaleId), 0);
  Status := ICU_SUCCESS;
  ParsedLen := 0;

  IntlFunctions.UlocForLanguageTag(BytePointer(TagBytes), @LocaleId[0],
    LOCALE_ID_CAPACITY, ParsedLen, Status);
  if not ICUSucceeded(Status) then
    Exit;

  FillChar(MaxId, SizeOf(MaxId), 0);
  Status := ICU_SUCCESS;
  IntlFunctions.UlocAddLikelySubtags(@LocaleId[0], @MaxId[0],
    LOCALE_ID_CAPACITY, Status);
  if not ICUSucceeded(Status) then
    Exit;

  FillChar(TagBuf, SizeOf(TagBuf), 0);
  Status := ICU_SUCCESS;
  ResultLen := IntlFunctions.UlocToLanguageTag(@MaxId[0], @TagBuf[0],
    LOCALE_ID_CAPACITY, False, Status);
  if not ICUSucceeded(Status) or (ResultLen <= 0) then
    Exit;

  AMaximized := DecodeASCIIZ(@TagBuf[0]);
  Result := True;
end;

function TryICUMinimizeLocale(const ATag: string; out AMinimized: string): Boolean;
var
  Status: TICUErrorCode;
  LocaleId, MinId: array[0..LOCALE_ID_CAPACITY - 1] of AnsiChar;
  TagBuf: array[0..LOCALE_ID_CAPACITY - 1] of AnsiChar;
  ParsedLen, ResultLen: LongInt;
  TagBytes: TBytes;
begin
  Result := False;
  AMinimized := '';

  if not EnsureLoaded then
    Exit;

  if not TryEncodeASCIIBytes(ATag, TagBytes) then
    Exit;
  FillChar(LocaleId, SizeOf(LocaleId), 0);
  Status := ICU_SUCCESS;
  ParsedLen := 0;

  IntlFunctions.UlocForLanguageTag(BytePointer(TagBytes), @LocaleId[0],
    LOCALE_ID_CAPACITY, ParsedLen, Status);
  if not ICUSucceeded(Status) then
    Exit;

  FillChar(MinId, SizeOf(MinId), 0);
  Status := ICU_SUCCESS;
  IntlFunctions.UlocMinimizeSubtags(@LocaleId[0], @MinId[0],
    LOCALE_ID_CAPACITY, Status);
  if not ICUSucceeded(Status) then
    Exit;

  FillChar(TagBuf, SizeOf(TagBuf), 0);
  Status := ICU_SUCCESS;
  ResultLen := IntlFunctions.UlocToLanguageTag(@MinId[0], @TagBuf[0],
    LOCALE_ID_CAPACITY, False, Status);
  if not ICUSucceeded(Status) or (ResultLen <= 0) then
    Exit;

  AMinimized := DecodeASCIIZ(@TagBuf[0]);
  Result := True;
end;

function TryICUEnumerationToArray(AEnumeration: Pointer;
  out AValues: Goccia.IntlTypes.TStringArray): Boolean;
var
  Status: TICUErrorCode;
  ValueLength, Count: LongInt;
  ValuePtr: PAnsiChar;
begin
  Result := False;
  SetLength(AValues, 0);

  if (not Assigned(AEnumeration)) or (not Assigned(IntlFunctions.UenumNext)) or
     (not Assigned(IntlFunctions.UenumClose)) then
    Exit;

  Count := 0;
  try
    repeat
      Status := ICU_SUCCESS;
      ValueLength := 0;
      ValuePtr := IntlFunctions.UenumNext(AEnumeration, @ValueLength, Status);
      if not ICUSucceeded(Status) then
        Exit;
      if not Assigned(ValuePtr) then
        Break;

      Inc(Count);
      SetLength(AValues, Count);
      AValues[Count - 1] := DecodeASCIIBytes(ValuePtr, ValueLength);
    until False;
  finally
    IntlFunctions.UenumClose(AEnumeration);
  end;

  Result := Count > 0;
end;

function TryICUGetLocaleCalendars(const ALocale: string;
  out ACalendars: Goccia.IntlTypes.TStringArray): Boolean;
var
  Status: TICUErrorCode;
  KeyBytes, LocaleBytes: TBytes;
  Enumeration: Pointer;
begin
  Result := False;
  SetLength(ACalendars, 0);

  if not EnsureLoaded or
     (not Assigned(IntlFunctions.UcalGetKeywordValuesForLocale)) then
    Exit;

  if not TryEncodeASCIIBytes('calendar', KeyBytes) or
     not TryEncodeASCIIBytes(ALocale, LocaleBytes) then
    Exit;
  Status := ICU_SUCCESS;
  Enumeration := IntlFunctions.UcalGetKeywordValuesForLocale(
    BytePointer(KeyBytes), BytePointer(LocaleBytes), True, Status);
  if not ICUSucceeded(Status) or not Assigned(Enumeration) then
    Exit;

  Result := TryICUEnumerationToArray(Enumeration, ACalendars);
end;

function TryICUGetLocaleCollations(const ALocale: string;
  out ACollations: Goccia.IntlTypes.TStringArray): Boolean;
var
  Status: TICUErrorCode;
  KeyBytes, LocaleBytes: TBytes;
  Enumeration: Pointer;
begin
  Result := False;
  SetLength(ACollations, 0);

  if not EnsureLoaded or
     (not Assigned(IntlFunctions.UcolGetKeywordValuesForLocale)) then
    Exit;

  if not TryEncodeASCIIBytes('collation', KeyBytes) or
     not TryEncodeASCIIBytes(ALocale, LocaleBytes) then
    Exit;
  Status := ICU_SUCCESS;
  Enumeration := IntlFunctions.UcolGetKeywordValuesForLocale(
    BytePointer(KeyBytes), BytePointer(LocaleBytes), True, Status);
  if not ICUSucceeded(Status) or not Assigned(Enumeration) then
    Exit;

  Result := TryICUEnumerationToArray(Enumeration, ACollations);
end;

function TryICUCompareStrings(const ALocale: string; const AStr1, AStr2: string;
  ASensitivity: TIntlCollatorSensitivity; AIgnorePunctuation, ANumeric: Boolean;
  const ACaseFirst: string; out AResult: Integer): Boolean;
var
  Status: TICUErrorCode;
  Collator: Pointer;
  CollResult: TICUCollationResult;
  Strength: LongInt;
  LocaleBytes: TBytes;
begin
  Result := False;
  AResult := 0;

  if not EnsureLoaded then
    Exit;

  if not TryEncodeASCIIBytes(ALocale, LocaleBytes) then
    Exit;
  Status := ICU_SUCCESS;
  Collator := IntlFunctions.UcolOpen(BytePointer(LocaleBytes), Status);
  if not ICUSucceeded(Status) or not Assigned(Collator) then
    Exit;

  try
    case ASensitivity of
      icsBase: Strength := UCOL_PRIMARY;
      icsAccent: Strength := UCOL_SECONDARY;
      icsCase: Strength := UCOL_PRIMARY;
      icsVariant: Strength := UCOL_TERTIARY;
    else
      Strength := UCOL_TERTIARY;
    end;

    Status := ICU_SUCCESS;
    IntlFunctions.UcolSetAttribute(Collator, UCOL_STRENGTH, Strength, Status);
    if not ICUSucceeded(Status) then
      Exit;

    Status := ICU_SUCCESS;
    IntlFunctions.UcolSetAttribute(Collator, UCOL_NORMALIZATION_MODE, UCOL_ON, Status);
    if not ICUSucceeded(Status) then
      Exit;

    if ANumeric then
    begin
      Status := ICU_SUCCESS;
      IntlFunctions.UcolSetAttribute(Collator, UCOL_NUMERIC_COLLATION, UCOL_ON, Status);
      if not ICUSucceeded(Status) then
        Exit;
    end;

    if ACaseFirst = 'upper' then
    begin
      Status := ICU_SUCCESS;
      IntlFunctions.UcolSetAttribute(Collator, UCOL_CASE_FIRST, UCOL_UPPER_FIRST, Status);
      if not ICUSucceeded(Status) then
        Exit;
    end
    else if ACaseFirst = 'lower' then
    begin
      Status := ICU_SUCCESS;
      IntlFunctions.UcolSetAttribute(Collator, UCOL_CASE_FIRST, UCOL_LOWER_FIRST, Status);
      if not ICUSucceeded(Status) then
        Exit;
    end
    else if ACaseFirst = 'false' then
    begin
      Status := ICU_SUCCESS;
      IntlFunctions.UcolSetAttribute(Collator, UCOL_CASE_FIRST, UCOL_OFF, Status);
      if not ICUSucceeded(Status) then
        Exit;
    end;

    if ASensitivity = icsCase then
    begin
      Status := ICU_SUCCESS;
      IntlFunctions.UcolSetAttribute(Collator, UCOL_CASE_LEVEL, UCOL_ON, Status);
      if not ICUSucceeded(Status) then
        Exit;
    end;

    Status := ICU_SUCCESS;
    if AIgnorePunctuation then
      IntlFunctions.UcolSetAttribute(Collator, UCOL_ALTERNATE_HANDLING,
        UCOL_SHIFTED, Status)
    else
      IntlFunctions.UcolSetAttribute(Collator, UCOL_ALTERNATE_HANDLING,
        UCOL_NON_IGNORABLE, Status);
    if not ICUSucceeded(Status) then
      Exit;

    CollResult := IntlFunctions.UcolStrcoll(Collator,
      PWideChar(AStr1), Length(AStr1),
      PWideChar(AStr2), Length(AStr2));

    case CollResult of
      UCOL_LESS: AResult := -1;
      UCOL_EQUAL: AResult := 0;
      UCOL_GREATER: AResult := 1;
    else
      AResult := 0;
    end;

    Result := True;
  finally
    IntlFunctions.UcolClose(Collator);
  end;
end;

function NumberStyleToICU(AStyle: TIntlNumberStyle): LongInt;
begin
  case AStyle of
    insDecimal: Result := UNUM_DECIMAL_NUMBER_STYLE;
    insCurrency: Result := UNUM_CURRENCY_STYLE;
    insPercent: Result := UNUM_PERCENT_STYLE;
    insUnit: Result := UNUM_DECIMAL_NUMBER_STYLE;
  else
    Result := UNUM_DECIMAL_NUMBER_STYLE;
  end;
end;

function RoundingModeToICU(AMode: TIntlNumberRoundingMode): LongInt;
begin
  case AMode of
    inrmCeil: Result := UNUM_ROUND_CEILING;
    inrmFloor: Result := UNUM_ROUND_FLOOR;
    inrmExpand: Result := UNUM_ROUND_UP;
    inrmTrunc: Result := UNUM_ROUND_DOWN;
    inrmHalfCeil: Result := UNUM_ROUND_HALF_CEILING;
    inrmHalfFloor: Result := UNUM_ROUND_HALF_FLOOR;
    inrmHalfExpand: Result := UNUM_ROUND_HALFUP;
    inrmHalfTrunc: Result := UNUM_ROUND_HALFDOWN;
    inrmHalfEven: Result := UNUM_ROUND_HALFEVEN;
  else
    Result := UNUM_ROUND_HALFUP;
  end;
end;

procedure ApplySignificantDigitsPattern(AFormatter: Pointer;
  AMinSig, AMaxSig: Integer);
var
  Pattern: string;
  Status: TICUErrorCode;
begin
  if not Assigned(IntlFunctions.UnumApplyPattern) then
    Exit;
  if AMinSig < 1 then AMinSig := 1;
  if AMaxSig < AMinSig then AMaxSig := AMinSig;
  Pattern := string(StringOfChar('@', AMinSig) +
    StringOfChar('#', AMaxSig - AMinSig));
  Status := ICU_SUCCESS;
  IntlFunctions.UnumApplyPattern(AFormatter, False,
    PWideChar(Pattern), Length(Pattern), nil, Status);
end;

procedure ConfigureNumberFormatter(AFormatter: Pointer;
  const AOptions: TIntlNumberFormatOptions);
var
  MinSig, MaxSig: Integer;
  CurrencyUnicode: string;
  Status: TICUErrorCode;
begin
  if not Assigned(IntlFunctions.UnumSetAttribute) then
    Exit;

  if (AOptions.Style = insCurrency) and (AOptions.Currency <> '') and
     Assigned(IntlFunctions.UnumSetTextAttribute) then
  begin
    CurrencyUnicode := string(AOptions.Currency);
    Status := ICU_SUCCESS;
    IntlFunctions.UnumSetTextAttribute(AFormatter, UNUM_CURRENCY_CODE,
      PWideChar(CurrencyUnicode), Length(CurrencyUnicode), Status);
  end;

  if (AOptions.MinimumSignificantDigits > 0) or
     (AOptions.MaximumSignificantDigits > 0) then
  begin
    MinSig := AOptions.MinimumSignificantDigits;
    MaxSig := AOptions.MaximumSignificantDigits;
    if MinSig < 1 then MinSig := 1;
    if MaxSig < 1 then MaxSig := 21;
    ApplySignificantDigitsPattern(AFormatter, MinSig, MaxSig);
  end
  else
  begin
    if AOptions.MinimumFractionDigits >= 0 then
      IntlFunctions.UnumSetAttribute(AFormatter,
        UNUM_MIN_FRACTION_DIGITS, AOptions.MinimumFractionDigits);
    if AOptions.MaximumFractionDigits >= 0 then
      IntlFunctions.UnumSetAttribute(AFormatter,
        UNUM_MAX_FRACTION_DIGITS, AOptions.MaximumFractionDigits);
  end;

  IntlFunctions.UnumSetAttribute(AFormatter,
    UNUM_MIN_INTEGER_DIGITS, AOptions.MinimumIntegerDigits);

  if AOptions.UseGrouping = inugFalse then
    IntlFunctions.UnumSetAttribute(AFormatter, UNUM_GROUPING_USED, 0);

  if AOptions.RoundingIncrement > 1 then
    IntlFunctions.UnumSetAttribute(AFormatter,
      UNUM_ROUNDING_MODE, UNUM_ROUND_HALFUP)
  else
    IntlFunctions.UnumSetAttribute(AFormatter,
      UNUM_ROUNDING_MODE, RoundingModeToICU(AOptions.RoundingMode));
end;

function ApplyRoundingIncrement(AValue: Double;
  const AOptions: TIntlNumberFormatOptions): Double;
var
  Scale, ScaledInt, Remainder: Double;
  Lower, Upper: Double;
  I, Inc: Integer;
  IsNeg: Boolean;
begin
  Result := AValue;
  Inc := AOptions.RoundingIncrement;
  if Inc <= 1 then
    Exit;
  if AOptions.MaximumFractionDigits < 0 then
    Exit;

  Scale := 1.0;
  for I := 1 to AOptions.MaximumFractionDigits do
    Scale := Scale * 10.0;

  IsNeg := AValue < 0;
  ScaledInt := Abs(AValue) * Scale;
  if Abs(ScaledInt - System.Round(ScaledInt)) < 1e-6 then
    ScaledInt := System.Round(ScaledInt);
  Remainder := ScaledInt - Trunc(ScaledInt / Inc) * Inc;
  if Abs(Remainder - Inc) < 1e-9 then
    Remainder := 0;

  if Remainder = 0 then
    Exit;

  Lower := ScaledInt - Remainder;
  Upper := Lower + Inc;

  case AOptions.RoundingMode of
    inrmCeil:
      if IsNeg then ScaledInt := Lower else ScaledInt := Upper;
    inrmFloor:
      if IsNeg then ScaledInt := Upper else ScaledInt := Lower;
    inrmTrunc:
      ScaledInt := Lower;
    inrmExpand:
      ScaledInt := Upper;
    inrmHalfExpand:
      if Remainder * 2 >= Inc then ScaledInt := Upper else ScaledInt := Lower;
    inrmHalfTrunc:
      if Remainder * 2 > Inc then ScaledInt := Upper else ScaledInt := Lower;
    inrmHalfEven:
    begin
      if Remainder * 2 > Inc then
        ScaledInt := Upper
      else if Remainder * 2 < Inc then
        ScaledInt := Lower
      else if Trunc(Lower / Inc) mod 2 = 0 then
        ScaledInt := Lower
      else
        ScaledInt := Upper;
    end;
    inrmHalfCeil:
    begin
      if Remainder * 2 > Inc then
        ScaledInt := Upper
      else if Remainder * 2 < Inc then
        ScaledInt := Lower
      else if IsNeg then
        ScaledInt := Lower
      else
        ScaledInt := Upper;
    end;
    inrmHalfFloor:
    begin
      if Remainder * 2 > Inc then
        ScaledInt := Upper
      else if Remainder * 2 < Inc then
        ScaledInt := Lower
      else if IsNeg then
        ScaledInt := Upper
      else
        ScaledInt := Lower;
    end;
  end;

  if IsNeg then
    Result := -(ScaledInt / Scale)
  else
    Result := ScaledInt / Scale;
end;

function CanonicalizeICUNumberFormatInput(AValue: Double): Double; {$IFDEF FPC}inline;{$ENDIF}
var
  Bits: UInt64;
begin
  if not IsNan(AValue) then
    Exit(AValue);

  // ECMA-402 models NaN as the unsigned abstract value not-a-number.
  // ICU formats a negative NaN payload as "-NaN" on Linux, so normalize
  // the payload before crossing the ICU boundary.
  Bits := UInt64($7FF8000000000000);
  Move(Bits, Result, SizeOf(Result));
end;

procedure AddSkeletonToken(var ASkeleton: string; const AToken: string);
begin
  if AToken = '' then
    Exit;
  if ASkeleton <> '' then
    ASkeleton := ASkeleton + ' ';
  ASkeleton := ASkeleton + AToken;
end;

function BuildFractionPrecisionSkeleton(const AOptions: TIntlNumberFormatOptions): string;
var
  MinFrac, MaxFrac: Integer;
begin
  Result := '';
  if (AOptions.MinimumFractionDigits < 0) and
     (AOptions.MaximumFractionDigits < 0) then
    Exit;

  MinFrac := AOptions.MinimumFractionDigits;
  MaxFrac := AOptions.MaximumFractionDigits;
  if MinFrac < 0 then MinFrac := 0;
  if MaxFrac < MinFrac then MaxFrac := MinFrac;

  if (MinFrac = 0) and (MaxFrac = 0) then
    Result := 'precision-integer'
  else if MaxFrac > 0 then
    Result := '.' + StringOfChar('0', MinFrac) +
      StringOfChar('#', MaxFrac - MinFrac);
end;

function BuildFractionPrecisionStem(const AOptions: TIntlNumberFormatOptions): string;
var
  MinFrac, MaxFrac: Integer;
begin
  MinFrac := AOptions.MinimumFractionDigits;
  MaxFrac := AOptions.MaximumFractionDigits;
  if MinFrac < 0 then MinFrac := 0;
  if MaxFrac < MinFrac then MaxFrac := MinFrac;
  Result := '.' + StringOfChar('0', MinFrac) +
    StringOfChar('#', MaxFrac - MinFrac);
end;

function BuildSignificantPrecisionSkeleton(const AOptions: TIntlNumberFormatOptions): string;
var
  MinSig, MaxSig: Integer;
begin
  Result := '';
  MinSig := AOptions.MinimumSignificantDigits;
  MaxSig := AOptions.MaximumSignificantDigits;
  if MinSig < 1 then MinSig := 1;
  if MaxSig < MinSig then MaxSig := MinSig;
  Result := StringOfChar('@', MinSig) + StringOfChar('#', MaxSig - MinSig);
end;

function RoundingIncrementSkeletonDecimal(ARoundingIncrement,
  AMaximumFractionDigits: Integer): string;
var
  Digits: string;
  IntegerDigits: Integer;
begin
  Digits := IntToStr(ARoundingIncrement);
  if AMaximumFractionDigits <= 0 then
    Exit(Digits);

  if Length(Digits) <= AMaximumFractionDigits then
    Result := '0.' + StringOfChar('0', AMaximumFractionDigits - Length(Digits)) + Digits
  else
  begin
    IntegerDigits := Length(Digits) - AMaximumFractionDigits;
    Result := Copy(Digits, 1, IntegerDigits) + '.' +
      Copy(Digits, IntegerDigits + 1, AMaximumFractionDigits);
  end;
end;

function BuildRoundingPrecisionSkeleton(const AOptions: TIntlNumberFormatOptions): string;
begin
  if AOptions.RoundingIncrement > 1 then
    Exit('precision-increment/' +
      RoundingIncrementSkeletonDecimal(AOptions.RoundingIncrement,
        AOptions.MaximumFractionDigits));

  if (AOptions.RoundingPriority <> inrpAuto) and
     (AOptions.MinimumFractionDigits >= 0) and
     (AOptions.MaximumFractionDigits >= 0) and
     (AOptions.MinimumSignificantDigits > 0) and
     (AOptions.MaximumSignificantDigits > 0) then
  begin
    Result := BuildFractionPrecisionStem(AOptions) + '/' +
      BuildSignificantPrecisionSkeleton(AOptions);
    case AOptions.RoundingPriority of
      inrpMorePrecision: Result := Result + 'r';
      inrpLessPrecision: Result := Result + 's';
    end;
    Exit;
  end;

  if (AOptions.MinimumSignificantDigits > 0) or
     (AOptions.MaximumSignificantDigits > 0) then
    Result := BuildSignificantPrecisionSkeleton(AOptions)
  else
    Result := BuildFractionPrecisionSkeleton(AOptions);
end;

{ ECMA-402 16.5.2 FormatNumericToString: with trailingZeroDisplay
  "stripIfInteger", a rounded number that is whole drops its fraction digits.
  ICU's /w option on the precision stem (ICU 69+) hides them the same way. }
function BuildPrecisionSkeleton(const AOptions: TIntlNumberFormatOptions): string;
begin
  Result := BuildRoundingPrecisionSkeleton(AOptions);
  if (AOptions.TrailingZeroDisplay = intzStripIfInteger) and
     (Result <> '') and (Result <> 'precision-integer') then
    Result := Result + '/w';
end;

function BuildNumberSkeleton(const AOptions: TIntlNumberFormatOptions;
  const AIsHundredfold: Boolean = False): string;
begin
  Result := '';

  case AOptions.Style of
    insPercent:
    begin
      AddSkeletonToken(Result, 'percent');
      if not AIsHundredfold then
        AddSkeletonToken(Result, 'scale/100');
    end;
    insCurrency:
    begin
      if AOptions.Currency <> '' then
        AddSkeletonToken(Result, 'currency/' + AOptions.Currency);
      case AOptions.CurrencyDisplay of
        incdNarrowSymbol: AddSkeletonToken(Result, 'unit-width-narrow');
        incdCode: AddSkeletonToken(Result, 'unit-width-iso-code');
        incdName: AddSkeletonToken(Result, 'unit-width-full-name');
      end;
    end;
    insUnit:
      if AOptions.UnitIdentifier <> '' then
      begin
        AddSkeletonToken(Result, 'unit/' + AOptions.UnitIdentifier);
        case AOptions.UnitDisplay of
          inudNarrow: AddSkeletonToken(Result, 'unit-width-narrow');
          inudLong: AddSkeletonToken(Result, 'unit-width-full-name');
        end;
      end;
  end;

  if AOptions.NumberingSystem <> '' then
    AddSkeletonToken(Result, 'numbering-system/' + AOptions.NumberingSystem);

  case AOptions.Notation of
    innScientific: AddSkeletonToken(Result, 'scientific');
    innEngineering: AddSkeletonToken(Result, 'engineering');
    innCompact:
      if AOptions.CompactDisplay = incdLong then
        AddSkeletonToken(Result, 'compact-long')
      else
        AddSkeletonToken(Result, 'compact-short');
  end;

  AddSkeletonToken(Result, BuildPrecisionSkeleton(AOptions));

  if AOptions.MinimumIntegerDigits > 1 then
    AddSkeletonToken(Result, 'integer-width/*' +
      StringOfChar('0', AOptions.MinimumIntegerDigits));

  case AOptions.UseGrouping of
    inugFalse: AddSkeletonToken(Result, 'group-off');
    inugMin2: AddSkeletonToken(Result, 'group-min2');
    inugAlways: AddSkeletonToken(Result, 'group-on-aligned');
  end;

  if (AOptions.Style = insCurrency) and
     (AOptions.CurrencySign = incsAccounting) then
    case AOptions.SignDisplay of
      insdAuto: AddSkeletonToken(Result, 'sign-accounting');
      insdNever: AddSkeletonToken(Result, 'sign-never');
      insdAlways: AddSkeletonToken(Result, 'sign-accounting-always');
      insdExceptZero: AddSkeletonToken(Result, 'sign-accounting-except-zero');
      insdNegative: AddSkeletonToken(Result, 'sign-accounting-negative');
    end
  else
    case AOptions.SignDisplay of
      insdNever: AddSkeletonToken(Result, 'sign-never');
      insdAlways: AddSkeletonToken(Result, 'sign-always');
      insdExceptZero: AddSkeletonToken(Result, 'sign-except-zero');
      insdNegative: AddSkeletonToken(Result, 'sign-negative');
    end;

  case AOptions.RoundingMode of
    inrmCeil: AddSkeletonToken(Result, 'rounding-mode-ceiling');
    inrmFloor: AddSkeletonToken(Result, 'rounding-mode-floor');
    inrmExpand: AddSkeletonToken(Result, 'rounding-mode-up');
    inrmTrunc: AddSkeletonToken(Result, 'rounding-mode-down');
    inrmHalfCeil: AddSkeletonToken(Result, 'rounding-mode-half-ceiling');
    inrmHalfFloor: AddSkeletonToken(Result, 'rounding-mode-half-floor');
    inrmHalfExpand: AddSkeletonToken(Result, 'rounding-mode-half-up');
    inrmHalfTrunc: AddSkeletonToken(Result, 'rounding-mode-half-down');
    inrmHalfEven: AddSkeletonToken(Result, 'rounding-mode-half-even');
  end;
end;

function CanUseLegacyNumberFormatter(const AOptions: TIntlNumberFormatOptions): Boolean;
begin
  Result := (AOptions.Notation = innStandard) and
    (AOptions.RoundingPriority = inrpAuto) and
    (AOptions.TrailingZeroDisplay = intzAuto) and
    (AOptions.Style <> insUnit);

  if Result and (AOptions.Style = insCurrency) then
    Result := (AOptions.CurrencyDisplay = incdSymbol) and
      (AOptions.CurrencySign = incsStandard);
end;

function IsEnInLocale(const ALocale: string): Boolean;
begin
  Result := SameText(ALocale, 'en-IN') or
    SameText(Copy(ALocale, 1, 6), 'en-IN-') or
    SameText(Copy(ALocale, 1, 6), 'en-IN@');
end;

function NeedsEnInCompactThousandsFallback(const ALocale: string;
  const AValue: Double; const AOptions: TIntlNumberFormatOptions): Boolean;
const
  EN_IN_COMPACT_THOUSANDS_MIN = 1000.0;
  EN_IN_COMPACT_LAKH_MIN = 100000.0;
var
  Magnitude: Double;
begin
  Magnitude := Abs(AValue);
  Result := IsEnInLocale(ALocale) and (AOptions.Style = insDecimal) and
    (AOptions.Notation = innCompact) and
    (AOptions.CompactDisplay = incdShort) and
    (Magnitude >= EN_IN_COMPACT_THOUSANDS_MIN) and
    (Magnitude < EN_IN_COMPACT_LAKH_MIN);
end;

function TryParseInvariantDouble(const AValue: string; out ANumber: Double): Boolean;
var
  FormatSettings: TFormatSettings;
begin
  FormatSettings := CreateInvariantFormatSettings;
  Result := TryStrToFloat(AValue, ANumber, FormatSettings);
end;

procedure NormalizeICUNumberFormatResult(const ALocale: string;
  const AValue: Double; const AOptions: TIntlNumberFormatOptions;
  var AFormatted: string);
begin
  if NeedsEnInCompactThousandsFallback(ALocale, AValue, AOptions) and
     (Length(AFormatted) > 0) and (AFormatted[Length(AFormatted)] = 'T') then
    AFormatted[Length(AFormatted)] := 'K';
end;

procedure NormalizeICUNumberFormatParts(const ALocale: string;
  const AValue: Double; const AOptions: TIntlNumberFormatOptions;
  var AParts: TIntlFormatPartArray);
var
  I: Integer;
begin
  if not NeedsEnInCompactThousandsFallback(ALocale, AValue, AOptions) then
    Exit;

  for I := 0 to Length(AParts) - 1 do
    if (AParts[I].PartType = 'compact') and (AParts[I].Value = 'T') then
      AParts[I].Value := 'K';
end;

procedure NormalizeICUNumberRangeFormat(const ALocale: string;
  const AStartValue, AEndValue: Double; const AOptions: TIntlNumberFormatOptions;
  var AFormatted: string; var AParts: TIntlFormatPartArray);
var
  I: Integer;
begin
  if not (NeedsEnInCompactThousandsFallback(ALocale, AStartValue, AOptions) or
          NeedsEnInCompactThousandsFallback(ALocale, AEndValue, AOptions)) then
    Exit;

  AFormatted := StringReplace(AFormatted, 'T', 'K', [rfReplaceAll]);
  for I := 0 to Length(AParts) - 1 do
    if (AParts[I].PartType = 'compact') and (AParts[I].Value = 'T') then
      AParts[I].Value := 'K';
end;

function TryICUFormatNumberSkeleton(const ALocale: string; AValue: Double;
  const AOptions: TIntlNumberFormatOptions; out AFormatted: string): Boolean;
var
  Status: TICUErrorCode;
  Formatter, FormatResult: Pointer;
  Skeleton: string;
  LocaleBytes: TBytes;
  Buffer: array[0..FORMAT_BUFFER_CAPACITY - 1] of WideChar;
  ResultLen: LongInt;
begin
  Result := False;
  AFormatted := '';

  if not EnsureLoaded or
     not Assigned(IntlFunctions.UnumfOpenForSkeletonAndLocale) or
     not Assigned(IntlFunctions.UnumfOpenResult) or
     not Assigned(IntlFunctions.UnumfFormatDouble) or
     not Assigned(IntlFunctions.UnumfResultToString) or
     not Assigned(IntlFunctions.UnumfClose) or
     not Assigned(IntlFunctions.UnumfCloseResult) then
    Exit;

  Skeleton := string(BuildNumberSkeleton(AOptions));
  if not TryEncodeASCIIBytes(ALocale, LocaleBytes) then
    Exit;
  Status := ICU_SUCCESS;
  Formatter := IntlFunctions.UnumfOpenForSkeletonAndLocale(PWideChar(Skeleton),
    Length(Skeleton), BytePointer(LocaleBytes), Status);
  if not ICUOpened(Status, Formatter, IntlFunctions.UnumfClose) then
    Exit;

  try
    Status := ICU_SUCCESS;
    FormatResult := IntlFunctions.UnumfOpenResult(Status);
    if not ICUSucceeded(Status) or not Assigned(FormatResult) then
      Exit;
    try
      Status := ICU_SUCCESS;
      IntlFunctions.UnumfFormatDouble(Formatter, AValue, FormatResult, Status);
      if not ICUSucceeded(Status) then
        Exit;

      FillChar(Buffer, SizeOf(Buffer), 0);
      Status := ICU_SUCCESS;
      ResultLen := IntlFunctions.UnumfResultToString(FormatResult,
        @Buffer[0], FORMAT_BUFFER_CAPACITY, Status);
      if not ICUSucceeded(Status) or (ResultLen <= 0) then
        Exit;

      AFormatted := UnicodeToString(Buffer, ResultLen);
      Result := True;
    finally
      IntlFunctions.UnumfCloseResult(FormatResult);
    end;
  finally
    IntlFunctions.UnumfClose(Formatter);
  end;
end;

function TryICUFormatNumberDecimalSkeleton(const ALocale, AValue: string;
  const AOptions: TIntlNumberFormatOptions; out AFormatted: string): Boolean;
var
  Status: TICUErrorCode;
  Formatter, FormatResult: Pointer;
  Skeleton: string;
  LocaleBytes, ValueBytes: TBytes;
  Buffer: array[0..FORMAT_BUFFER_CAPACITY - 1] of WideChar;
  ResultLen: LongInt;
begin
  Result := False;
  AFormatted := '';

  if not EnsureLoaded or
     not Assigned(IntlFunctions.UnumfOpenForSkeletonAndLocale) or
     not Assigned(IntlFunctions.UnumfOpenResult) or
     not Assigned(IntlFunctions.UnumfFormatDecimal) or
     not Assigned(IntlFunctions.UnumfResultToString) or
     not Assigned(IntlFunctions.UnumfClose) or
     not Assigned(IntlFunctions.UnumfCloseResult) then
    Exit;

  Skeleton := string(BuildNumberSkeleton(AOptions));
  if not TryEncodeASCIIBytes(ALocale, LocaleBytes) or
     not TryEncodeASCIIBytes(AValue, ValueBytes) then
    Exit;
  Status := ICU_SUCCESS;
  Formatter := IntlFunctions.UnumfOpenForSkeletonAndLocale(PWideChar(Skeleton),
    Length(Skeleton), BytePointer(LocaleBytes), Status);
  if not ICUOpened(Status, Formatter, IntlFunctions.UnumfClose) then
    Exit;

  try
    Status := ICU_SUCCESS;
    FormatResult := IntlFunctions.UnumfOpenResult(Status);
    if not ICUSucceeded(Status) or not Assigned(FormatResult) then
      Exit;
    try
      Status := ICU_SUCCESS;
      IntlFunctions.UnumfFormatDecimal(Formatter, BytePointer(ValueBytes),
        Length(ValueBytes) - 1, FormatResult, Status);
      if not ICUSucceeded(Status) then
        Exit;

      FillChar(Buffer, SizeOf(Buffer), 0);
      Status := ICU_SUCCESS;
      ResultLen := IntlFunctions.UnumfResultToString(FormatResult,
        @Buffer[0], FORMAT_BUFFER_CAPACITY, Status);
      if not ICUSucceeded(Status) or (ResultLen <= 0) then
        Exit;

      AFormatted := UnicodeToString(Buffer, ResultLen);
      Result := True;
    finally
      IntlFunctions.UnumfCloseResult(FormatResult);
    end;
  finally
    IntlFunctions.UnumfClose(Formatter);
  end;
end;

function TryICUFormatNumberDirect(const ALocale: string; AValue: Double;
  const AOptions: TIntlNumberFormatOptions; out AFormatted: string): Boolean;
var
  Status: TICUErrorCode;
  Formatter: Pointer;
  Buffer: array[0..FORMAT_BUFFER_CAPACITY - 1] of WideChar;
  ResultLen: LongInt;
  LocaleBytes: TBytes;
  ICUStyle: LongInt;
  FormattedValue: Double;
begin
  Result := False;
  AFormatted := '';

  if not EnsureLoaded then
    Exit;

  if not TryEncodeASCIIBytes(ALocale, LocaleBytes) then
    Exit;
  ICUStyle := NumberStyleToICU(AOptions.Style);

  Status := ICU_SUCCESS;
  Formatter := IntlFunctions.UnumOpen(ICUStyle, nil, 0,
    BytePointer(LocaleBytes), nil, Status);
  if not ICUOpened(Status, Formatter, IntlFunctions.UnumClose) then
    Exit;

  try
    ConfigureNumberFormatter(Formatter, AOptions);
    FormattedValue := ApplyRoundingIncrement(AValue, AOptions);

    FillChar(Buffer, SizeOf(Buffer), 0);
    Status := ICU_SUCCESS;
    ResultLen := IntlFunctions.UnumFormatDouble(Formatter, FormattedValue,
      @Buffer[0], FORMAT_BUFFER_CAPACITY, nil, Status);
    if not ICUSucceeded(Status) or (ResultLen <= 0) then
      Exit;

    AFormatted := UnicodeToString(Buffer, ResultLen);
    Result := True;
  finally
    IntlFunctions.UnumClose(Formatter);
  end;
end;

function TryICUFormatNumber(const ALocale: string; AValue: Double;
  const AOptions: TIntlNumberFormatOptions; out AFormatted: string): Boolean;
begin
  AValue := CanonicalizeICUNumberFormatInput(AValue);
  if TryICUFormatNumberSkeleton(ALocale, AValue, AOptions, AFormatted) then
  begin
    NormalizeICUNumberFormatResult(ALocale, AValue, AOptions, AFormatted);
    Exit(True);
  end;
  Result := CanUseLegacyNumberFormatter(AOptions) and
    TryICUFormatNumberDirect(ALocale, AValue, AOptions, AFormatted);
  if Result then
    NormalizeICUNumberFormatResult(ALocale, AValue, AOptions, AFormatted);
end;

function TryICUFormatNumberDecimal(const ALocale, AValue: string;
  const AOptions: TIntlNumberFormatOptions; out AFormatted: string): Boolean;
var
  NumberValue: Double;
begin
  Result := TryICUFormatNumberDecimalSkeleton(ALocale, AValue, AOptions,
    AFormatted);
  if Result and TryParseInvariantDouble(AValue, NumberValue) then
    NormalizeICUNumberFormatResult(ALocale, NumberValue, AOptions, AFormatted);
end;

function TryICUFormatNumberToPartsSkeleton(const ALocale: string; AValue: Double;
  const AOptions: TIntlNumberFormatOptions; out AParts: TIntlFormatPartArray): Boolean;
var
  Status: TICUErrorCode;
  Formatter, FormatResult, FormattedValue: Pointer;
  Skeleton: string;
  LocaleBytes: TBytes;
  Formatted: string;
begin
  Result := False;
  SetLength(AParts, 0);

  if not EnsureLoaded or
     not Assigned(IntlFunctions.UnumfOpenForSkeletonAndLocale) or
     not Assigned(IntlFunctions.UnumfOpenResult) or
     not Assigned(IntlFunctions.UnumfFormatDouble) or
     not Assigned(IntlFunctions.UnumfResultAsValue) or
     not Assigned(IntlFunctions.UnumfClose) or
     not Assigned(IntlFunctions.UnumfCloseResult) then
    Exit;

  Skeleton := string(BuildNumberSkeleton(AOptions));
  if not TryEncodeASCIIBytes(ALocale, LocaleBytes) then
    Exit;
  Status := ICU_SUCCESS;
  Formatter := IntlFunctions.UnumfOpenForSkeletonAndLocale(PWideChar(Skeleton),
    Length(Skeleton), BytePointer(LocaleBytes), Status);
  if not ICUOpened(Status, Formatter, IntlFunctions.UnumfClose) then
    Exit;

  try
    Status := ICU_SUCCESS;
    FormatResult := IntlFunctions.UnumfOpenResult(Status);
    if not ICUSucceeded(Status) or not Assigned(FormatResult) then
      Exit;
    try
      Status := ICU_SUCCESS;
      IntlFunctions.UnumfFormatDouble(Formatter, AValue, FormatResult, Status);
      if not ICUSucceeded(Status) then
        Exit;

      Status := ICU_SUCCESS;
      FormattedValue := IntlFunctions.UnumfResultAsValue(FormatResult, Status);
      if not ICUSucceeded(Status) or not Assigned(FormattedValue) then
        Exit;

      Result := FormattedValueToParts(FormattedValue, UFIELD_CATEGORY_NUMBER,
        0, NumberFieldToPartType, Formatted, AParts);
    finally
      IntlFunctions.UnumfCloseResult(FormatResult);
    end;
  finally
    IntlFunctions.UnumfClose(Formatter);
  end;
end;

function TryICUFormatNumberDecimalToPartsSkeleton(const ALocale, AValue: string;
  const AOptions: TIntlNumberFormatOptions; out AParts: TIntlFormatPartArray): Boolean;
var
  Status: TICUErrorCode;
  Formatter, FormatResult, FormattedValue: Pointer;
  Skeleton: string;
  LocaleBytes, ValueBytes: TBytes;
  Formatted: string;
begin
  Result := False;
  SetLength(AParts, 0);

  if not EnsureLoaded or
     not Assigned(IntlFunctions.UnumfOpenForSkeletonAndLocale) or
     not Assigned(IntlFunctions.UnumfOpenResult) or
     not Assigned(IntlFunctions.UnumfFormatDecimal) or
     not Assigned(IntlFunctions.UnumfResultAsValue) or
     not Assigned(IntlFunctions.UnumfClose) or
     not Assigned(IntlFunctions.UnumfCloseResult) then
    Exit;

  Skeleton := string(BuildNumberSkeleton(AOptions));
  if not TryEncodeASCIIBytes(ALocale, LocaleBytes) or
     not TryEncodeASCIIBytes(AValue, ValueBytes) then
    Exit;
  Status := ICU_SUCCESS;
  Formatter := IntlFunctions.UnumfOpenForSkeletonAndLocale(PWideChar(Skeleton),
    Length(Skeleton), BytePointer(LocaleBytes), Status);
  if not ICUOpened(Status, Formatter, IntlFunctions.UnumfClose) then
    Exit;

  try
    Status := ICU_SUCCESS;
    FormatResult := IntlFunctions.UnumfOpenResult(Status);
    if not ICUSucceeded(Status) or not Assigned(FormatResult) then
      Exit;
    try
      Status := ICU_SUCCESS;
      IntlFunctions.UnumfFormatDecimal(Formatter, BytePointer(ValueBytes),
        Length(ValueBytes) - 1, FormatResult, Status);
      if not ICUSucceeded(Status) then
        Exit;

      Status := ICU_SUCCESS;
      FormattedValue := IntlFunctions.UnumfResultAsValue(FormatResult, Status);
      if not ICUSucceeded(Status) or not Assigned(FormattedValue) then
        Exit;

      Result := FormattedValueToParts(FormattedValue, UFIELD_CATEGORY_NUMBER,
        0, NumberFieldToPartType, Formatted, AParts);
    finally
      IntlFunctions.UnumfCloseResult(FormatResult);
    end;
  finally
    IntlFunctions.UnumfClose(Formatter);
  end;
end;

function TryICUFormatNumberToPartsDirect(const ALocale: string; AValue: Double;
  const AOptions: TIntlNumberFormatOptions; out AParts: TIntlFormatPartArray): Boolean;
var
  Status: TICUErrorCode;
  Formatter, Iterator: Pointer;
  Buffer: array[0..FORMAT_BUFFER_CAPACITY - 1] of WideChar;
  ResultLen: LongInt;
  LocaleBytes: TBytes;
  ICUStyle: LongInt;
  FormattedValue: Double;
  Spans: TICUFieldSpanArray;
  UFormatted: string;
begin
  Result := False;
  SetLength(AParts, 0);

  if not EnsureLoaded or not Assigned(IntlFunctions.UnumFormatDoubleForFields) or
     not Assigned(IntlFunctions.UfieldpositerOpen) or
     not Assigned(IntlFunctions.UfieldpositerClose) or
     not Assigned(IntlFunctions.UfieldpositerNext) then
    Exit;

  if not TryEncodeASCIIBytes(ALocale, LocaleBytes) then
    Exit;
  ICUStyle := NumberStyleToICU(AOptions.Style);

  Status := ICU_SUCCESS;
  Formatter := IntlFunctions.UnumOpen(ICUStyle, nil, 0,
    BytePointer(LocaleBytes), nil, Status);
  if not ICUOpened(Status, Formatter, IntlFunctions.UnumClose) then
    Exit;

  try
    ConfigureNumberFormatter(Formatter, AOptions);
    FormattedValue := ApplyRoundingIncrement(AValue, AOptions);

    Status := ICU_SUCCESS;
    Iterator := IntlFunctions.UfieldpositerOpen(Status);
    if not ICUSucceeded(Status) or not Assigned(Iterator) then
      Exit;
    try
      FillChar(Buffer, SizeOf(Buffer), 0);
      Status := ICU_SUCCESS;
      ResultLen := IntlFunctions.UnumFormatDoubleForFields(Formatter,
        FormattedValue, @Buffer[0], FORMAT_BUFFER_CAPACITY, Iterator, Status);
      if not ICUSucceeded(Status) or (ResultLen <= 0) then
        Exit;

      UFormatted := string(UnicodeToString(Buffer, ResultLen));
      CollectIteratorFieldSpans(Iterator, UFIELD_CATEGORY_NUMBER, Spans);
      Result := BuildPartsFromFieldSpans(UFormatted, Spans,
        UFIELD_CATEGORY_NUMBER, 0, NumberFieldToPartType, AParts);
    finally
      IntlFunctions.UfieldpositerClose(Iterator);
    end;
  finally
    IntlFunctions.UnumClose(Formatter);
  end;
end;

function TryICUFormatNumberToParts(const ALocale: string; AValue: Double;
  const AOptions: TIntlNumberFormatOptions; out AParts: TIntlFormatPartArray): Boolean;
begin
  AValue := CanonicalizeICUNumberFormatInput(AValue);
  if TryICUFormatNumberToPartsSkeleton(ALocale, AValue, AOptions, AParts) then
  begin
    NormalizeICUNumberFormatParts(ALocale, AValue, AOptions, AParts);
    Exit(True);
  end;
  Result := CanUseLegacyNumberFormatter(AOptions) and
    TryICUFormatNumberToPartsDirect(ALocale, AValue, AOptions, AParts);
  if Result then
    NormalizeICUNumberFormatParts(ALocale, AValue, AOptions, AParts);
end;

function TryICUFormatNumberDecimalToParts(const ALocale, AValue: string;
  const AOptions: TIntlNumberFormatOptions; out AParts: TIntlFormatPartArray): Boolean;
var
  NumberValue: Double;
begin
  Result := TryICUFormatNumberDecimalToPartsSkeleton(ALocale, AValue, AOptions,
    AParts);
  if Result and TryParseInvariantDouble(AValue, NumberValue) then
    NormalizeICUNumberFormatParts(ALocale, NumberValue, AOptions, AParts);
end;

function DoubleToDecimal(const AValue: Double): string;
begin
  // ToString drops the sign of negative zero
  if IsNegativeZero(AValue) then
    Exit('-0');
  Result := NumberToString(AValue);
end;

function HundredfoldDecimal(const ADecimal: string): string;
var
  ExponentAt: Integer;
begin
  if (ADecimal = '0') or (ADecimal = '-0') or
     (Pos('Infinity', ADecimal) > 0) then
    Exit(ADecimal);
  ExponentAt := Pos('E', UpperCase(ADecimal));
  if ExponentAt = 0 then
    Exit(ADecimal + 'E2');
  Result := Copy(ADecimal, 1, ExponentAt) +
    IntToStr(StrToInt64(Copy(ADecimal, ExponentAt + 1, MaxInt)) + 2);
end;

function TryICUFormatNumberRangeInternal(const ALocale: string;
  AUseDecimal: Boolean; AStartDouble, AEndDouble: Double;
  const AStartDecimal, AEndDecimal: string; const AOptions: TIntlNumberFormatOptions;
  out AFormatted: string; out AParts: TIntlFormatPartArray;
  AWantParts: Boolean): Boolean;
var
  Status: TICUErrorCode;
  Skeleton: string;
  LocaleBytes, StartBytes, EndBytes: TBytes;
  Formatter, RangeResult, FormattedValue: Pointer;
  StartNumber, EndNumber: Double;
  StartDecimal, EndDecimal: string;
  IsPercent, UseDecimal: Boolean;
begin
  Result := False;
  AFormatted := '';
  SetLength(AParts, 0);

  // ICU 74 applies a skeleton's scale/100 twice when both ends give the same text, so ICU gets the ends of a percent
  // range already multiplied, as decimals, which keep every digit
  IsPercent := AOptions.Style = insPercent;
  UseDecimal := AUseDecimal or IsPercent;
  if AUseDecimal then
  begin
    StartDecimal := AStartDecimal;
    EndDecimal := AEndDecimal;
  end
  else if IsPercent then
  begin
    StartDecimal := DoubleToDecimal(AStartDouble);
    EndDecimal := DoubleToDecimal(AEndDouble);
  end;
  if IsPercent then
  begin
    StartDecimal := HundredfoldDecimal(StartDecimal);
    EndDecimal := HundredfoldDecimal(EndDecimal);
  end;

  if not EnsureLoaded or
     not Assigned(IntlFunctions.UnumrfOpenForSkeletonWithCollapseAndIdentityFallback) or
     not Assigned(IntlFunctions.UnumrfOpenResult) or
     not Assigned(IntlFunctions.UnumrfResultAsValue) or
     not Assigned(IntlFunctions.UnumrfClose) or
     not Assigned(IntlFunctions.UnumrfCloseResult) then
    Exit;
  if UseDecimal and not Assigned(IntlFunctions.UnumrfFormatDecimalRange) then
    Exit;
  if (not UseDecimal) and not Assigned(IntlFunctions.UnumrfFormatDoubleRange) then
    Exit;

  Skeleton := string(BuildNumberSkeleton(AOptions, IsPercent));
  if not TryEncodeASCIIBytes(ALocale, LocaleBytes) then
    Exit;
  Status := ICU_SUCCESS;
  Formatter := IntlFunctions.UnumrfOpenForSkeletonWithCollapseAndIdentityFallback(
    PWideChar(Skeleton), Length(Skeleton), UNUM_RANGE_COLLAPSE_AUTO,
    UNUM_IDENTITY_FALLBACK_APPROXIMATELY, BytePointer(LocaleBytes), nil,
    Status);
  if not ICUOpened(Status, Formatter, IntlFunctions.UnumrfClose) then
    Exit;

  try
    Status := ICU_SUCCESS;
    RangeResult := IntlFunctions.UnumrfOpenResult(Status);
    if not ICUSucceeded(Status) or not Assigned(RangeResult) then
      Exit;
    try
      Status := ICU_SUCCESS;
      if UseDecimal then
      begin
        if not TryEncodeASCIIBytes(StartDecimal, StartBytes) or
           not TryEncodeASCIIBytes(EndDecimal, EndBytes) then
          Exit;
        IntlFunctions.UnumrfFormatDecimalRange(Formatter,
          BytePointer(StartBytes), Length(StartBytes) - 1,
          BytePointer(EndBytes), Length(EndBytes) - 1,
          RangeResult, Status);
      end
      else
        IntlFunctions.UnumrfFormatDoubleRange(Formatter, AStartDouble,
          AEndDouble, RangeResult, Status);
      if not ICUSucceeded(Status) then
        Exit;

      Status := ICU_SUCCESS;
      FormattedValue := IntlFunctions.UnumrfResultAsValue(RangeResult, Status);
      if not ICUSucceeded(Status) or not Assigned(FormattedValue) then
        Exit;

      Result := FormattedValueToParts(FormattedValue, UFIELD_CATEGORY_NUMBER,
        UFIELD_CATEGORY_NUMBER_RANGE_SPAN, NumberFieldToPartType,
        AFormatted, AParts);
      if Result then
      begin
        if AUseDecimal then
        begin
          if not TryParseInvariantDouble(AStartDecimal, StartNumber) then
            StartNumber := 0;
          if not TryParseInvariantDouble(AEndDecimal, EndNumber) then
            EndNumber := 0;
        end
        else
        begin
          StartNumber := AStartDouble;
          EndNumber := AEndDouble;
        end;
        NormalizeICUNumberRangeFormat(ALocale, StartNumber, EndNumber,
          AOptions, AFormatted, AParts);
      end;
      if Result and not AWantParts then
        SetLength(AParts, 0);
    finally
      IntlFunctions.UnumrfCloseResult(RangeResult);
    end;
  finally
    IntlFunctions.UnumrfClose(Formatter);
  end;
end;

function TryICUFormatNumberRange(const ALocale: string; AStartValue, AEndValue: Double;
  const AOptions: TIntlNumberFormatOptions; out AFormatted: string): Boolean;
var
  Parts: TIntlFormatPartArray;
begin
  Result := TryICUFormatNumberRangeInternal(ALocale, False, AStartValue, AEndValue,
    '', '', AOptions, AFormatted, Parts, False);
end;

function TryICUFormatNumberRangeToParts(const ALocale: string; AStartValue, AEndValue: Double;
  const AOptions: TIntlNumberFormatOptions; out AParts: TIntlFormatPartArray): Boolean;
var
  Formatted: string;
begin
  Result := TryICUFormatNumberRangeInternal(ALocale, False, AStartValue, AEndValue,
    '', '', AOptions, Formatted, AParts, True);
end;

function TryICUFormatNumberDecimalRange(const ALocale, AStartValue, AEndValue: string;
  const AOptions: TIntlNumberFormatOptions; out AFormatted: string): Boolean;
var
  Parts: TIntlFormatPartArray;
begin
  Result := TryICUFormatNumberRangeInternal(ALocale, True, 0, 0,
    AStartValue, AEndValue, AOptions, AFormatted, Parts, False);
end;

function TryICUFormatNumberDecimalRangeToParts(const ALocale, AStartValue, AEndValue: string;
  const AOptions: TIntlNumberFormatOptions; out AParts: TIntlFormatPartArray): Boolean;
var
  Formatted: string;
begin
  Result := TryICUFormatNumberRangeInternal(ALocale, True, 0, 0,
    AStartValue, AEndValue, AOptions, Formatted, AParts, True);
end;

function DateTimeStyleToICU(AStyle: TIntlDateTimeStyle): LongInt;
begin
  case AStyle of
    idtsNone: Result := UDAT_NONE;
    idtsFull: Result := UDAT_FULL;
    idtsLong: Result := UDAT_LONG;
    idtsMedium: Result := UDAT_MEDIUM;
    idtsShort: Result := UDAT_SHORT;
  else
    Result := UDAT_NONE;
  end;
end;

procedure AppendDateSkeletonField(var ASkeleton: string; const AOption,
  ANumericField, ATwoDigitField, AShortField, ALongField, ANarrowField: string);
begin
  if AOption = '' then
    Exit;
  if AOption = '2-digit' then
    ASkeleton := ASkeleton + ATwoDigitField
  else if AOption = 'short' then
    ASkeleton := ASkeleton + AShortField
  else if AOption = 'long' then
    ASkeleton := ASkeleton + ALongField
  else if AOption = 'narrow' then
    ASkeleton := ASkeleton + ANarrowField
  else
    ASkeleton := ASkeleton + ANumericField;
end;

function DateTimeHourSkeletonField(const AHourCycle: string): string;
begin
  if AHourCycle = 'h11' then
    Result := 'K'
  else if AHourCycle = 'h12' then
    Result := 'h'
  else if AHourCycle = 'h23' then
    Result := 'H'
  else if AHourCycle = 'h24' then
    Result := 'k'
  else
    Result := 'j';
end;

function BuildDateTimeSkeleton(const AOptions: TIntlDateTimeFormatOptions): string;
var
  HourField: string;
begin
  Result := '';
  HourField := DateTimeHourSkeletonField(AOptions.HourCycle);
  if (AOptions.DateStyle <> idtsNone) or (AOptions.TimeStyle <> idtsNone) then
  begin
    case AOptions.DateStyle of
      idtsFull: Result := Result + 'yMMMMEEEEd';
      idtsLong: Result := Result + 'yMMMMd';
      idtsMedium: Result := Result + 'yMMMd';
      idtsShort: Result := Result + 'yMd';
    end;
    case AOptions.TimeStyle of
      idtsFull: Result := Result + HourField + 'mszzzz';
      idtsLong: Result := Result + HourField + 'msz';
      idtsMedium: Result := Result + HourField + 'ms';
      idtsShort: Result := Result + HourField + 'm';
    end;
    Exit;
  end;

  AppendDateSkeletonField(Result, AOptions.Weekday, 'E', 'EE', 'E', 'EEEE', 'EEEEE');
  AppendDateSkeletonField(Result, AOptions.Era, 'G', 'GG', 'G', 'GGGG', 'GGGGG');
  AppendDateSkeletonField(Result, AOptions.Year, 'y', 'yy', 'y', 'y', 'y');
  AppendDateSkeletonField(Result, AOptions.Month, 'M', 'MM', 'MMM', 'MMMM', 'MMMMM');
  AppendDateSkeletonField(Result, AOptions.Day, 'd', 'dd', 'd', 'd', 'd');

  if AOptions.Hour = '2-digit' then
    Result := Result + HourField + HourField
  else if AOptions.Hour <> '' then
    Result := Result + HourField;

  AppendDateSkeletonField(Result, AOptions.Minute, 'm', 'mm', 'm', 'm', 'm');
  AppendDateSkeletonField(Result, AOptions.Second, 's', 'ss', 's', 's', 's');
  if AOptions.FractionalSecondDigits > 0 then
    Result := Result + StringOfChar('S', AOptions.FractionalSecondDigits);
  if AOptions.DayPeriod = 'narrow' then
    Result := Result + 'BBBBB'
  else if AOptions.DayPeriod = 'long' then
    Result := Result + 'BBBB'
  else if AOptions.DayPeriod <> '' then
    Result := Result + 'B';

  if AOptions.TimeZoneName = 'long' then
    Result := Result + 'zzzz'
  else if AOptions.TimeZoneName = 'shortOffset' then
    Result := Result + 'O'
  else if AOptions.TimeZoneName = 'longOffset' then
    Result := Result + 'OOOO'
  else if AOptions.TimeZoneName = 'shortGeneric' then
    Result := Result + 'v'
  else if AOptions.TimeZoneName = 'longGeneric' then
    Result := Result + 'vvvv'
  else if AOptions.TimeZoneName <> '' then
    Result := Result + 'z';

  if Result = '' then
    Result := 'yMd';
end;

function DateTimeZeroDigit(const ANumberingSystem: string): string;
var
  CodePoint: Cardinal;
begin
  if ANumberingSystem = 'adlm' then CodePoint := $1E950
  else if ANumberingSystem = 'ahom' then CodePoint := $11730
  else if ANumberingSystem = 'arab' then CodePoint := $660
  else if ANumberingSystem = 'arabext' then CodePoint := $6F0
  else if ANumberingSystem = 'bali' then CodePoint := $1B50
  else if ANumberingSystem = 'beng' then CodePoint := $9E6
  else if ANumberingSystem = 'bhks' then CodePoint := $11C50
  else if ANumberingSystem = 'brah' then CodePoint := $11066
  else if ANumberingSystem = 'cakm' then CodePoint := $11136
  else if ANumberingSystem = 'cham' then CodePoint := $AA50
  else if ANumberingSystem = 'deva' then CodePoint := $966
  else if ANumberingSystem = 'diak' then CodePoint := $11950
  else if ANumberingSystem = 'fullwide' then CodePoint := $FF10
  else if ANumberingSystem = 'gara' then CodePoint := $10D40
  else if ANumberingSystem = 'gong' then CodePoint := $11DA0
  else if ANumberingSystem = 'gonm' then CodePoint := $11D50
  else if ANumberingSystem = 'gujr' then CodePoint := $AE6
  else if ANumberingSystem = 'gukh' then CodePoint := $16130
  else if ANumberingSystem = 'guru' then CodePoint := $A66
  else if ANumberingSystem = 'hanidec' then CodePoint := $3007
  else if ANumberingSystem = 'hmng' then CodePoint := $16B50
  else if ANumberingSystem = 'hmnp' then CodePoint := $1E140
  else if ANumberingSystem = 'java' then CodePoint := $A9D0
  else if ANumberingSystem = 'kali' then CodePoint := $A900
  else if ANumberingSystem = 'kawi' then CodePoint := $11F50
  else if ANumberingSystem = 'khmr' then CodePoint := $17E0
  else if ANumberingSystem = 'knda' then CodePoint := $CE6
  else if ANumberingSystem = 'krai' then CodePoint := $16D70
  else if ANumberingSystem = 'lana' then CodePoint := $1A80
  else if ANumberingSystem = 'lanatham' then CodePoint := $1A90
  else if ANumberingSystem = 'laoo' then CodePoint := $ED0
  else if ANumberingSystem = 'latn' then CodePoint := $30
  else if ANumberingSystem = 'lepc' then CodePoint := $1C40
  else if ANumberingSystem = 'limb' then CodePoint := $1946
  else if ANumberingSystem = 'mathbold' then CodePoint := $1D7CE
  else if ANumberingSystem = 'mathdbl' then CodePoint := $1D7D8
  else if ANumberingSystem = 'mathmono' then CodePoint := $1D7F6
  else if ANumberingSystem = 'mathsanb' then CodePoint := $1D7EC
  else if ANumberingSystem = 'mathsans' then CodePoint := $1D7E2
  else if ANumberingSystem = 'mlym' then CodePoint := $D66
  else if ANumberingSystem = 'modi' then CodePoint := $11650
  else if ANumberingSystem = 'mong' then CodePoint := $1810
  else if ANumberingSystem = 'mroo' then CodePoint := $16A60
  else if ANumberingSystem = 'mtei' then CodePoint := $ABF0
  else if ANumberingSystem = 'mymr' then CodePoint := $1040
  else if ANumberingSystem = 'mymrepka' then CodePoint := $116DA
  else if ANumberingSystem = 'mymrpao' then CodePoint := $116D0
  else if ANumberingSystem = 'mymrshan' then CodePoint := $1090
  else if ANumberingSystem = 'mymrtlng' then CodePoint := $A9F0
  else if ANumberingSystem = 'nagm' then CodePoint := $1E4F0
  else if ANumberingSystem = 'newa' then CodePoint := $11450
  else if ANumberingSystem = 'nkoo' then CodePoint := $7C0
  else if ANumberingSystem = 'olck' then CodePoint := $1C50
  else if ANumberingSystem = 'onao' then CodePoint := $1E5F1
  else if ANumberingSystem = 'orya' then CodePoint := $B66
  else if ANumberingSystem = 'osma' then CodePoint := $104A0
  else if ANumberingSystem = 'outlined' then CodePoint := $1CCF0
  else if ANumberingSystem = 'rohg' then CodePoint := $10D30
  else if ANumberingSystem = 'saur' then CodePoint := $A8D0
  else if ANumberingSystem = 'segment' then CodePoint := $1FBF0
  else if ANumberingSystem = 'shrd' then CodePoint := $111D0
  else if ANumberingSystem = 'sind' then CodePoint := $112F0
  else if ANumberingSystem = 'sinh' then CodePoint := $DE6
  else if ANumberingSystem = 'sora' then CodePoint := $110F0
  else if ANumberingSystem = 'sund' then CodePoint := $1BB0
  else if ANumberingSystem = 'sunu' then CodePoint := $11BF0
  else if ANumberingSystem = 'takr' then CodePoint := $116C0
  else if ANumberingSystem = 'talu' then CodePoint := $19D0
  else if ANumberingSystem = 'tamldec' then CodePoint := $BE6
  else if ANumberingSystem = 'telu' then CodePoint := $C66
  else if ANumberingSystem = 'thai' then CodePoint := $E50
  else if ANumberingSystem = 'tibt' then CodePoint := $F20
  else if ANumberingSystem = 'tirh' then CodePoint := $114D0
  else if ANumberingSystem = 'tnsa' then CodePoint := $16AC0
  else if ANumberingSystem = 'tols' then CodePoint := $11DE0
  else if ANumberingSystem = 'vaii' then CodePoint := $A620
  else if ANumberingSystem = 'wara' then CodePoint := $118E0
  else if ANumberingSystem = 'wcho' then CodePoint := $1E2F0
  else CodePoint := $30;
  Result := Goccia.TextEncoding.CodePointToUTF16(CodePoint);
end;

function ICUHasNumberingSystem(const ANumberingSystem: string): Boolean;
var
  Status: TICUErrorCode;
  Formatter: Pointer;
  LocaleBytes: TBytes;
  Skeleton: string;
begin
  Result := True;
  if (ANumberingSystem = '') or (ANumberingSystem = 'latn') then
    Exit;
  if ANumberingSystem = LastNumberingSystem then
    Exit(LastNumberingSystemKnown);
  if not EnsureLoaded or
     not Assigned(IntlFunctions.UnumfOpenForSkeletonAndLocale) or
     not Assigned(IntlFunctions.UnumfClose) or
     not TryEncodeASCIIBytes('en', LocaleBytes) then
    Exit;
  Skeleton := 'numbering-system/' + ANumberingSystem;
  Status := ICU_SUCCESS;
  Formatter := IntlFunctions.UnumfOpenForSkeletonAndLocale(PWideChar(Skeleton),
    Length(Skeleton), BytePointer(LocaleBytes), Status);
  Result := ICUOpened(Status, Formatter, IntlFunctions.UnumfClose);
  if Result then
    IntlFunctions.UnumfClose(Formatter);
  LastNumberingSystem := ANumberingSystem;
  LastNumberingSystemKnown := Result;
end;

function PadTwoDigitHourFormatted(const AFormatted: string;
  const AOptions: TIntlDateTimeFormatOptions): string;
var
  ColonPos: Integer;
  ZeroDigit: string;
begin
  Result := AFormatted;
  if AOptions.Hour <> '2-digit' then
    Exit;

  ColonPos := Pos(':', AFormatted);
  if ColonPos <= 1 then
    Exit;

  ZeroDigit := DateTimeZeroDigit(AOptions.NumberingSystem);
  if ColonPos = Length(ZeroDigit) + 1 then
    Result := ZeroDigit + AFormatted;
  if AOptions.NumberingSystem = 'hanidec' then
    Result := StringReplace(Result, Goccia.TextEncoding.CodePointToUTF16($202F), ' ',
      [rfReplaceAll]);
end;

procedure PadTwoDigitHourParts(var AParts: TIntlFormatPartArray;
  const AOptions: TIntlDateTimeFormatOptions);
var
  I: Integer;
  ZeroDigit: string;
begin
  if AOptions.Hour <> '2-digit' then
    Exit;

  ZeroDigit := DateTimeZeroDigit(AOptions.NumberingSystem);
  for I := 0 to Length(AParts) - 1 do
  begin
    if (AParts[I].PartType = 'hour') and
       (Length(AParts[I].Value) = Length(ZeroDigit)) then
      AParts[I].Value := ZeroDigit + AParts[I].Value;
    if AOptions.NumberingSystem = 'hanidec' then
      AParts[I].Value := StringReplace(AParts[I].Value,
        Goccia.TextEncoding.CodePointToUTF16($202F), ' ', [rfReplaceAll]);
  end;
end;

function FindUnicodeExtensionEnd(const ALocaleLower: string; const AUnicodePos: Integer): Integer;
var
  I: Integer;
begin
  Result := Length(ALocaleLower) + 1;
  I := AUnicodePos + 3;
  while I <= Length(ALocaleLower) - 2 do
  begin
    if (ALocaleLower[I] = '-') and (ALocaleLower[I + 2] = '-') and
       (ALocaleLower[I + 1] in ['0'..'9', 'a'..'z']) then
    begin
      Result := I;
      Exit;
    end;
    Inc(I);
  end;
end;

function RemoveUnicodeLocaleKeyword(const ALocale, AKey: string): string;
var
  LocaleLower, Extension, NewExtension, Token, TokenLower, Suffix, KeyLower: string;
  UnicodePos, ExtensionStart, ExtensionEnd, I, TokenStart: Integer;
  Tokens: Goccia.IntlTypes.TStringArray;

  procedure AddToken(const AToken: string);
  begin
    if AToken = '' then
      Exit;
    SetLength(Tokens, Length(Tokens) + 1);
    Tokens[High(Tokens)] := AToken;
  end;

begin
  LocaleLower := LowerCase(ALocale);
  KeyLower := LowerCase(AKey);
  UnicodePos := Pos('-u-', LocaleLower);
  if UnicodePos = 0 then
    Exit(ALocale);

  ExtensionStart := UnicodePos + 3;
  ExtensionEnd := FindUnicodeExtensionEnd(LocaleLower, UnicodePos);
  Extension := Copy(ALocale, ExtensionStart, ExtensionEnd - ExtensionStart);

  I := 1;
  while I <= Length(Extension) do
  begin
    TokenStart := I;
    while (I <= Length(Extension)) and (Extension[I] <> '-') do
      Inc(I);
    AddToken(Copy(Extension, TokenStart, I - TokenStart));
    while (I <= Length(Extension)) and (Extension[I] = '-') do
      Inc(I);
  end;

  NewExtension := '';
  I := 0;
  while I < Length(Tokens) do
  begin
    Token := Tokens[I];
    TokenLower := LowerCase(Token);
    if TokenLower = KeyLower then
    begin
      Inc(I);
      while (I < Length(Tokens)) and (Length(Tokens[I]) > 2) do
        Inc(I);
      Continue;
    end;

    if NewExtension <> '' then
      NewExtension := NewExtension + '-';
    NewExtension := NewExtension + Token;
    Inc(I);
  end;

  Suffix := Copy(ALocale, ExtensionEnd, Length(ALocale) - ExtensionEnd + 1);
  if NewExtension = '' then
    Result := Copy(ALocale, 1, UnicodePos - 1) + Suffix
  else
    Result := Copy(ALocale, 1, UnicodePos + 2) + NewExtension + Suffix;
end;

function ApplyUnicodeLocaleKeyword(const ALocale, AKey, AValue: string): string;
var
  LocaleLower: string;
  UnicodePos, ExtensionEnd, PrivateUsePos: Integer;
begin
  if AValue = '' then
    Exit(ALocale);

  Result := RemoveUnicodeLocaleKeyword(ALocale, AKey);
  LocaleLower := LowerCase(Result);
  UnicodePos := Pos('-u-', LocaleLower);
  if UnicodePos > 0 then
  begin
    ExtensionEnd := FindUnicodeExtensionEnd(LocaleLower, UnicodePos);
    Result := Copy(Result, 1, ExtensionEnd - 1) + '-' + AKey + '-' +
      AValue + Copy(Result, ExtensionEnd, Length(Result) - ExtensionEnd + 1);
    Exit;
  end;

  PrivateUsePos := Pos('-x-', LocaleLower);
  if PrivateUsePos > 0 then
    Result := Copy(Result, 1, PrivateUsePos - 1) + '-u-' + AKey + '-' +
      AValue + Copy(Result, PrivateUsePos, Length(Result) - PrivateUsePos + 1)
  else
    Result := Result + '-u-' + AKey + '-' + AValue;
end;

const
  // Every era and month name width, as formatted and standalone, separated
  // by quoted '|' literals.
  ISO8601_NAME_PROBE_PATTERN =
    'G''|''GGGG''|''GGGGG''|''MMM''|''MMMM''|''MMMMM''|''LLL''|''LLLL''|''LLLLL';
  ISO8601_NAME_PROBE_FIELDS = 9;

// Formats January 1970 in the iso8601 calendar with every era and month
// name width and reports whether any came out empty. False when ICU could
// not format at all, which says nothing about its iso8601 data.
function TryProbeISO8601NamesMissing(out AMissing: Boolean): Boolean;
var
  Status: TICUErrorCode;
  Formatter: Pointer;
  LocaleBytes: TBytes;
  TzUnicode, PatternUnicode, Formatted: string;
  Buffer: array[0..255] of WideChar;
  ResultLen, FieldIndex, SeparatorPos: LongInt;
begin
  Result := False;
  AMissing := False;
  if not Assigned(IntlFunctions.UdatOpen) or
     not Assigned(IntlFunctions.UdatFormat) or
     not Assigned(IntlFunctions.UdatClose) or
     not TryEncodeASCIIBytes('en-u-ca-iso8601', LocaleBytes) then
    Exit;

  TzUnicode := 'UTC';
  PatternUnicode := ISO8601_NAME_PROBE_PATTERN;
  Status := ICU_SUCCESS;
  Formatter := IntlFunctions.UdatOpen(UDAT_PATTERN, UDAT_PATTERN,
    BytePointer(LocaleBytes), PWideChar(TzUnicode), Length(TzUnicode),
    PWideChar(PatternUnicode), Length(PatternUnicode), Status);
  if not ICUOpened(Status, Formatter, IntlFunctions.UdatClose) then
    Exit;
  try
    Status := ICU_SUCCESS;
    ResultLen := IntlFunctions.UdatFormat(Formatter, 0, @Buffer[0],
      Length(Buffer), nil, Status);
    if not ICUSucceeded(Status) or (ResultLen <= 0) or
       (ResultLen > Length(Buffer)) then
      Exit;
    Formatted := UnicodeToString(Buffer, ResultLen) + '|';
    for FieldIndex := 1 to ISO8601_NAME_PROBE_FIELDS do
    begin
      SeparatorPos := Pos('|', Formatted);
      if SeparatorPos = 0 then
        Exit;
      if SeparatorPos = 1 then
        AMissing := True;
      Delete(Formatted, 1, SeparatorPos);
    end;
    Result := Formatted = '';
  finally
    IntlFunctions.UdatClose(Formatter);
  end;
end;

// ICU 78 loads no abbreviated or wide month names and no era names for the
// iso8601 calendar (ICU-23262, fixed in ICU 79): CLDR 48 has no iso8601 era
// data, and ICU stops loading the calendar's names at the missing eras.
// Probe the loaded ICU rather than its version, so an ICU 78 with the fix
// applied keeps its own iso8601 output. An inconclusive probe is not
// remembered, and reports the names as present.
function ICUISO8601NamesMissing: Boolean;
var
  Missing: Boolean;
begin
  CriticalSectionEnter(IntlInitLock);
  try
    if not IntlISO8601NamesProbed and
       TryProbeISO8601NamesMissing(Missing) then
    begin
      IntlISO8601NamesMissing := Missing;
      IntlISO8601NamesProbed := True;
    end;
    Result := IntlISO8601NamesProbed and IntlISO8601NamesMissing;
  finally
    CriticalSectionLeave(IntlInitLock);
  end;
end;

// The calendar ICU formats with. Where the loaded ICU lacks iso8601 names,
// every iso8601 date and range is formatted with ICU's Gregorian data, as
// ICU 77 and earlier formatted iso8601. ICU's iso8601 calendar is its
// Gregorian calendar with ISO week rules, so both give the same years,
// months and days, and Intl formats no week fields. Choosing per format
// instead would mix two calendars' patterns: ICU's C API cannot give a
// range formatter the missing names, so no mix matches either calendar.
function ICUFormattingCalendar(const ACalendar: string): string;
begin
  if (ACalendar = 'iso8601') and ICUISO8601NamesMissing then
    Result := 'gregory'
  else
    Result := ACalendar;
end;

function ApplyDateTimeLocaleOptions(const ALocale: string;
  const AOptions: TIntlDateTimeFormatOptions): string;
begin
  Result := ALocale;
  Result := ApplyUnicodeLocaleKeyword(Result, 'ca',
    ICUFormattingCalendar(AOptions.Calendar));
  Result := ApplyUnicodeLocaleKeyword(Result, 'nu', AOptions.NumberingSystem);
  Result := ApplyUnicodeLocaleKeyword(Result, 'hc', AOptions.HourCycle);
end;

function TryICUGetBestDateTimePattern(const ALocale, ASkeleton: string;
  out APattern: string): Boolean;
var
  Status: TICUErrorCode;
  PatternGenerator: Pointer;
  LocaleBytes: TBytes;
  SkeletonUnicode: string;
  Buffer: array[0..FORMAT_BUFFER_CAPACITY - 1] of WideChar;
  ResultLen: LongInt;
begin
  Result := False;
  APattern := '';

  if not Assigned(IntlFunctions.UdatpgOpen) or
     not Assigned(IntlFunctions.UdatpgClose) or
     not Assigned(IntlFunctions.UdatpgGetBestPattern) then
    Exit;

  if not TryEncodeASCIIBytes(ALocale, LocaleBytes) then
    Exit;
  Status := ICU_SUCCESS;
  PatternGenerator := IntlFunctions.UdatpgOpen(BytePointer(LocaleBytes),
    Status);
  if not ICUSucceeded(Status) or not Assigned(PatternGenerator) then
    Exit;
  try
    SkeletonUnicode := string(ASkeleton);
    FillChar(Buffer, SizeOf(Buffer), 0);
    Status := ICU_SUCCESS;
    ResultLen := IntlFunctions.UdatpgGetBestPattern(PatternGenerator,
      PWideChar(SkeletonUnicode), Length(SkeletonUnicode), @Buffer[0],
      FORMAT_BUFFER_CAPACITY, Status);
    if not ICUSucceeded(Status) or (ResultLen <= 0) or
       (ResultLen > FORMAT_BUFFER_CAPACITY) then
      Exit;
    APattern := string(UnicodeToString(Buffer, ResultLen));
    Result := APattern <> '';
  finally
    IntlFunctions.UdatpgClose(PatternGenerator);
  end;
end;

// ECMA-402 uses the proleptic Gregorian calendar (ECMA-262 §21.4.1), so
// ICU's switch to the Julian calendar before 1582 moves to its earliest
// instant. A calendar that is not Gregorian ignores it.
procedure MakeProlepticGregorian(const AFormatter: Pointer);
const
  ICU_MIN_MILLIS = -184303902528000000.0;
var
  Calendar: Pointer;
  Status: TICUErrorCode;
begin
  if not (Assigned(IntlFunctions.UdatGetCalendar) and
     Assigned(IntlFunctions.UdatSetCalendar) and
     Assigned(IntlFunctions.UcalClone) and Assigned(IntlFunctions.UcalClose) and
     Assigned(IntlFunctions.UcalSetGregorianChange)) then
    Exit;
  Status := ICU_SUCCESS;
  Calendar := IntlFunctions.UcalClone(
    IntlFunctions.UdatGetCalendar(AFormatter), Status);
  if not ICUSucceeded(Status) or not Assigned(Calendar) then
    Exit;
  IntlFunctions.UcalSetGregorianChange(Calendar, ICU_MIN_MILLIS, Status);
  if ICUSucceeded(Status) then
    IntlFunctions.UdatSetCalendar(AFormatter, Calendar);
  IntlFunctions.UcalClose(Calendar);
end;

function OpenDateFormatter(const ALocale: string;
  const AOptions: TIntlDateTimeFormatOptions; out AFormatter: Pointer): Boolean;
var
  Status: TICUErrorCode;
  EffectiveLocale: string;
  LocaleBytes: TBytes;
  ICUTimeStyle, ICUDateStyle: LongInt;
  Pattern: string;
  TzUnicode: string;
  TzPtr: PUChar;
  TzLen: LongInt;
begin
  Result := False;
  AFormatter := nil;

  EffectiveLocale := ApplyDateTimeLocaleOptions(ALocale, AOptions);
  if not TryEncodeASCIIBytes(EffectiveLocale, LocaleBytes) then
    Exit;

  if AOptions.TimeZone <> '' then
  begin
    TzUnicode := string(AOptions.TimeZone);
    TzPtr := PWideChar(TzUnicode);
    TzLen := Length(TzUnicode);
  end
  else
  begin
    TzPtr := nil;
    TzLen := -1;
  end;

  if (AOptions.TimeStyle <> idtsNone) and
     ((AOptions.HourCycle = 'h23') or (AOptions.HourCycle = 'h24')) and
     TryICUGetBestDateTimePattern(EffectiveLocale,
       BuildDateTimeSkeleton(AOptions), Pattern) then
  begin
    ICUDateStyle := UDAT_PATTERN;
    ICUTimeStyle := UDAT_PATTERN;
  end
  else if (AOptions.DateStyle <> idtsNone) or (AOptions.TimeStyle <> idtsNone) then
  begin
    ICUDateStyle := DateTimeStyleToICU(AOptions.DateStyle);
    ICUTimeStyle := DateTimeStyleToICU(AOptions.TimeStyle);
    Pattern := '';
  end
  else
  begin
    if not TryICUGetBestDateTimePattern(EffectiveLocale,
      BuildDateTimeSkeleton(AOptions), Pattern) then
      Exit;
    ICUDateStyle := UDAT_PATTERN;
    ICUTimeStyle := UDAT_PATTERN;
  end;

  Status := ICU_SUCCESS;
  AFormatter := IntlFunctions.UdatOpen(ICUTimeStyle, ICUDateStyle,
    BytePointer(LocaleBytes), TzPtr, TzLen, PWideChar(Pattern),
    Length(Pattern), Status);
  Result := ICUOpened(Status, AFormatter, IntlFunctions.UdatClose);
  if Result then
    MakeProlepticGregorian(AFormatter);
end;

function TryICUOpenDateTimeFormatter(const ALocale: string;
  const AOptions: TIntlDateTimeFormatOptions;
  out AFormatter: TIntlDateTimeFormatter): Boolean;
begin
  AFormatter := nil;
  if not EnsureLoaded then
    Exit(False);
  Result := OpenDateFormatter(ALocale, AOptions, AFormatter);
end;

procedure ICUCloseDateTimeFormatter(var AFormatter: TIntlDateTimeFormatter);
begin
  if Assigned(AFormatter) then
  begin
    if Assigned(IntlFunctions.UdatClose) then
      IntlFunctions.UdatClose(AFormatter);
    AFormatter := nil;
  end;
end;

{ A formatter opened for one locale and set of options, kept for the next
  format with the same ones. Opening one makes ICU build a pattern generator
  and the locale's date symbols, about 0.5 ms; formatting with it, a few
  microseconds. A format only reads its formatter (its calendar is cloned
  where it is set), so a kept one formats as a fresh one would. }
function DateTimeFormatterKey(const ALocale: string;
  const AOptions: TIntlDateTimeFormatOptions): string;
const
  S = #1;
begin
  Result := ALocale + S + IntToStr(Ord(AOptions.DateStyle)) + S +
    IntToStr(Ord(AOptions.TimeStyle)) + S + AOptions.Calendar + S +
    AOptions.NumberingSystem + S + AOptions.TimeZone + S +
    IntToStr(AOptions.Hour12) + S + AOptions.HourCycle + S +
    AOptions.Weekday + S + AOptions.Era + S + AOptions.Year + S +
    AOptions.Month + S + AOptions.Day + S + AOptions.DayPeriod + S +
    AOptions.Hour + S + AOptions.Minute + S + AOptions.Second + S +
    IntToStr(AOptions.FractionalSecondDigits) + S + AOptions.TimeZoneName;
end;

{ A formatter for ALocale and AOptions: a kept one, or one opened and kept in
  place of the oldest. AShouldClose says the caller closes it: no locale or no
  time zone leaves ICU's process default, which can change, so such a
  formatter is not kept. }
function TryAcquireDateTimeFormatter(const ALocale: string;
  const AOptions: TIntlDateTimeFormatOptions;
  out AFormatter: TIntlDateTimeFormatter; out AShouldClose: Boolean): Boolean;
var
  Key: string;
  Index: Integer;
begin
  AFormatter := nil;
  AShouldClose := True;
  if (ALocale = '') or (AOptions.TimeZone = '') then
    Exit(TryICUOpenDateTimeFormatter(ALocale, AOptions, AFormatter));

  Key := DateTimeFormatterKey(ALocale, AOptions);
  for Index := Low(DateTimeFormatterCache) to High(DateTimeFormatterCache) do
    if Assigned(DateTimeFormatterCache[Index].Formatter) and
       (DateTimeFormatterCache[Index].Key = Key) then
    begin
      AFormatter := DateTimeFormatterCache[Index].Formatter;
      AShouldClose := False;
      Exit(True);
    end;

  Result := TryICUOpenDateTimeFormatter(ALocale, AOptions, AFormatter);
  if not Result then
    Exit;
  Index := DateTimeFormatterCacheNext;
  DateTimeFormatterCacheNext := (Index + 1) mod DATE_TIME_FORMATTER_CACHE_SIZE;
  ICUCloseDateTimeFormatter(DateTimeFormatterCache[Index].Formatter);
  DateTimeFormatterCache[Index].Key := Key;
  DateTimeFormatterCache[Index].Formatter := AFormatter;
  AShouldClose := False;
end;

{ Closes the thread's kept formatters: at the end of its runtime
  (RegisterThreadvarCleanup) and at the unit's finalization. }
procedure CloseCachedDateTimeFormatters;
var
  Index: Integer;
begin
  for Index := Low(DateTimeFormatterCache) to High(DateTimeFormatterCache) do
  begin
    ICUCloseDateTimeFormatter(DateTimeFormatterCache[Index].Formatter);
    DateTimeFormatterCache[Index].Key := '';
  end;
  DateTimeFormatterCacheNext := 0;
  LastNumberingSystem := '';
end;

{ Era names where ICU's calendars and current CLDR differ. ICU's Islamic
  calendars have one era, AH, and show a date before the Hijra as year 0 or
  below in it; CLDR names a second era for those dates (BH, "Before Hijrah"),
  shown with the year counted back from 1, as Temporal's eraYear (1 - year).
  ICU's Coptic calendar puts dates before year 1 in an era 0 that CLDR no
  longer has; CLDR and Temporal keep them in AM as year 0 and below. ICU 74's
  data names the Coptic and Ethiopic eras ERA0 and ERA1. Names come from ICU's
  locale data when it has them (ICU 79 has BH and Anno Martyrum), otherwise
  from CLDR's root abbreviations. }
function DateFormatSymbol(const AFormatter: Pointer; AType, AIndex: LongInt;
  out ASymbol: string): Boolean;
var
  Status: TICUErrorCode;
  Buffer: array[0..127] of WideChar;
  Len: LongInt;
begin
  ASymbol := '';
  Result := False;
  if IntlFunctions.UdatCountSymbols(AFormatter, AType) <= AIndex then
    Exit;
  Status := ICU_SUCCESS;
  Len := IntlFunctions.UdatGetSymbols(AFormatter, AType, AIndex, @Buffer[0],
    Length(Buffer), Status);
  if not ICUSucceeded(Status) or (Len <= 0) or (Len > Length(Buffer)) then
    Exit;
  ASymbol := string(UnicodeToString(Buffer, Len));
  Result := True;
end;

{ the formatter's calendar type when its eras may need ApplyCLDREras }
function EraFallbackCalendar(const AFormatter: Pointer;
  out ACalendarType: string): Boolean;
var
  Status: TICUErrorCode;
  CalendarType: PAnsiChar;
begin
  ACalendarType := '';
  Result := False;
  if not (Assigned(IntlFunctions.UdatGetCalendar) and
     Assigned(IntlFunctions.UcalClone) and Assigned(IntlFunctions.UcalClose) and
     Assigned(IntlFunctions.UcalSetMillis) and Assigned(IntlFunctions.UcalGet) and
     Assigned(IntlFunctions.UcalGetType) and
     Assigned(IntlFunctions.UdatCountSymbols) and
     Assigned(IntlFunctions.UdatGetSymbols)) then
    Exit;
  Status := ICU_SUCCESS;
  CalendarType := IntlFunctions.UcalGetType(
    IntlFunctions.UdatGetCalendar(AFormatter), Status);
  if not ICUSucceeded(Status) or (CalendarType = nil) then
    Exit;
  ACalendarType := string(AnsiString(CalendarType));
  Result := (Copy(ACalendarType, 1, 7) = 'islamic') or
    (ACalendarType = 'coptic') or (Copy(ACalendarType, 1, 8) = 'ethiopic') or
    (ACalendarType = 'chinese') or (ACalendarType = 'dangi');
end;

{ ICU's extended year of AMillis in the formatter's calendar }
function TryFormatterExtendedYear(const AFormatter: Pointer; AMillis: Double;
  out AYear: Integer): Boolean;
const
  UCAL_EXTENDED_YEAR = 19;
var
  Calendar: Pointer;
  Status: TICUErrorCode;
begin
  AYear := 0;
  Status := ICU_SUCCESS;
  Calendar := IntlFunctions.UcalClone(IntlFunctions.UdatGetCalendar(AFormatter),
    Status);
  if not ICUSucceeded(Status) or not Assigned(Calendar) then
    Exit(False);
  try
    IntlFunctions.UcalSetMillis(Calendar, AMillis, Status);
    AYear := IntlFunctions.UcalGet(Calendar, UCAL_EXTENDED_YEAR, Status);
    Result := ICUSucceeded(Status);
  finally
    IntlFunctions.UcalClose(Calendar);
  end;
end;

{ AValue in the digits of AShown, whose last digit stands for AShownValue;
  APad: at least as many digits as AShown has }
function NumberInDigitsOf(const AShown: string; AShownValue, AValue: Integer;
  APad: Boolean; out AText: string): Boolean;
var
  Shown, Text: UnicodeString;
  Digits: string;
  J, LastDigit, ZeroDigit, ShownDigits: Integer;
begin
  AText := '';
  Shown := UnicodeString(AShown);
  LastDigit := 0;
  ShownDigits := 0;
  for J := Length(Shown) downto 1 do
    if (Shown[J] <> '-') and (Ord(Shown[J]) > $20) and
       not ((Ord(Shown[J]) >= $200E) and (Ord(Shown[J]) <= $200F)) and
       (Ord(Shown[J]) <> $061C) then
    begin
      if LastDigit = 0 then
        LastDigit := Ord(Shown[J]);
      Inc(ShownDigits);
    end;
  if LastDigit = 0 then
    Exit(False);
  ZeroDigit := LastDigit - (Abs(AShownValue) mod 10);
  Digits := IntToStr(Abs(AValue));
  if APad then
    while Length(Digits) < ShownDigits do
      Digits := '0' + Digits;
  Text := '';
  if AValue < 0 then
    Text := '-';
  for J := 1 to Length(Digits) do
    Text := Text + WideChar(ZeroDigit + Ord(Digits[J]) - Ord('0'));
  AText := string(Text);
  Result := True;
end;

const
  UDAT_ERAS = 0;
  UDAT_ERA_NAMES = 7;

{ era 1's symbol in AWidth (UDAT_ERA_NAMES or UDAT_ERAS), or, when AWidth is
  -1, in the width AShownEra belongs to; ADefault when the data has none }
function EraOneSymbolLike(const AFormatter: Pointer; const AShownEra: string;
  AWidth: LongInt; const ADefault: string): string;
var
  Width: LongInt;
  Shown0, Shown1: string;
begin
  Result := ADefault;
  for Width in [UDAT_ERA_NAMES, UDAT_ERAS] do
  begin
    if not DateFormatSymbol(AFormatter, Width, 0, Shown0) then
      Shown0 := '';
    if not DateFormatSymbol(AFormatter, Width, 1, Shown1) then
      Shown1 := '';
    if (Width = AWidth) or
       ((AWidth < 0) and (AShownEra <> '') and
        ((Shown0 = AShownEra) or (Shown1 = AShownEra))) then
    begin
      if (Shown1 <> '') and (Copy(Shown1, 1, 3) <> 'ERA') then
        Result := Shown1;
      Exit;
    end;
  end;
end;

{ an era ICU's data names with an empty string (ICU 79's Coptic era 0) leaves
  no part: an empty era part at its place in the formatter's pattern, and the
  width the pattern asks for (G to GGG abbreviated, GGGG long) }
function InsertEmptyEraPart(const AFormatter: Pointer;
  var AParts: TIntlFormatPartArray; out AWidth: LongInt): Boolean;
var
  Status: TICUErrorCode;
  Buffer: array[0..255] of WideChar;
  Len, I, J, P, Run: Integer;
  Pattern: UnicodeString;
  C: WideChar;
  InQuote: Boolean;

  procedure SkipLiteralPart;
  begin
    if (P <= High(AParts)) and (AParts[P].PartType = 'literal') then
      Inc(P);
  end;

begin
  Result := False;
  AWidth := UDAT_ERAS;
  if not Assigned(IntlFunctions.UdatToPattern) then
    Exit;
  Status := ICU_SUCCESS;
  Len := IntlFunctions.UdatToPattern(AFormatter, 0, @Buffer[0], Length(Buffer),
    Status);
  if not ICUSucceeded(Status) or (Len <= 0) or (Len > Length(Buffer)) then
    Exit;
  Pattern := UnicodeToString(Buffer, Len);
  P := 0;
  I := 1;
  InQuote := False;
  while I <= Length(Pattern) do
  begin
    C := Pattern[I];
    if C = '''' then
    begin
      InQuote := not InQuote;
      Inc(I);
      Continue;
    end;
    if InQuote or not (((C >= 'a') and (C <= 'z')) or ((C >= 'A') and (C <= 'Z'))) then
    begin
      { literal text: its part, once per run }
      J := I;
      while (J <= Length(Pattern)) and (Pattern[J] <> '''') and
            not (((Pattern[J] >= 'a') and (Pattern[J] <= 'z')) or
                 ((Pattern[J] >= 'A') and (Pattern[J] <= 'Z'))) do
        Inc(J);
      if J = I then
        J := I + 1;
      SkipLiteralPart;
      I := J;
      Continue;
    end;
    Run := 0;
    while (I + Run <= Length(Pattern)) and (Pattern[I + Run] = C) do
      Inc(Run);
    Inc(I, Run);
    if C = 'G' then
    begin
      if (P <= High(AParts)) and (AParts[P].PartType = 'era') then
        Exit;
      SetLength(AParts, Length(AParts) + 1);
      for J := High(AParts) downto P + 1 do
        AParts[J] := AParts[J - 1];
      AParts[P].PartType := 'era';
      AParts[P].Value := '';
      AParts[P].Source := '';
      AParts[P].UnitIdentifier := '';
      if Run = 4 then
        AWidth := UDAT_ERA_NAMES;
      Exit(True);
    end;
    { a field: its part }
    if (P > High(AParts)) or (AParts[P].PartType = 'literal') then
      Exit;
    Inc(P);
  end;
end;

const
  MS_PER_DAY_DOUBLE = 86400000.0;

function FormatDatePartsRaw(const AFormatter: TIntlDateTimeFormatter;
  AMillis: Double; const AOptions: TIntlDateTimeFormatOptions;
  out AParts: TIntlFormatPartArray): Boolean; forward;

{ ICU's fields of AMillis in the formatter's calendar, in its time zone:
  extended year, month (0-based), leap flag, day and Julian day }
function TryFormatterCalendarFields(const ACalendar: Pointer; AMillis: Double;
  out AExtYear, AMonth, ALeap, ADay, AJulianDay: Integer): Boolean;
const
  UCAL_MONTH = 2;
  UCAL_DATE = 5;
  UCAL_EXTENDED_YEAR = 19;
  UCAL_JULIAN_DAY = 20;
  UCAL_IS_LEAP_MONTH = 22;
var
  Status: TICUErrorCode;
begin
  Status := ICU_SUCCESS;
  IntlFunctions.UcalSetMillis(ACalendar, AMillis, Status);
  AExtYear := IntlFunctions.UcalGet(ACalendar, UCAL_EXTENDED_YEAR, Status);
  AMonth := IntlFunctions.UcalGet(ACalendar, UCAL_MONTH, Status);
  ALeap := IntlFunctions.UcalGet(ACalendar, UCAL_IS_LEAP_MONTH, Status);
  ADay := IntlFunctions.UcalGet(ACalendar, UCAL_DATE, Status);
  AJulianDay := IntlFunctions.UcalGet(ACalendar, UCAL_JULIAN_DAY, Status);
  Result := ICUSucceeded(Status);
end;

{ the proleptic Gregorian date of a day count from 1970-01-01 }
procedure CivilFromEpochDays(ADays: Int64; out AYear, AMonth, ADay: Integer);
var
  Z, Era, DayOfEra, YearOfEra, DayOfYear, MP: Int64;
begin
  Z := ADays + 719468;
  if Z >= 0 then
    Era := Z div 146097
  else
    Era := (Z - 146096) div 146097;
  DayOfEra := Z - Era * 146097;
  YearOfEra := (DayOfEra - DayOfEra div 1460 + DayOfEra div 36524 -
    DayOfEra div 146096) div 365;
  DayOfYear := DayOfEra - (365 * YearOfEra + YearOfEra div 4 - YearOfEra div 100);
  MP := (5 * DayOfYear + 2) div 153;
  ADay := Integer(DayOfYear - (153 * MP + 2) div 5 + 1);
  if MP < 10 then
    AMonth := Integer(MP + 3)
  else
    AMonth := Integer(MP - 9);
  AYear := Integer(YearOfEra + Era * 400);
  if AMonth <= 2 then
    Inc(AYear);
end;

{ the month part ICU shows for month AMonth (0-based) of a non-leap or leap
  month at an instant within ASpanDays days of AMillis, '' when none is }
function MonthTextNear(const AFormatter, ACalendar: Pointer; AMillis: Double;
  const AOptions: TIntlDateTimeFormatOptions; AMonth: Integer;
  AAnyMonth, ALeap: Boolean; ASpanDays: Integer; out AFoundMonth: Integer): string;
const
  STEP_DAYS = 15;
var
  K, Sign, ExtYear, Month, Leap, Day, JulianDay, I: Integer;
  At: Double;
  Parts: TIntlFormatPartArray;
begin
  Result := '';
  AFoundMonth := -1;
  for K := 0 to ASpanDays div STEP_DAYS do
    for Sign := 0 to 1 do
    begin
      if (K = 0) and (Sign = 1) then
        Continue;
      if Sign = 0 then
        At := AMillis + K * STEP_DAYS * MS_PER_DAY_DOUBLE
      else
        At := AMillis - K * STEP_DAYS * MS_PER_DAY_DOUBLE;
      if not TryFormatterCalendarFields(ACalendar, At, ExtYear, Month, Leap,
           Day, JulianDay) then
        Exit;
      if ((Leap <> 0) <> ALeap) or (not AAnyMonth and (Month <> AMonth)) then
        Continue;
      if not FormatDatePartsRaw(AFormatter, At, AOptions, Parts) then
        Exit;
      for I := 0 to High(Parts) do
        if Parts[I].PartType = 'month' then
        begin
          AFoundMonth := Month;
          Exit(Parts[I].Value);
        end;
      Exit;
    end;
end;

{ ICU's Chinese and Dangi calendars disagree with the published calendars in
  some years, which Temporal's data corrects (IntlLunisolarDateHook). Parts
  show Temporal's date: the day and related year in the digits shown, the
  month as ICU shows that month elsewhere (a leap month: ICU's text for some
  leap month near, with its month's name or number replaced) }
{ The day, related year and month text ICU shows for AMillis in a Chinese or Dangi formatter, and what the
  Temporal calendar (through IntlLunisolarDateHook) says they are: False when they agree or nothing is known }
function TryLunisolarCorrection(const AFormatter: Pointer; AMillis: Double;
  const AOptions: TIntlDateTimeFormatOptions; const ACalendarType: string;
  out AShownDay, ADay, AShownYear, AYear: Integer; out AMonthText: string): Boolean;
var
  Calendar: Pointer;
  Status: TICUErrorCode;
  ExtYear, Month, Leap, JulianDay, ISOYear, ISOMonth, ISODay: Integer;
  TMonth, FoundMonth: Integer;
  TLeap: Boolean;
  Text, LeapText, PlainText: string;
begin
  Result := False;
  AShownDay := 0;
  ADay := 0;
  AShownYear := 0;
  AYear := 0;
  AMonthText := '';
  if not Assigned(IntlLunisolarDateHook) then
    Exit;
  Status := ICU_SUCCESS;
  Calendar := IntlFunctions.UcalClone(IntlFunctions.UdatGetCalendar(AFormatter),
    Status);
  if not ICUSucceeded(Status) or not Assigned(Calendar) then
    Exit;
  try
    if TryFormatterCalendarFields(Calendar, AMillis, ExtYear, Month, Leap,
         AShownDay, JulianDay) then
    begin
      CivilFromEpochDays(Int64(JulianDay) - 2440588, ISOYear, ISOMonth, ISODay);
      if IntlLunisolarDateHook(ACalendarType, ISOYear, ISOMonth, ISODay,
           AYear, TMonth, TLeap, ADay) then
      begin
        { ICU 74 counts the extended year from the cycle's epoch (2637 BCE, 2333 BCE for Dangi); newer ICU
          counts it as the related Gregorian year. The related year is the ISO year or the one before it }
        if ACalendarType = 'dangi' then
          AShownYear := ExtYear - 2333
        else
          AShownYear := ExtYear - 2637;
        if (AShownYear < ISOYear - 1) or (AShownYear > ISOYear) then
          AShownYear := ExtYear;
        if (AShownYear < ISOYear - 1) or (AShownYear > ISOYear) then
          Exit;
        Result := (AShownYear <> AYear) or (Month + 1 <> TMonth) or
          ((Leap <> 0) <> TLeap) or (AShownDay <> ADay);
        if Result and ((Month + 1 <> TMonth) or ((Leap <> 0) <> TLeap)) then
        begin
          PlainText := MonthTextNear(AFormatter, Calendar, AMillis, AOptions,
            TMonth - 1, False, False, 450, FoundMonth);
          if not TLeap then
            AMonthText := PlainText
          else if PlainText <> '' then
          begin
            LeapText := MonthTextNear(AFormatter, Calendar, AMillis, AOptions,
              TMonth - 1, True, True, 1500, FoundMonth);
            if LeapText <> '' then
            begin
              Text := MonthTextNear(AFormatter, Calendar, AMillis, AOptions,
                FoundMonth, False, False, 1900, FoundMonth);
              if (Text <> '') and (Pos(Text, LeapText) > 0) then
                AMonthText := StringReplace(LeapText, Text, PlainText, []);
            end;
          end;
        end;
      end;
    end;
  finally
    IntlFunctions.UcalClose(Calendar);
  end;
end;

{ Temporal's Chinese and Dangi data overrides ICU's where they differ (ICU4C puts some leap months elsewhere):
  rewrite the day, related year and month parts to the Temporal date }
procedure CorrectLunisolarParts(const AFormatter: Pointer; AMillis: Double;
  const AOptions: TIntlDateTimeFormatOptions; const ACalendarType: string;
  var AParts: TIntlFormatPartArray);
var
  ShownDay, Day, ShownYear, Year, I: Integer;
  MonthText, Text: string;
begin
  if not TryLunisolarCorrection(AFormatter, AMillis, AOptions, ACalendarType,
       ShownDay, Day, ShownYear, Year, MonthText) then
    Exit;
  for I := 0 to High(AParts) do
    if (AParts[I].PartType = 'day') and (ShownDay <> Day) then
    begin
      if NumberInDigitsOf(AParts[I].Value, ShownDay, Day, True, Text) then
        AParts[I].Value := Text;
    end
    else if (AParts[I].PartType = 'relatedYear') and (ShownYear <> Year) then
    begin
      if NumberInDigitsOf(AParts[I].Value, ShownYear, Year, False, Text) then
        AParts[I].Value := Text;
    end
    else if (AParts[I].PartType = 'month') and (MonthText <> '') then
      AParts[I].Value := MonthText;
end;

function ApplyCLDREras(const AFormatter: Pointer; AMillis: Double;
  const AOptions: TIntlDateTimeFormatOptions;
  var AParts: TIntlFormatPartArray): Boolean;
var
  CalendarType, Era, YearText: string;
  Year, I, EraIndex, YearIndex: Integer;
  Width: LongInt;

  procedure FindParts;
  var
    K: Integer;
  begin
    EraIndex := -1;
    YearIndex := -1;
    for K := 0 to High(AParts) do
      if AParts[K].PartType = 'era' then
        EraIndex := K
      else if AParts[K].PartType = 'year' then
        YearIndex := K;
  end;

begin
  Result := False;
  if not EraFallbackCalendar(AFormatter, CalendarType) then
    Exit;
  if (CalendarType = 'chinese') or (CalendarType = 'dangi') then
  begin
    CorrectLunisolarParts(AFormatter, AMillis, AOptions, CalendarType, AParts);
    Exit;
  end;
  if not TryFormatterExtendedYear(AFormatter, AMillis, Year) then
    Exit;
  FindParts;
  Width := -1;
  if (EraIndex < 0) and (CalendarType = 'coptic') and (Year <= 0) then
  begin
    if not InsertEmptyEraPart(AFormatter, AParts, Width) then
      Exit;
    FindParts;
  end;
  if EraIndex < 0 then
    Exit;
  Era := AParts[EraIndex].Value;

  if (Copy(CalendarType, 1, 7) = 'islamic') and (Year <= 0) then
  begin
    { ICU shows the year itself }
    if (YearIndex >= 0) and
       NumberInDigitsOf(AParts[YearIndex].Value, Year, 1 - Year, False,
         YearText) then
      AParts[YearIndex].Value := YearText;
    AParts[EraIndex].Value := EraOneSymbolLike(AFormatter, Era, -1, 'BH');
    Exit(True);
  end;

  if (CalendarType = 'coptic') and (Year <= 0) then
  begin
    { ICU shows era 0's year, 1 - Year }
    if (YearIndex >= 0) and
       NumberInDigitsOf(AParts[YearIndex].Value, 1 - Year, Year, False,
         YearText) then
      AParts[YearIndex].Value := YearText;
    AParts[EraIndex].Value := EraOneSymbolLike(AFormatter, Era, Width, 'AM');
    Exit(True);
  end;

  { placeholder names of ICU 74's data: CLDR root's abbreviations }
  if (Era = 'ERA0') and (Copy(CalendarType, 1, 8) = 'ethiopic') then
  begin
    AParts[EraIndex].Value := 'AA';
    Result := True;
  end
  else if Era = 'ERA1' then
  begin
    AParts[EraIndex].Value := 'AM';
    Result := True;
  end;
end;

function TryICUFormatDateTimeWithFormatter(
  const AFormatter: TIntlDateTimeFormatter; AMillis: Double;
  const AOptions: TIntlDateTimeFormatOptions; out AFormatted: string): Boolean;
var
  Status: TICUErrorCode;
  Buffer: array[0..FORMAT_BUFFER_CAPACITY - 1] of WideChar;
  ResultLen: LongInt;
  Parts: TIntlFormatPartArray;
  I: Integer;
  CalendarType: string;
begin
  Result := False;
  AFormatted := '';

  if not Assigned(AFormatter) or not Assigned(IntlFunctions.UdatFormat) then
    Exit;

  { a calendar whose eras ApplyCLDREras corrects: from the parts, which carry
    the correction }
  if EraFallbackCalendar(AFormatter, CalendarType) and
     TryICUFormatDateTimeToPartsWithFormatter(AFormatter, AMillis, AOptions,
       Parts) then
  begin
    for I := 0 to High(Parts) do
      AFormatted := AFormatted + Parts[I].Value;
    Exit(True);
  end;

  FillChar(Buffer, SizeOf(Buffer), 0);
  Status := ICU_SUCCESS;
  ResultLen := IntlFunctions.UdatFormat(AFormatter, AMillis,
    @Buffer[0], FORMAT_BUFFER_CAPACITY, nil, Status);
  if not ICUSucceeded(Status) or (ResultLen <= 0) then
    Exit;

  AFormatted := UnicodeToString(Buffer, ResultLen);
  AFormatted := PadTwoDigitHourFormatted(AFormatted, AOptions);
  Result := True;
end;

function FormatDatePartsRaw(const AFormatter: TIntlDateTimeFormatter;
  AMillis: Double; const AOptions: TIntlDateTimeFormatOptions;
  out AParts: TIntlFormatPartArray): Boolean;
var
  Status: TICUErrorCode;
  Iterator: Pointer;
  Buffer: array[0..FORMAT_BUFFER_CAPACITY - 1] of WideChar;
  ResultLen: LongInt;
  Spans: TICUFieldSpanArray;
  UFormatted: string;
begin
  Result := False;
  SetLength(AParts, 0);

  if not Assigned(AFormatter) or
     not Assigned(IntlFunctions.UdatFormatForFields) or
     not Assigned(IntlFunctions.UfieldpositerOpen) or
     not Assigned(IntlFunctions.UfieldpositerClose) or
     not Assigned(IntlFunctions.UfieldpositerNext) then
    Exit;

  Status := ICU_SUCCESS;
  Iterator := IntlFunctions.UfieldpositerOpen(Status);
  if not ICUSucceeded(Status) or not Assigned(Iterator) then
    Exit;
  try
    FillChar(Buffer, SizeOf(Buffer), 0);
    Status := ICU_SUCCESS;
    ResultLen := IntlFunctions.UdatFormatForFields(AFormatter, AMillis,
      @Buffer[0], FORMAT_BUFFER_CAPACITY, Iterator, Status);
    if not ICUSucceeded(Status) or (ResultLen <= 0) then
      Exit;

    UFormatted := string(UnicodeToString(Buffer, ResultLen));
    CollectIteratorFieldSpans(Iterator, UFIELD_CATEGORY_DATE, Spans);
    Result := BuildPartsFromFieldSpans(UFormatted, Spans,
      UFIELD_CATEGORY_DATE, 0, DateFieldToPartType, AParts);
    if Result then
      PadTwoDigitHourParts(AParts, AOptions);
  finally
    IntlFunctions.UfieldpositerClose(Iterator);
  end;
end;

function TryICUFormatDateTimeToPartsWithFormatter(
  const AFormatter: TIntlDateTimeFormatter; AMillis: Double;
  const AOptions: TIntlDateTimeFormatOptions;
  out AParts: TIntlFormatPartArray): Boolean;
begin
  Result := FormatDatePartsRaw(AFormatter, AMillis, AOptions, AParts);
  if Result then
    ApplyCLDREras(AFormatter, AMillis, AOptions, AParts);
end;

function TryICUFormatDateTime(const ALocale: string; AMillis: Double;
  const AOptions: TIntlDateTimeFormatOptions; out AFormatted: string): Boolean;
var
  Formatter: TIntlDateTimeFormatter;
  ShouldClose: Boolean;
begin
  if not TryAcquireDateTimeFormatter(ALocale, AOptions, Formatter,
    ShouldClose) then
  begin
    AFormatted := '';
    Exit(False);
  end;
  try
    Result := TryICUFormatDateTimeWithFormatter(Formatter, AMillis, AOptions,
      AFormatted);
  finally
    if ShouldClose then
      ICUCloseDateTimeFormatter(Formatter);
  end;
end;

function TryICUFormatDateTimeToParts(const ALocale: string; AMillis: Double;
  const AOptions: TIntlDateTimeFormatOptions; out AParts: TIntlFormatPartArray): Boolean;
var
  Formatter: TIntlDateTimeFormatter;
  ShouldClose: Boolean;
begin
  if not TryAcquireDateTimeFormatter(ALocale, AOptions, Formatter,
    ShouldClose) then
  begin
    SetLength(AParts, 0);
    Exit(False);
  end;
  try
    Result := TryICUFormatDateTimeToPartsWithFormatter(Formatter, AMillis,
      AOptions, AParts);
  finally
    if ShouldClose then
      ICUCloseDateTimeFormatter(Formatter);
  end;
end;

function OpenDateIntervalFormatter(const ALocale: string;
  const AOptions: TIntlDateTimeFormatOptions; out AFormatter: Pointer): Boolean;
var
  Status: TICUErrorCode;
  EffectiveLocale: string;
  LocaleBytes: TBytes;
  SkeletonUnicode, TzUnicode: string;
  TzPtr: PUChar;
  TzLen: LongInt;
begin
  Result := False;
  AFormatter := nil;

  if not Assigned(IntlFunctions.UdtitvfmtOpen) or
     not Assigned(IntlFunctions.UdtitvfmtClose) then
    Exit;

  if AOptions.TimeZone <> '' then
  begin
    TzUnicode := string(AOptions.TimeZone);
    TzPtr := PWideChar(TzUnicode);
    TzLen := Length(TzUnicode);
  end
  else
  begin
    TzPtr := nil;
    TzLen := -1;
  end;

  EffectiveLocale := ApplyDateTimeLocaleOptions(ALocale, AOptions);
  if not TryEncodeASCIIBytes(EffectiveLocale, LocaleBytes) then
    Exit;
  SkeletonUnicode := string(BuildDateTimeSkeleton(AOptions));
  Status := ICU_SUCCESS;
  AFormatter := IntlFunctions.UdtitvfmtOpen(BytePointer(LocaleBytes),
    PWideChar(SkeletonUnicode), Length(SkeletonUnicode), TzPtr, TzLen, Status);
  Result := ICUOpened(Status, AFormatter, IntlFunctions.UdtitvfmtClose);
end;

// A calendar of ALocale's calendar type in the options' time zone at AMillis,
// its switch to the Julian calendar moved to ICU's earliest instant (the
// proleptic Gregorian calendar ECMA-402 requires); nil when ICU cannot.
function OpenProlepticCalendar(const ALocaleBytes: TBytes;
  const AOptions: TIntlDateTimeFormatOptions; AMillis: Double): Pointer;
const
  ICU_MIN_MILLIS = -184303902528000000.0;
var
  Status: TICUErrorCode;
  TzUnicode: string;
  TzPtr: PUChar;
  TzLen: LongInt;
begin
  Result := nil;
  if AOptions.TimeZone <> '' then
  begin
    TzUnicode := string(AOptions.TimeZone);
    TzPtr := PWideChar(TzUnicode);
    TzLen := Length(TzUnicode);
  end
  else
  begin
    TzPtr := nil;
    TzLen := 0;
  end;
  Status := ICU_SUCCESS;
  Result := IntlFunctions.UcalOpen(TzPtr, TzLen, BytePointer(ALocaleBytes), 0,
    Status);
  if not ICUSucceeded(Status) or not Assigned(Result) then
  begin
    if Assigned(Result) then
      IntlFunctions.UcalClose(Result);
    Exit(nil);
  end;
  // a calendar that is not Gregorian ignores the change
  IntlFunctions.UcalSetGregorianChange(Result, ICU_MIN_MILLIS, Status);
  Status := ICU_SUCCESS;
  IntlFunctions.UcalSetMillis(Result, AMillis, Status);
  if not ICUSucceeded(Status) then
  begin
    IntlFunctions.UcalClose(Result);
    Result := nil;
  end;
end;

// A date range formatted from two proleptic calendars (see
// OpenProlepticCalendar), as a string and its parts. False when this ICU lacks
// udtitvfmt_formatCalendarToResult; the millisecond path is the fallback.
function TryFormatRangeOfCalendars(const ALocale: string; AStartMillis,
  AEndMillis: Double; const AOptions: TIntlDateTimeFormatOptions;
  out AFormatted: string; out AParts: TIntlFormatPartArray): Boolean;
var
  Status: TICUErrorCode;
  Formatter, RangeResult, FormattedValue, FromCal, ToCal: Pointer;
  LocaleBytes: TBytes;
begin
  Result := False;
  AFormatted := '';
  SetLength(AParts, 0);
  if not (Assigned(IntlFunctions.UdtitvfmtFormatCalendarToResult) and
     Assigned(IntlFunctions.UcalOpen) and Assigned(IntlFunctions.UcalClose) and
     Assigned(IntlFunctions.UcalSetMillis) and
     Assigned(IntlFunctions.UcalSetGregorianChange) and
     Assigned(IntlFunctions.UdtitvfmtOpenResult) and
     Assigned(IntlFunctions.UdtitvfmtResultAsValue) and
     Assigned(IntlFunctions.UdtitvfmtCloseResult)) then
    Exit;
  if not TryEncodeASCIIBytes(ApplyDateTimeLocaleOptions(ALocale, AOptions),
     LocaleBytes) then
    Exit;
  if not OpenDateIntervalFormatter(ALocale, AOptions, Formatter) then
    Exit;
  FromCal := nil;
  ToCal := nil;
  RangeResult := nil;
  try
    FromCal := OpenProlepticCalendar(LocaleBytes, AOptions, AStartMillis);
    ToCal := OpenProlepticCalendar(LocaleBytes, AOptions, AEndMillis);
    if not Assigned(FromCal) or not Assigned(ToCal) then
      Exit;
    Status := ICU_SUCCESS;
    RangeResult := IntlFunctions.UdtitvfmtOpenResult(Status);
    if not ICUSucceeded(Status) or not Assigned(RangeResult) then
      Exit;
    IntlFunctions.UdtitvfmtFormatCalendarToResult(Formatter, FromCal, ToCal,
      RangeResult, Status);
    if not ICUSucceeded(Status) then
      Exit;
    FormattedValue := IntlFunctions.UdtitvfmtResultAsValue(RangeResult, Status);
    if not ICUSucceeded(Status) or not Assigned(FormattedValue) then
      Exit;
    Result := FormattedValueToParts(FormattedValue, UFIELD_CATEGORY_DATE,
      UFIELD_CATEGORY_DATE_INTERVAL_SPAN, DateFieldToPartType,
      AFormatted, AParts);
  finally
    if Assigned(RangeResult) then
      IntlFunctions.UdtitvfmtCloseResult(RangeResult);
    if Assigned(FromCal) then
      IntlFunctions.UcalClose(FromCal);
    if Assigned(ToCal) then
      IntlFunctions.UcalClose(ToCal);
    IntlFunctions.UdtitvfmtClose(Formatter);
  end;
end;

function TryICUFormatDateTimeRange(const ALocale: string; AStartMillis, AEndMillis: Double;
  const AOptions: TIntlDateTimeFormatOptions; out AFormatted: string): Boolean;
var
  Status: TICUErrorCode;
  Formatter: Pointer;
  Parts: TIntlFormatPartArray;
  Buffer: array[0..FORMAT_BUFFER_CAPACITY - 1] of WideChar;
  ResultLen: LongInt;
begin
  Result := False;
  AFormatted := '';

  if not EnsureLoaded then
    Exit;
  if TryFormatRangeOfCalendars(ALocale, AStartMillis, AEndMillis, AOptions,
     AFormatted, Parts) then
    Exit(True);
  if not Assigned(IntlFunctions.UdtitvfmtFormat) then
    Exit;

  if not OpenDateIntervalFormatter(ALocale, AOptions, Formatter) then
    Exit;
  try
    FillChar(Buffer, SizeOf(Buffer), 0);
    Status := ICU_SUCCESS;
    ResultLen := IntlFunctions.UdtitvfmtFormat(Formatter, AStartMillis,
      AEndMillis, @Buffer[0], FORMAT_BUFFER_CAPACITY, nil, Status);
    if not ICUSucceeded(Status) or (ResultLen <= 0) then
      Exit;

    AFormatted := UnicodeToString(Buffer, ResultLen);
    Result := True;
  finally
    IntlFunctions.UdtitvfmtClose(Formatter);
  end;
end;

function TryICUFormatDateTimeRangeToParts(const ALocale: string; AStartMillis, AEndMillis: Double;
  const AOptions: TIntlDateTimeFormatOptions; out AParts: TIntlFormatPartArray): Boolean;
var
  Status: TICUErrorCode;
  Formatter, RangeResult, FormattedValue: Pointer;
  Formatted: string;
begin
  Result := False;
  SetLength(AParts, 0);

  if not EnsureLoaded then
    Exit;
  if TryFormatRangeOfCalendars(ALocale, AStartMillis, AEndMillis, AOptions,
     Formatted, AParts) then
    Exit(True);
  if not Assigned(IntlFunctions.UdtitvfmtOpenResult) or
     not Assigned(IntlFunctions.UdtitvfmtFormatToResult) or
     not Assigned(IntlFunctions.UdtitvfmtResultAsValue) or
     not Assigned(IntlFunctions.UdtitvfmtCloseResult) then
    Exit;

  if not OpenDateIntervalFormatter(ALocale, AOptions, Formatter) then
    Exit;
  try
    Status := ICU_SUCCESS;
    RangeResult := IntlFunctions.UdtitvfmtOpenResult(Status);
    if not ICUSucceeded(Status) or not Assigned(RangeResult) then
      Exit;
    try
      Status := ICU_SUCCESS;
      IntlFunctions.UdtitvfmtFormatToResult(Formatter, AStartMillis,
        AEndMillis, RangeResult, Status);
      if not ICUSucceeded(Status) then
        Exit;

      Status := ICU_SUCCESS;
      FormattedValue := IntlFunctions.UdtitvfmtResultAsValue(RangeResult, Status);
      if not ICUSucceeded(Status) or not Assigned(FormattedValue) then
        Exit;

      Result := FormattedValueToParts(FormattedValue, UFIELD_CATEGORY_DATE,
        UFIELD_CATEGORY_DATE_INTERVAL_SPAN, DateFieldToPartType,
        Formatted, AParts);
    finally
      IntlFunctions.UdtitvfmtCloseResult(RangeResult);
    end;
  finally
    IntlFunctions.UdtitvfmtClose(Formatter);
  end;
end;

{ ALocale's plural rules, which the caller closes with UplrulesClose; nil when
  ICU cannot give them }
function OpenICUPluralRules(const ALocale: string;
  const APluralType: TIntlPluralType): Pointer;
var
  Status: TICUErrorCode;
  LocaleBytes: TBytes;
  ICUType: LongInt;
begin
  Result := nil;
  if not Assigned(IntlFunctions.UplrulesOpenForType) or
     not Assigned(IntlFunctions.UplrulesClose) then
    Exit;
  if not TryEncodeASCIIBytes(ALocale, LocaleBytes) then
    Exit;
  if APluralType = iptOrdinal then
    ICUType := UPLURAL_TYPE_ORDINAL
  else
    ICUType := UPLURAL_TYPE_CARDINAL;
  Status := ICU_SUCCESS;
  Result := IntlFunctions.UplrulesOpenForType(BytePointer(LocaleBytes),
    ICUType, Status);
  if not ICUSucceeded(Status) then
    Result := nil;
end;

function TryICUSelectPlural(const ALocale: string; AValue: Double;
  APluralType: TIntlPluralType; out ACategory: string): Boolean;
var
  Status: TICUErrorCode;
  Rules: Pointer;
  Buffer: array[0..PLURAL_KEYWORD_CAPACITY - 1] of WideChar;
  ResultLen: LongInt;
begin
  Result := False;
  ACategory := 'other';

  if not EnsureLoaded then
    Exit;

  if not Assigned(IntlFunctions.UplrulesSelect) then
    Exit;

  Rules := OpenICUPluralRules(ALocale, APluralType);
  if not Assigned(Rules) then
    Exit;

  try
    FillChar(Buffer, SizeOf(Buffer), 0);
    Status := ICU_SUCCESS;
    ResultLen := IntlFunctions.UplrulesSelect(Rules, AValue,
      @Buffer[0], PLURAL_KEYWORD_CAPACITY, Status);
    if not ICUSucceeded(Status) or (ResultLen <= 0) then
      Exit;

    ACategory := UnicodeToString(Buffer, ResultLen);
    Result := True;
  finally
    IntlFunctions.UplrulesClose(Rules);
  end;
end;

function TryICUSelectPluralDecimal(const ALocale, AValue: string;
  const AOptions: TIntlNumberFormatOptions; APluralType: TIntlPluralType;
  out ACategory: string): Boolean;
var
  Status: TICUErrorCode;
  Rules, Formatter, Formatted: Pointer;
  Buffer: array[0..PLURAL_KEYWORD_CAPACITY - 1] of WideChar;
  ResultLen: LongInt;
  LocaleBytes, ValueBytes: TBytes;
  Skeleton: string;
begin
  Result := False;
  ACategory := 'other';
  if not EnsureLoaded then
    Exit;
  if not Assigned(IntlFunctions.UplrulesSelectFormatted) or
     not Assigned(IntlFunctions.UnumfOpenForSkeletonAndLocale) or
     not Assigned(IntlFunctions.UnumfOpenResult) or
     not Assigned(IntlFunctions.UnumfFormatDecimal) or
     not Assigned(IntlFunctions.UnumfClose) or
     not Assigned(IntlFunctions.UnumfCloseResult) then
    Exit;
  if not TryEncodeASCIIBytes(ALocale, LocaleBytes) or
     not TryEncodeASCIIBytes(AValue, ValueBytes) then
    Exit;

  { the plural operands (visible fraction digits, a compact exponent) come
    from the number as the digit options round it, not from the value }
  Skeleton := string(BuildNumberSkeleton(AOptions));
  Status := ICU_SUCCESS;
  Formatter := IntlFunctions.UnumfOpenForSkeletonAndLocale(PWideChar(Skeleton),
    Length(Skeleton), BytePointer(LocaleBytes), Status);
  if not ICUOpened(Status, Formatter, IntlFunctions.UnumfClose) then
    Exit;
  Formatted := nil;
  Rules := nil;
  try
    Formatted := IntlFunctions.UnumfOpenResult(Status);
    if not ICUSucceeded(Status) or not Assigned(Formatted) then
      Exit;
    IntlFunctions.UnumfFormatDecimal(Formatter, BytePointer(ValueBytes),
      Length(ValueBytes) - 1, Formatted, Status);
    if not ICUSucceeded(Status) then
      Exit;
    Rules := OpenICUPluralRules(ALocale, APluralType);
    if not Assigned(Rules) then
      Exit;
    FillChar(Buffer, SizeOf(Buffer), 0);
    ResultLen := IntlFunctions.UplrulesSelectFormatted(Rules, Formatted,
      @Buffer[0], PLURAL_KEYWORD_CAPACITY, Status);
    if not ICUSucceeded(Status) or (ResultLen <= 0) then
      Exit;
    ACategory := UnicodeToString(Buffer, ResultLen);
    Result := True;
  finally
    if Assigned(Rules) then
      IntlFunctions.UplrulesClose(Rules);
    if Assigned(Formatted) then
      IntlFunctions.UnumfCloseResult(Formatted);
    IntlFunctions.UnumfClose(Formatter);
  end;
end;

function TryICUGetPluralCategories(const ALocale: string;
  const APluralType: TIntlPluralType;
  out ACategories: Goccia.IntlTypes.TStringArray): Boolean;
var
  Status: TICUErrorCode;
  Rules, Enumeration: Pointer;
begin
  Result := False;
  SetLength(ACategories, 0);

  if not EnsureLoaded or
     (not Assigned(IntlFunctions.UplrulesGetKeywords)) then
    Exit;

  Rules := OpenICUPluralRules(ALocale, APluralType);
  if not Assigned(Rules) then
    Exit;
  try
    Status := ICU_SUCCESS;
    Enumeration := IntlFunctions.UplrulesGetKeywords(Rules, Status);
    if not ICUSucceeded(Status) or not Assigned(Enumeration) then
      Exit;
    Result := TryICUEnumerationToArray(Enumeration, ACategories);
  finally
    IntlFunctions.UplrulesClose(Rules);
  end;
end;

function TryICUGetDisplayName(const ALocale, ACode: string;
  ADisplayType: TIntlDisplayNameType; AStyle: TIntlDisplayNameStyle;
  out AName: string): Boolean;
var
  Status: TICUErrorCode;
  Buffer: array[0..DISPLAY_BUFFER_CAPACITY - 1] of WideChar;
  ResultLen: LongInt;
  LocaleBytes, CodeBytes: TBytes;
  DisplayFn: TUlocGetDisplayName;
  CurrencyCode: string;
  CurrencyName: PUChar;
  IsChoiceFormat: ByteBool;
  LocaleId: string;
  CurrencyNameStyle: LongInt;
begin
  Result := False;
  AName := '';

  if not EnsureLoaded then
    Exit;

  if not TryEncodeASCIIBytes(ALocale, LocaleBytes) or
     not TryEncodeASCIIBytes(ACode, CodeBytes) then
    Exit;
  LocaleId := '';

  if ADisplayType = idntCurrency then
  begin
    case AStyle of
      idnsLong, idnsShort, idnsNarrow: CurrencyNameStyle := UCURR_LONG_NAME;
    else
      CurrencyNameStyle := UCURR_LONG_NAME;
    end;
    CurrencyCode := string(UpperCase(ACode));
    Status := ICU_SUCCESS;
    ResultLen := 0;
    IsChoiceFormat := False;
    CurrencyName := IntlFunctions.UcurrGetName(PWideChar(CurrencyCode),
      BytePointer(LocaleBytes), CurrencyNameStyle, @IsChoiceFormat,
      @ResultLen, Status);
    if not ICUSucceeded(Status) or not Assigned(CurrencyName) or (ResultLen <= 0) then
      Exit;

    AName := UnicodePointerToString(CurrencyName, ResultLen);
    if SameText(AName, string(CurrencyCode)) then
      Exit;
    Result := True;
    Exit;
  end;

  case ADisplayType of
    idntLanguage: DisplayFn := TUlocGetDisplayName(IntlFunctions.UlocGetDisplayLanguage);
    idntRegion:
      begin
        DisplayFn := TUlocGetDisplayName(IntlFunctions.UlocGetDisplayCountry);
        LocaleId := '_' + ACode;
      end;
    idntScript:
      begin
        DisplayFn := TUlocGetDisplayName(IntlFunctions.UlocGetDisplayScript);
        LocaleId := '_' + ACode;
      end;
  else
    DisplayFn := IntlFunctions.UlocGetDisplayName;
  end;

  if LocaleId <> '' then
  begin
    if not TryEncodeASCIIBytes(LocaleId, CodeBytes) then
      Exit;
  end;

  FillChar(Buffer, SizeOf(Buffer), 0);
  Status := ICU_SUCCESS;
  ResultLen := DisplayFn(BytePointer(CodeBytes), BytePointer(LocaleBytes),
    @Buffer[0], DISPLAY_BUFFER_CAPACITY, Status);
  if not ICUSucceeded(Status) or (ResultLen <= 0) then
    Exit;

  AName := UnicodeToString(Buffer, ResultLen);
  Result := True;
end;

function SegmenterGranularityToICU(AGranularity: TIntlSegmenterGranularity): LongInt;
begin
  case AGranularity of
    isgGrapheme: Result := UBRK_CHARACTER;
    isgWord: Result := UBRK_WORD;
    isgSentence: Result := UBRK_SENTENCE;
  else
    Result := UBRK_CHARACTER;
  end;
end;

function TryICUGetCurrencyCodes(out ACodes: Goccia.IntlTypes.TStringArray): Boolean;
const
  UCURR_ALL = $7FFFFFFF;
var
  Status: TICUErrorCode;
  Enumeration: Pointer;
begin
  SetLength(ACodes, 0);
  Result := False;
  if not EnsureLoaded or not Assigned(IntlFunctions.UcurrOpenISOCurrencies) then
    Exit;
  Status := ICU_SUCCESS;
  Enumeration := IntlFunctions.UcurrOpenISOCurrencies(UCURR_ALL, Status);
  if not ICUSucceeded(Status) or not Assigned(Enumeration) then
    Exit;
  Result := TryICUEnumerationToArray(Enumeration, ACodes);
end;

function TryICUCreateBreakIterator(const ALocale: string;
  AGranularity: TIntlSegmenterGranularity; const AText: string;
  out AIterator: TIntlBreakIterator): Boolean;
var
  Status: TICUErrorCode;
  LocaleBytes: TBytes;
begin
  Result := False;
  AIterator.Handle := nil;
  AIterator.Text := AText;

  if not EnsureLoaded then
    Exit;

  if not Assigned(IntlFunctions.UbrkOpen) then
    Exit;

  if not TryEncodeASCIIBytes(ALocale, LocaleBytes) then
    Exit;
  Status := ICU_SUCCESS;

  AIterator.Handle := IntlFunctions.UbrkOpen(
    SegmenterGranularityToICU(AGranularity),
    BytePointer(LocaleBytes),
    PWideChar(AText), Length(AText), Status);

  Result := ICUSucceeded(Status) and Assigned(AIterator.Handle);
end;

function TryICUBreakIteratorNext(var AIterator: TIntlBreakIterator;
  out APosition: Integer): Boolean;
begin
  Result := False;
  APosition := UBRK_DONE;

  if not Assigned(AIterator.Handle) or not Assigned(IntlFunctions.UbrkNext) then
    Exit;

  APosition := IntlFunctions.UbrkNext(AIterator.Handle);
  Result := APosition <> UBRK_DONE;
end;

function TryICUBreakIteratorGetRuleStatus(var AIterator: TIntlBreakIterator): Integer;
begin
  if Assigned(AIterator.Handle) and Assigned(IntlFunctions.UbrkGetRuleStatus) then
    Result := IntlFunctions.UbrkGetRuleStatus(AIterator.Handle)
  else
    Result := 0;
end;

procedure ICUBreakIteratorClose(var AIterator: TIntlBreakIterator);
begin
  if Assigned(AIterator.Handle) and Assigned(IntlFunctions.UbrkClose) then
    IntlFunctions.UbrkClose(AIterator.Handle);
  AIterator.Handle := nil;
  AIterator.Text := '';
end;

function ListTypeToICU(AType: TIntlListFormatType): LongInt;
begin
  case AType of
    ilftConjunction: Result := ULISTFMT_TYPE_AND;
    ilftDisjunction: Result := ULISTFMT_TYPE_OR;
    ilftUnit: Result := ULISTFMT_TYPE_UNITS;
  else
    Result := ULISTFMT_TYPE_AND;
  end;
end;

function ListStyleToICU(AStyle: TIntlListFormatStyle): LongInt;
begin
  case AStyle of
    ilfsLong: Result := ULISTFMT_WIDTH_WIDE;
    ilfsShort: Result := ULISTFMT_WIDTH_SHORT;
    ilfsNarrow: Result := ULISTFMT_WIDTH_NARROW;
  else
    Result := ULISTFMT_WIDTH_WIDE;
  end;
end;

function RelativeTimeStyleToICU(AStyle: TIntlRelativeTimeStyle): LongInt;
begin
  case AStyle of
    irtsShort: Result := URELDATEFMT_STYLE_SHORT;
    irtsNarrow: Result := URELDATEFMT_STYLE_NARROW;
  else
    Result := URELDATEFMT_STYLE_LONG;
  end;
end;

function TryICUFormatList(const ALocale: string; const AItems: Goccia.IntlTypes.TStringArray;
  AListType: TIntlListFormatType; AListStyle: TIntlListFormatStyle;
  out AFormatted: string): Boolean;
var
  Status: TICUErrorCode;
  Listfmt: Pointer;
  Buffer: array[0..FORMAT_BUFFER_CAPACITY - 1] of WideChar;
  ResultLen: LongInt;
  LocaleBytes: TBytes;
  UStrings: array of string;
  UPtrs: array of PUChar;
  ULens: array of LongInt;
  I: Integer;
begin
  Result := False;
  AFormatted := '';

  if not EnsureLoaded then
    Exit;

  if not Assigned(IntlFunctions.UlistfmtOpenForType) or
     not Assigned(IntlFunctions.UlistfmtClose) or
     not Assigned(IntlFunctions.UlistfmtFormat) then
    Exit;

  if not TryEncodeASCIIBytes(ALocale, LocaleBytes) then
    Exit;
  Status := ICU_SUCCESS;
  Listfmt := IntlFunctions.UlistfmtOpenForType(BytePointer(LocaleBytes),
    ListTypeToICU(AListType), ListStyleToICU(AListStyle), Status);
  if not ICUOpened(Status, Listfmt, IntlFunctions.UlistfmtClose) then
    Exit;

  try
    SetLength(UStrings, Length(AItems));
    SetLength(UPtrs, Length(AItems));
    SetLength(ULens, Length(AItems));
    for I := 0 to High(AItems) do
    begin
      UStrings[I] := string(AItems[I]);
      UPtrs[I] := PWideChar(UStrings[I]);
      ULens[I] := Length(UStrings[I]);
    end;

    FillChar(Buffer, SizeOf(Buffer), 0);
    Status := ICU_SUCCESS;

    if Length(AItems) > 0 then
      ResultLen := IntlFunctions.UlistfmtFormat(Listfmt,
        @UPtrs[0], @ULens[0], Length(AItems),
        @Buffer[0], FORMAT_BUFFER_CAPACITY, Status)
    else
      ResultLen := IntlFunctions.UlistfmtFormat(Listfmt,
        nil, nil, 0,
        @Buffer[0], FORMAT_BUFFER_CAPACITY, Status);

    if not ICUSucceeded(Status) or (ResultLen <= 0) then
      Exit;

    AFormatted := UnicodeToString(Buffer, ResultLen);
    Result := True;
  finally
    IntlFunctions.UlistfmtClose(Listfmt);
  end;
end;

function TryICUFormatListToParts(const ALocale: string;
  const AItems: Goccia.IntlTypes.TStringArray; AListType: TIntlListFormatType;
  AListStyle: TIntlListFormatStyle; out AParts: TIntlFormatPartArray): Boolean;
var
  Status: TICUErrorCode;
  Listfmt, ListResult, FormattedValue: Pointer;
  LocaleBytes: TBytes;
  UStrings: array of string;
  UPtrs: array of PUChar;
  ULens: array of LongInt;
  I: Integer;
  Formatted: string;
begin
  Result := False;
  SetLength(AParts, 0);

  if not EnsureLoaded then
    Exit;

  if not Assigned(IntlFunctions.UlistfmtOpenForType) or
     not Assigned(IntlFunctions.UlistfmtClose) or
     not Assigned(IntlFunctions.UlistfmtOpenResult) or
     not Assigned(IntlFunctions.UlistfmtCloseResult) or
     not Assigned(IntlFunctions.UlistfmtFormatStringsToResult) or
     not Assigned(IntlFunctions.UlistfmtResultAsValue) then
    Exit;

  if not TryEncodeASCIIBytes(ALocale, LocaleBytes) then
    Exit;
  Status := ICU_SUCCESS;
  Listfmt := IntlFunctions.UlistfmtOpenForType(BytePointer(LocaleBytes),
    ListTypeToICU(AListType), ListStyleToICU(AListStyle), Status);
  if not ICUOpened(Status, Listfmt, IntlFunctions.UlistfmtClose) then
    Exit;

  try
    SetLength(UStrings, Length(AItems));
    SetLength(UPtrs, Length(AItems));
    SetLength(ULens, Length(AItems));
    for I := 0 to High(AItems) do
    begin
      UStrings[I] := string(AItems[I]);
      UPtrs[I] := PWideChar(UStrings[I]);
      ULens[I] := Length(UStrings[I]);
    end;

    Status := ICU_SUCCESS;
    ListResult := IntlFunctions.UlistfmtOpenResult(Status);
    if not ICUSucceeded(Status) or not Assigned(ListResult) then
      Exit;
    try
      Status := ICU_SUCCESS;
      if Length(AItems) > 0 then
        IntlFunctions.UlistfmtFormatStringsToResult(Listfmt,
          @UPtrs[0], @ULens[0], Length(AItems), ListResult, Status)
      else
        IntlFunctions.UlistfmtFormatStringsToResult(Listfmt,
          nil, nil, 0, ListResult, Status);
      if not ICUSucceeded(Status) then
        Exit;

      Status := ICU_SUCCESS;
      FormattedValue := IntlFunctions.UlistfmtResultAsValue(ListResult, Status);
      if not ICUSucceeded(Status) or not Assigned(FormattedValue) then
        Exit;

      Result := FormattedValueToParts(FormattedValue, UFIELD_CATEGORY_LIST,
        0, ListFieldToPartType, Formatted, AParts);
    finally
      IntlFunctions.UlistfmtCloseResult(ListResult);
    end;
  finally
    IntlFunctions.UlistfmtClose(Listfmt);
  end;
end;

function RelativeTimeUnitToICU(AUnit: TIntlRelativeTimeUnit): LongInt;
begin
  case AUnit of
    irtuSecond: Result := UDAT_RELATIVE_SECONDS;
    irtuMinute: Result := UDAT_RELATIVE_MINUTES;
    irtuHour: Result := UDAT_RELATIVE_HOURS;
    irtuDay: Result := UDAT_RELATIVE_DAYS;
    irtuWeek: Result := UDAT_RELATIVE_WEEKS;
    irtuMonth: Result := UDAT_RELATIVE_MONTHS;
    irtuYear: Result := UDAT_RELATIVE_YEARS;
    irtuQuarter: Result := UDAT_RELATIVE_QUARTERS;
  else
    Result := UDAT_RELATIVE_DAYS;
  end;
end;

function RelativeTimeUnitToPartUnit(AUnit: TIntlRelativeTimeUnit): string;
begin
  case AUnit of
    irtuSecond: Result := 'second';
    irtuMinute: Result := 'minute';
    irtuHour: Result := 'hour';
    irtuDay: Result := 'day';
    irtuWeek: Result := 'week';
    irtuMonth: Result := 'month';
    irtuQuarter: Result := 'quarter';
    irtuYear: Result := 'year';
  else
    Result := 'day';
  end;
end;

function TryICUFormatRelativeTime(const ALocale: string; AValue: Double;
  AUnit: TIntlRelativeTimeUnit; ANumeric: TIntlRelativeTimeNumeric;
  AStyle: TIntlRelativeTimeStyle; out AFormatted: string): Boolean;
var
  Status: TICUErrorCode;
  Reldatefmt: Pointer;
  Buffer: array[0..FORMAT_BUFFER_CAPACITY - 1] of WideChar;
  ResultLen: LongInt;
  LocaleBytes: TBytes;
begin
  Result := False;
  AFormatted := '';

  if not EnsureLoaded then
    Exit;

  if not Assigned(IntlFunctions.UreldatefmtOpen) or
     not Assigned(IntlFunctions.UreldatefmtClose) or
     not Assigned(IntlFunctions.UreldatefmtFormatNumeric) then
    Exit;

  if (ANumeric = irtnAuto) and not Assigned(IntlFunctions.UreldatefmtFormat) then
    Exit;

  if not TryEncodeASCIIBytes(ALocale, LocaleBytes) then
    Exit;
  Status := ICU_SUCCESS;
  Reldatefmt := IntlFunctions.UreldatefmtOpen(BytePointer(LocaleBytes),
    nil, RelativeTimeStyleToICU(AStyle), 0, Status);
  if not ICUOpened(Status, Reldatefmt, IntlFunctions.UreldatefmtClose) then
    Exit;

  try
    FillChar(Buffer, SizeOf(Buffer), 0);
    Status := ICU_SUCCESS;
    if ANumeric = irtnAuto then
      ResultLen := IntlFunctions.UreldatefmtFormat(Reldatefmt,
        AValue, RelativeTimeUnitToICU(AUnit),
        @Buffer[0], FORMAT_BUFFER_CAPACITY, Status)
    else
      ResultLen := IntlFunctions.UreldatefmtFormatNumeric(Reldatefmt,
        AValue, RelativeTimeUnitToICU(AUnit),
        @Buffer[0], FORMAT_BUFFER_CAPACITY, Status);
    if not ICUSucceeded(Status) or (ResultLen <= 0) then
      Exit;

    AFormatted := UnicodeToString(Buffer, ResultLen);
    Result := True;
  finally
    IntlFunctions.UreldatefmtClose(Reldatefmt);
  end;
end;

function TryICUFormatRelativeTimeToParts(const ALocale: string; AValue: Double;
  AUnit: TIntlRelativeTimeUnit; ANumeric: TIntlRelativeTimeNumeric;
  AStyle: TIntlRelativeTimeStyle; out AParts: TIntlFormatPartArray): Boolean;
var
  Status: TICUErrorCode;
  Reldatefmt, RelativeResult, FormattedValue: Pointer;
  LocaleBytes: TBytes;
  Formatted: string;
  Spans: TICUFieldSpanArray;
begin
  Result := False;
  SetLength(AParts, 0);

  if not EnsureLoaded then
    Exit;

  if not Assigned(IntlFunctions.UreldatefmtOpen) or
     not Assigned(IntlFunctions.UreldatefmtClose) or
     not Assigned(IntlFunctions.UreldatefmtOpenResult) or
     not Assigned(IntlFunctions.UreldatefmtCloseResult) or
     not Assigned(IntlFunctions.UreldatefmtFormatNumericToResult) or
     not Assigned(IntlFunctions.UreldatefmtResultAsValue) then
    Exit;

  if (ANumeric = irtnAuto) and not Assigned(IntlFunctions.UreldatefmtFormatToResult) then
    Exit;

  if not TryEncodeASCIIBytes(ALocale, LocaleBytes) then
    Exit;
  Status := ICU_SUCCESS;
  Reldatefmt := IntlFunctions.UreldatefmtOpen(BytePointer(LocaleBytes),
    nil, RelativeTimeStyleToICU(AStyle), 0, Status);
  if not ICUOpened(Status, Reldatefmt, IntlFunctions.UreldatefmtClose) then
    Exit;

  try
    Status := ICU_SUCCESS;
    RelativeResult := IntlFunctions.UreldatefmtOpenResult(Status);
    if not ICUSucceeded(Status) or not Assigned(RelativeResult) then
      Exit;
    try
      Status := ICU_SUCCESS;
      if ANumeric = irtnAuto then
        IntlFunctions.UreldatefmtFormatToResult(Reldatefmt,
          AValue, RelativeTimeUnitToICU(AUnit), RelativeResult, Status)
      else
        IntlFunctions.UreldatefmtFormatNumericToResult(Reldatefmt,
          AValue, RelativeTimeUnitToICU(AUnit), RelativeResult, Status);
      if not ICUSucceeded(Status) then
        Exit;

      Status := ICU_SUCCESS;
      FormattedValue := IntlFunctions.UreldatefmtResultAsValue(RelativeResult, Status);
      if not ICUSucceeded(Status) or not Assigned(FormattedValue) then
        Exit;

      if not FormattedValueToFieldSpans(FormattedValue, Formatted, Spans) then
        Exit;

      Result := BuildRelativeTimePartsFromFieldSpans(string(Formatted),
        Spans, RelativeTimeUnitToPartUnit(AUnit), AParts);
    finally
      IntlFunctions.UreldatefmtCloseResult(RelativeResult);
    end;
  finally
    IntlFunctions.UreldatefmtClose(Reldatefmt);
  end;
end;

function TryICUGetDefaultLocale(out ALocale: string): Boolean;
var
  Status: TICUErrorCode;
  DefaultId: PAnsiChar;
  TagBuf: array[0..LOCALE_ID_CAPACITY - 1] of AnsiChar;
  ResultLen: LongInt;
begin
  Result := False;
  ALocale := '';

  if not EnsureLoaded then
    Exit;

  if not Assigned(IntlFunctions.UlocGetDefault) then
    Exit;

  DefaultId := IntlFunctions.UlocGetDefault();
  if not Assigned(DefaultId) then
    Exit;
  if DefaultId[0] = #0 then
    Exit;

  FillChar(TagBuf, SizeOf(TagBuf), 0);
  Status := ICU_SUCCESS;
  ResultLen := IntlFunctions.UlocToLanguageTag(DefaultId, @TagBuf[0],
    LOCALE_ID_CAPACITY, False, Status);
  if not ICUSucceeded(Status) or (ResultLen <= 0) then
    Exit;

  ALocale := DecodeASCIIZ(@TagBuf[0]);
  Result := ALocale <> '';
end;

function TryICUNormalize(const AForm, AStr: string; out AResult: string): Boolean;
var
  Getter: TUnorm2GetInstance;
  Normalizer: Pointer;
  Status: TICUErrorCode;
  Source, Normalized: string;
  Buffer: array of WideChar;
  Capacity, ResultLen: LongInt;
begin
  Result := False;
  AResult := AStr;

  if not EnsureLoaded then
    Exit;

  if not Assigned(IntlFunctions.Unorm2Normalize) then
    Exit;

  Getter := nil;
  if AForm = 'NFC' then
    Getter := IntlFunctions.Unorm2GetNFCInstance
  else if AForm = 'NFD' then
    Getter := IntlFunctions.Unorm2GetNFDInstance
  else if AForm = 'NFKC' then
    Getter := IntlFunctions.Unorm2GetNFKCInstance
  else if AForm = 'NFKD' then
    Getter := IntlFunctions.Unorm2GetNFKDInstance;

  if not Assigned(Getter) then
    Exit;

  Status := ICU_SUCCESS;
  Normalizer := Getter(Status);
  if not ICUSucceeded(Status) or not Assigned(Normalizer) then
    Exit;

  Source := string(AStr);
  Capacity := Max(Length(Source) * 4 + 8, 8);
  repeat
    SetLength(Buffer, Capacity);
    Status := ICU_SUCCESS;
    ResultLen := IntlFunctions.Unorm2Normalize(Normalizer,
      PWideChar(Source), Length(Source), @Buffer[0], Capacity, Status);
    if (Status = ICU_BUFFER_OVERFLOW) or (ResultLen > Capacity) then
      Capacity := Max(ResultLen, Capacity * 2)
    else
      Break;
  until False;

  if not ICUSucceeded(Status) or (ResultLen < 0) then
    Exit;

  if ResultLen = 0 then
    AResult := ''
  else
  begin
    SetLength(Normalized, ResultLen);
    Move(Buffer[0], Normalized[1], ResultLen * SizeOf(WideChar));
    AResult := string(Normalized);
  end;
  Result := True;
end;

initialization
  {$I Goccia.IntlICU.ThreadState.inc}
  CriticalSectionInit(IntlInitLock);
  IntlLoadAttempted := False;
  IntlLoadSucceeded := False;
  FillChar(IntlFunctions, SizeOf(IntlFunctions), 0);
  RegisterThreadvarCleanup(@CloseCachedDateTimeFormatters);

finalization
  CloseCachedDateTimeFormatters;
  CriticalSectionDone(IntlInitLock);

{$ENDIF}

end.
