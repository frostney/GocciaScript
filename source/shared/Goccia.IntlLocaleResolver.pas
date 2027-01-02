unit Goccia.IntlLocaleResolver;

{$I Goccia.inc}

interface

uses
  Goccia.IntlTypes;

function CanonicalizeUnicodeLocaleId(const ATag: string): string;
{ the machine's locale }
function DefaultLocale: string;
{ [[AvailableLocales]]: ICU's locales, canonicalized, each with a script and a region without its script too, and the
  default, read once per process.
  Without ICU no locale is available. IsAvailableLocale takes a canonical tag without a Unicode extension; without
  AWithMachineLocale, for an engine whose default is another, a locale only the machine's setting names is not
  available. }
function HasAvailableLocales: Boolean;
function IsAvailableLocale(const ATag: string; const AWithMachineLocale: Boolean): Boolean;
{ the tag ICU lists the available locale ATag by: sr-Latn-ME for sr-ME, which ICU lists with its scripts only. Most are
  listed by their own tag, and a tag that is not available is returned as it is. }
function ListedLocale(const ATag: string): string;

implementation

uses
  SysUtils,

  Goccia.BCP47,
  Goccia.Intl.CLDRData,
  Goccia.IntlICU,
  Goccia.LazyPublishedCache,
  Goccia.OrderedStringMap;

type
  { canonical tags, each with a tag ICU lists it by: one of them, when ICU lists the region with several scripts, and
    '' for a tag that is there only as the machine's locale }
  TLocaleSet = TOrderedStringMap<string>;

var
  AvailableLocalesCache: TLazyPublishedCache<TLocaleSet>;

const
  { available although ICU does not list it }
  UNLISTED_AVAILABLE_LOCALE = 'ar-Latn';
  { the language of a CLDR alias rule that names none }
  EVERY_LANGUAGE = 'und';

// ECMA-402 ES2026 §9.2.3 LookupMatchingLocaleByPrefix(availableLocales, requestedLocales)
function LocaleWithoutUnicodeExtension(const AParsed: TBcp47Tag): string; overload;
var
  Parsed: TBcp47Tag;
  FilteredExtensions: TBcp47ExtensionArray;
  I, Count: Integer;
begin
  Result := '';
  if not AParsed.IsValid then
    Exit;

  Parsed := AParsed;
  Count := 0;
  SetLength(FilteredExtensions, Length(Parsed.Extensions));
  for I := 0 to High(Parsed.Extensions) do
  begin
    if Parsed.Extensions[I].Singleton = 'u' then
      Continue;
    FilteredExtensions[Count] := Parsed.Extensions[I];
    Inc(Count);
  end;
  SetLength(FilteredExtensions, Count);
  Parsed.Extensions := FilteredExtensions;

  Result := CanonicalizeBcp47Tag(Parsed);
end;

function LocaleWithoutUnicodeExtension(const ALocale: string): string; overload;
var
  Parsed: TBcp47Tag;
begin
  Parsed := ParseBcp47Tag(ALocale);
  Result := LocaleWithoutUnicodeExtension(Parsed);
end;

{ The language and region of a canonical tag of a language, a script and a
  region, or '' for any other tag. }
function LanguageAndRegion(const ATag: string): string;
const
  SCRIPT_LENGTH = 4;
var
  Script, Region: Integer;
begin
  Script := Pos('-', ATag) + 1;
  Region := Script + SCRIPT_LENGTH + 1;
  // what follows a script of a tag without extensions is a region, of at most
  // three characters, or a variant, which has more
  if (Script > 1) and (Length(ATag) >= Region + 1) and
     (Length(ATag) <= Region + 2) and (ATag[Region - 1] = '-') then
    Result := Copy(ATag, 1, Script - 1) + Copy(ATag, Region)
  else
    Result := '';
end;

function LoadAvailableLocales(const AKey: string;
  out ALocales: TLocaleSet): Boolean;
var
  Available: Goccia.IntlTypes.TStringArray;
  Canonical, WithoutScript: string;
  I: Integer;
begin
  ALocales := TLocaleSet.Create;
  if TryICUGetAvailableLocales(Available) then
  begin
    for I := 0 to High(Available) do
    begin
      // [[AvailableLocales]] holds no Unicode extension: ICU's en_US_POSIX
      // becomes en-US-u-va-posix, which is en-US once the extension goes
      Canonical := LocaleWithoutUnicodeExtension(
        CanonicalizeUnicodeLocaleId(Available[I]));
      if Canonical = '' then
        Continue;
      ALocales.Add(Canonical, Canonical);
      // ECMA-402 ES2026 §9.1: a locale with a language, a script and a region
      // is available without the script too
      WithoutScript := LanguageAndRegion(Canonical);
      if (WithoutScript <> '') and not ALocales.ContainsKey(WithoutScript) then
        ALocales.Add(WithoutScript, Canonical);
    end;
    ALocales.Add(UNLISTED_AVAILABLE_LOCALE, UNLISTED_AVAILABLE_LOCALE);
    Canonical := DefaultLocale;
    if not ALocales.ContainsKey(Canonical) then
      ALocales.Add(Canonical, '');
  end;
  // The set is authoritative even when empty: if ICU is unavailable the engine
  // resolves against an empty set and does not retry, so the load always
  // publishes a usable value.
  Result := True;
end;

function HasAvailableLocales: Boolean;
begin
  AvailableLocalesCache.Ensure('', @LoadAvailableLocales);
  Result := AvailableLocalesCache.Data.Count > 0;
end;

function IsAvailableLocale(const ATag: string; const AWithMachineLocale: Boolean): Boolean;
var
  Listed: string;
begin
  AvailableLocalesCache.Ensure('', @LoadAvailableLocales);
  Result := AvailableLocalesCache.Data.TryGetValue(ATag, Listed) and
    (AWithMachineLocale or (Listed <> ''));
end;

function ListedLocale(const ATag: string): string;
var
  Likely, LikelyListed: string;
begin
  AvailableLocalesCache.Ensure('', @LoadAvailableLocales);
  if not AvailableLocalesCache.Data.TryGetValue(ATag, Result) or
     (Result = '') then
    Exit(ATag);
  // ICU may list the region with several scripts. Its table of likely scripts
  // takes milliseconds to load, so only a tag that needs it asks for it
  if (Result <> ATag) and TryICUMaximizeLocale(ATag, Likely) and
     AvailableLocalesCache.Data.TryGetValue(Likely, LikelyListed) and
     (LikelyListed <> '') then
    Result := LikelyListed;
end;

function SplitBySeparator(const AValue: string; const ASeparator: Char): Goccia.IntlTypes.TStringArray;
var
  Count, StartIndex, Index: Integer;
begin
  Count := 0;
  SetLength(Result, 0);
  StartIndex := 1;

  for Index := 1 to Length(AValue) + 1 do
  begin
    if (Index > Length(AValue)) or (AValue[Index] = ASeparator) then
    begin
      if Index > StartIndex then
      begin
        Inc(Count);
        SetLength(Result, Count);
        Result[Count - 1] := Copy(AValue, StartIndex, Index - StartIndex);
      end;
      StartIndex := Index + 1;
    end;
  end;
end;

procedure RemoveVariant(var AParsed: TBcp47Tag; const AVariant: string);
var
  ReadIndex, WriteIndex: Integer;
begin
  WriteIndex := 0;
  for ReadIndex := 0 to High(AParsed.Variants) do
  begin
    if AParsed.Variants[ReadIndex] = AVariant then
      Continue;
    AParsed.Variants[WriteIndex] := AParsed.Variants[ReadIndex];
    Inc(WriteIndex);
  end;
  SetLength(AParsed.Variants, WriteIndex);
end;

function HasVariant(const AParsed: TBcp47Tag; const AVariant: string): Boolean;
var
  Variant: string;
begin
  for Variant in AParsed.Variants do
    if Variant = AVariant then
      Exit(True);
  Result := False;
end;

procedure AddVariant(var AParsed: TBcp47Tag; const AVariant: string);
begin
  if not HasVariant(AParsed, AVariant) then
    AParsed.Variants := Concat(AParsed.Variants, [AVariant]);
end;

{ Puts a rule's replacement in place of the fields the rule names, which the
  caller has taken out of AParsed: a script or region the tag still has stays,
  and so does its language under a rule for every language (`und`). }
procedure ApplyLanguageReplacement(var AParsed: TBcp47Tag;
  const AReplacement: string);
var
  Replacement: TBcp47Tag;
  Variant: string;
begin
  Replacement := ParseBcp47Tag(AReplacement);
  if Replacement.Language <> EVERY_LANGUAGE then
    AParsed.Language := Replacement.Language;
  if AParsed.Script = '' then
    AParsed.Script := Replacement.Script;
  if AParsed.Region = '' then
    AParsed.Region := Replacement.Region;
  for Variant in Replacement.Variants do
    AddVariant(AParsed, Variant);
end;

{ Applies the languageAlias rule that names ALanguage and one of the tag's
  variants (`hy-arevmda`). }
function ApplyLanguageVariantAlias(var AParsed: TBcp47Tag;
  const ALanguage: string): Boolean;
var
  Replacement, Variant: string;
begin
  for Variant in AParsed.Variants do
    if TryGetLanguageAlias(ALanguage + '-' + Variant, Replacement) then
    begin
      RemoveVariant(AParsed, Variant);
      ApplyLanguageReplacement(AParsed, Replacement);
      Exit(True);
    end;
  Result := False;
end;

{ Applies the first of CLDR's languageAlias rules for the tag's language or for
  two of its fields, those for two fields first (UTS #35). The rules for one
  variant of every language come after the region's (ApplyLocaleAliases). }
function ApplyLanguageAlias(var AParsed: TBcp47Tag): Boolean;
const
  { CLDR's one rule with two variants, `und-hepburn-heploc` }
  PAIRED_VARIANTS: array[0..1] of string = ('hepburn', 'heploc');
var
  Replacement: string;
begin
  Result := True;

  if (AParsed.Region <> '') and
     TryGetLanguageAlias(AParsed.Language + '-' + AParsed.Region, Replacement) then
  begin
    AParsed.Region := '';
    ApplyLanguageReplacement(AParsed, Replacement);
    Exit;
  end;

  if ApplyLanguageVariantAlias(AParsed, AParsed.Language) then
    Exit;

  if HasVariant(AParsed, PAIRED_VARIANTS[0]) and
     HasVariant(AParsed, PAIRED_VARIANTS[1]) and
     TryGetLanguageAlias(EVERY_LANGUAGE + '-' + PAIRED_VARIANTS[0] + '-' + PAIRED_VARIANTS[1],
       Replacement) then
  begin
    RemoveVariant(AParsed, PAIRED_VARIANTS[0]);
    RemoveVariant(AParsed, PAIRED_VARIANTS[1]);
    ApplyLanguageReplacement(AParsed, Replacement);
    Exit;
  end;

  Result := TryGetLanguageAlias(AParsed.Language, Replacement);
  if Result then
    ApplyLanguageReplacement(AParsed, Replacement);
end;

function ApplyScriptAlias(var AParsed: TBcp47Tag): Boolean;
var
  Replacement: string;
begin
  Result := (AParsed.Script <> '') and
    TryGetScriptAlias(AParsed.Script, Replacement);
  if Result then
    AParsed.Script := Replacement;
end;

{ The region the language is most used in, or '' when CLDR does not say. An
  entry for the language and script together comes before the language's. }
function LikelyRegion(const ALanguage, AScript: string): string;
var
  Maximized: string;
begin
  if ((AScript <> '') and
      TryGetLikelySubtags(ALanguage + '-' + AScript, Maximized)) or
     TryGetLikelySubtags(ALanguage, Maximized) then
    Result := ParseBcp47Tag(Maximized).Region
  else
    Result := '';
end;

function ApplyTerritoryAlias(var AParsed: TBcp47Tag): Boolean;
var
  Replacement, Candidate, Likely: string;
  Candidates: Goccia.IntlTypes.TStringArray;
begin
  Result := (AParsed.Region <> '') and
    TryGetTerritoryAlias(AParsed.Region, Replacement);
  if not Result then
    Exit;

  Candidates := SplitBySeparator(Replacement, ' ');
  AParsed.Region := Candidates[0];
  if Length(Candidates) = 1 then
    Exit;

  Likely := LikelyRegion(AParsed.Language, AParsed.Script);
  for Candidate in Candidates do
    if Candidate = Likely then
      AParsed.Region := Likely;
end;

function ApplyVariantAlias(var AParsed: TBcp47Tag): Boolean;
var
  Variant, Replacement: string;
begin
  for Variant in AParsed.Variants do
    if TryGetVariantAlias(Variant, Replacement) then
    begin
      RemoveVariant(AParsed, Variant);
      AddVariant(AParsed, Replacement);
      Exit(True);
    end;
  Result := False;
end;

{ UTS #35 Annex C, LocaleId Canonicalization, for a tag that
  NormalizeBcp47Syntax gave.
  A replacement can have a rule of its own: `sgn-DD` is `sgn-DE`, which is
  `gsg`. }
procedure ApplyLocaleAliases(var AParsed: TBcp47Tag);
begin
  while ApplyLanguageAlias(AParsed) or ApplyScriptAlias(AParsed) or
        ApplyTerritoryAlias(AParsed) or
        ApplyLanguageVariantAlias(AParsed, EVERY_LANGUAGE) or
        ApplyVariantAlias(AParsed) do
    ;
end;

{ the language a transformed text comes from, `en-t-iw`, is a tag of its own }
procedure ApplyTransformedLanguageAliases(var AParsed: TBcp47Tag);
var
  I: Integer;
  Language, Fields: string;
  Parsed: TBcp47Tag;
begin
  for I := 0 to High(AParsed.Extensions) do
  begin
    if AParsed.Extensions[I].Singleton <> 't' then
      Continue;
    SplitTransformedExtension(AParsed.Extensions[I].Value, Language, Fields);
    if Language = '' then
      Continue;
    Parsed := NormalizeBcp47Syntax(ParseBcp47Tag(Language));
    ApplyLocaleAliases(Parsed);
    AParsed.Extensions[I].Value := LowerCase(CanonicalizeBcp47Tag(Parsed));
    if Fields <> '' then
      AParsed.Extensions[I].Value := AParsed.Extensions[I].Value + '-' + Fields;
  end;
end;

// ECMA-402 ES2026 §6.2.2 CanonicalizeUnicodeLocaleId(locale)
function CanonicalizeUnicodeLocaleId(const ATag: string): string;
var
  Parsed: TBcp47Tag;
begin
  if (ATag = '') or
     not IsStructurallyValidUnicodeLocaleIdentifierTag(ATag) then
    Exit('');

  Parsed := NormalizeBcp47Syntax(ParseBcp47Tag(ATag));
  ApplyLocaleAliases(Parsed);
  ApplyTransformedLanguageAliases(Parsed);
  Result := CanonicalizeBcp47Tag(Parsed);
end;

function DefaultLocale: string;
begin
  if TryICUGetDefaultLocale(Result) then
  begin
    Result := CanonicalizeUnicodeLocaleId(Result);
    if Result <> '' then
    begin
      Result := LocaleWithoutUnicodeExtension(Result);
      if Result <> '' then
        Exit;
    end;
  end;

  Result := 'en';
end;

initialization
  AvailableLocalesCache.Init;

finalization
  FreeAndNil(AvailableLocalesCache.Data);
  AvailableLocalesCache.Done;

end.
