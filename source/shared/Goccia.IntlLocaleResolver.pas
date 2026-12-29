unit Goccia.IntlLocaleResolver;

{$I Goccia.inc}

interface

uses
  Goccia.IntlTypes;

function CanonicalizeUnicodeLocaleId(const ATag: string): string;
{ the machine's locale }
function DefaultLocale: string;
{ [[AvailableLocales]]: ICU's locales, canonicalized, the CLDR regional ones and the default, read once per process.
  Without ICU no locale is available. IsAvailableLocale takes a canonical tag without a Unicode extension; without
  AWithMachineLocale, for an engine whose default is another, a locale only the machine's setting names is not
  available. }
function HasAvailableLocales: Boolean;
function IsAvailableLocale(const ATag: string; const AWithMachineLocale: Boolean = True): Boolean;

implementation

uses
  SysUtils,

  Goccia.BCP47,
  Goccia.Intl.CLDRData,
  Goccia.IntlICU,
  Goccia.LazyPublishedCache,
  Goccia.OrderedStringMap;

type
  { canonical tags; the value is False for one that is there only as the machine's locale }
  TLocaleSet = TOrderedStringMap<Boolean>;

var
  AvailableLocalesCache: TLazyPublishedCache<TLocaleSet>;

const
  CLDR_REGIONAL_AVAILABLE_LOCALES: array[0..8] of string = (
    'ar-Latn',
    'de-DE',
    'en-GB',
    'en-IN',
    'en-US',
    'fr-FR',
    'pt-PT',
    'zh-Hant-TW',
    'zh-TW'
  );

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

function LoadAvailableLocales(const AKey: string;
  out ALocales: TLocaleSet): Boolean;
var
  Available: Goccia.IntlTypes.TStringArray;
  Canonical: string;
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
      if Canonical <> '' then
        ALocales.Add(Canonical, True);
    end;
    for I := Low(CLDR_REGIONAL_AVAILABLE_LOCALES) to
      High(CLDR_REGIONAL_AVAILABLE_LOCALES) do
      ALocales.Add(CLDR_REGIONAL_AVAILABLE_LOCALES[I], True);
    Canonical := DefaultLocale;
    if not ALocales.ContainsKey(Canonical) then
      ALocales.Add(Canonical, False);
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
  FromICU: Boolean;
begin
  AvailableLocalesCache.Ensure('', @LoadAvailableLocales);
  Result := AvailableLocalesCache.Data.TryGetValue(ATag, FromICU) and
    (AWithMachineLocale or FromICU);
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

function JoinLocaleBaseName(const AParsed: TBcp47Tag; const AIncludeRegion: Boolean): string;
begin
  Result := LowerCase(AParsed.Language);
  if AParsed.Script <> '' then
    Result := Result + '-' + AParsed.Script;
  if AIncludeRegion and (AParsed.Region <> '') then
    Result := Result + '-' + AParsed.Region;
end;

procedure ApplyLanguageAliasReplacement(var AParsed: TBcp47Tag;
  const AReplacement: string);
var
  ReplacementParsed: TBcp47Tag;
begin
  ReplacementParsed := ParseBcp47Tag(AReplacement);
  if not ReplacementParsed.IsValid then
    Exit;

  AParsed.Language := ReplacementParsed.Language;
  if (ReplacementParsed.Script <> '') and (AParsed.Script = '') then
    AParsed.Script := ReplacementParsed.Script;
  if (ReplacementParsed.Region <> '') and (AParsed.Region = '') then
    AParsed.Region := ReplacementParsed.Region;
  AParsed := NormalizeBcp47Case(AParsed);
end;

procedure ApplyLanguageAlias(var AParsed: TBcp47Tag);
var
  Replacement, AliasKey: string;
begin
  if AParsed.Language = '' then
    Exit;

  if (CompareText(AParsed.Language, 'sgn') = 0) and
     (CompareText(AParsed.Region, 'GR') = 0) then
  begin
    AParsed.Language := 'gss';
    AParsed.Script := '';
    AParsed.Region := '';
    SetLength(AParsed.Variants, 0);
    AParsed := NormalizeBcp47Case(AParsed);
    Exit;
  end;

  AliasKey := LowerCase(JoinLocaleBaseName(AParsed, True));
  if TryGetLanguageAlias(AliasKey, Replacement) then
  begin
    ApplyLanguageAliasReplacement(AParsed, Replacement);
    Exit;
  end;

  if TryGetLanguageAlias(LowerCase(AParsed.Language), Replacement) then
    ApplyLanguageAliasReplacement(AParsed, Replacement);
end;

function RemoveVariant(var AParsed: TBcp47Tag; const AVariant: string): Boolean;
var
  ReadIndex, WriteIndex: Integer;
begin
  Result := False;
  WriteIndex := 0;
  for ReadIndex := 0 to High(AParsed.Variants) do
  begin
    if (not Result) and (CompareText(AParsed.Variants[ReadIndex], AVariant) = 0) then
    begin
      Result := True;
      Continue;
    end;

    if WriteIndex <> ReadIndex then
      AParsed.Variants[WriteIndex] := AParsed.Variants[ReadIndex];
    Inc(WriteIndex);
  end;
  SetLength(AParsed.Variants, WriteIndex);
end;

procedure ApplyRegularGrandfatheredVariantAlias(var AParsed: TBcp47Tag);
var
  Variant, Replacement: string;
  Parts: Goccia.IntlTypes.TStringArray;
begin
  if (AParsed.Language = '') or (Length(AParsed.Variants) = 0) then
    Exit;

  for Variant in AParsed.Variants do
  begin
    if not TryGetGrandfatheredTag(LowerCase(AParsed.Language + '-' + Variant),
      Replacement) then
      Continue;

    if not RemoveVariant(AParsed, Variant) then
      Exit;

    Parts := SplitBySeparator(Replacement, '-');
    if Length(Parts) = 0 then
      Exit;

    AParsed.Language := Parts[0];
    if Length(Parts) > 1 then
      AParsed.Script := Parts[1];
    if Length(Parts) > 2 then
      AParsed.Region := Parts[2];
    AParsed := NormalizeBcp47Case(AParsed);
    Exit;
  end;
end;

function ContainsReplacementRegion(const AReplacements: Goccia.IntlTypes.TStringArray;
  const ARegion: string): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 0 to High(AReplacements) do
    if CompareText(AReplacements[I], ARegion) = 0 then
    begin
      Result := True;
      Exit;
    end;
end;

procedure ApplyTerritoryAlias(var AParsed: TBcp47Tag);
var
  Replacement, Maximized: string;
  Replacements: Goccia.IntlTypes.TStringArray;
  LikelyParsed: TBcp47Tag;
begin
  if AParsed.Region = '' then
    Exit;

  if not TryGetTerritoryAlias(AParsed.Region, Replacement) then
    Exit;

  Replacements := SplitBySeparator(Replacement, ' ');
  if Length(Replacements) = 0 then
    Exit;

  if ((CompareText(AParsed.Region, 'SU') = 0) or
      (CompareText(AParsed.Region, '810') = 0)) and
     (CompareText(AParsed.Script, 'Armn') = 0) and
     ContainsReplacementRegion(Replacements, 'AM') then
  begin
    AParsed.Region := 'AM';
    AParsed := NormalizeBcp47Case(AParsed);
    Exit;
  end;

  if Length(Replacements) > 1 then
  begin
    if TryGetLikelySubtags(LowerCase(JoinLocaleBaseName(AParsed, False)), Maximized) then
    begin
      LikelyParsed := ParseBcp47Tag(Maximized);
      if LikelyParsed.IsValid and ContainsReplacementRegion(Replacements, LikelyParsed.Region) then
      begin
        AParsed.Region := LikelyParsed.Region;
        Exit;
      end;
    end;
  end;

  AParsed.Region := Replacements[0];
  AParsed := NormalizeBcp47Case(AParsed);
end;

procedure ApplyScriptAlias(var AParsed: TBcp47Tag);
var
  Replacement: string;
begin
  if AParsed.Script = '' then
    Exit;

  if TryGetScriptAlias(AParsed.Script, Replacement) then
    AParsed.Script := Replacement;
end;

procedure ApplyLocaleAliases(var AParsed: TBcp47Tag);
begin
  ApplyRegularGrandfatheredVariantAlias(AParsed);
  ApplyLanguageAlias(AParsed);
  ApplyScriptAlias(AParsed);
  ApplyTerritoryAlias(AParsed);
end;

// ECMA-402 ES2026 §6.2.2 CanonicalizeUnicodeLocaleId(locale)
function CanonicalizeUnicodeLocaleId(const ATag: string): string;
var
  Parsed, ICUParsed: TBcp47Tag;
  ICUCanonical, CLDRReplacement: string;
begin
  Result := '';

  if ATag = '' then
    Exit;

  if not IsStructurallyValidUnicodeLocaleIdentifierTag(ATag) then
    Exit;

  Parsed := ParseBcp47Tag(ATag);
  if not Parsed.IsValid then
    Exit;

  if TryGetGrandfatheredTag(LowerCase(ATag), CLDRReplacement) then
  begin
    Parsed := ParseBcp47Tag(CLDRReplacement);
    if Parsed.IsValid then
    begin
      Result := CanonicalizeBcp47Tag(Parsed);
      Exit;
    end;
  end;

  // only the variants are taken from ICU's form of the tag, so a tag without
  // them needs no round trip through it
  if (Length(Parsed.Variants) > 0) and
     TryICUCanonicalizeLocale(ATag, ICUCanonical) then
  begin
    ICUParsed := ParseBcp47Tag(ICUCanonical);
    if not ICUParsed.IsValid then
    begin
      Result := ICUCanonical;
      Exit;
    end;
    if (CompareText(Parsed.Language, ICUParsed.Language) = 0) and
       (CompareText(Parsed.Script, ICUParsed.Script) = 0) and
       (CompareText(Parsed.Region, ICUParsed.Region) = 0) then
      Parsed.Variants := ICUParsed.Variants;
  end;

  ApplyLocaleAliases(Parsed);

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
