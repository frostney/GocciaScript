# Intl Built-ins

*ECMA-402 Internationalization API reference*

Implements the [ECMA-402 Internationalization API](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Intl). See the [ECMA-402 specification](https://tc39.es/ecma402/) for the full specification reference.

**GocciaScript differences:** Locale data comes from ICU: the system's library, or on WebAssembly the ICU linked into the module with the data file its host offers. Without ICU, numbers, dates, lists and display names format without locale data and collation compares code units; an embedded CLDR resource still answers locale aliases, plural categories, relative time patterns, a currency's default digits and parts of `Intl.Locale`'s information.

## Executive Summary

- **ECMA-402 conformance** -- Implements the Internationalization API with locale-aware formatting for numbers, dates, lists, durations, and relative time
- **Data strategy** -- ICU for formatting, collation and segmentation; an embedded CLDR resource for locale aliases, relative time patterns, currency digits and parts of `Intl.Locale`'s information
- **Locale negotiation** -- BCP 47 locale identifiers with Unicode extension keys, best-fit and lookup matching algorithms
- **Segmentation** -- `Intl.Segmenter` provides Unicode-aware grapheme, word, and sentence segmentation
- **Collation and display** -- `Intl.Collator` for locale-sensitive string comparison, `Intl.DisplayNames` for localized display of language, region, and script names

## Data Strategy

`Intl` takes its locale data from ICU: the system's library, ICU's own build on Windows, or on WebAssembly the ICU
linked into the module ([WebAssembly — ICU](webassembly.md#icu)). There is no other source of number, date, list or
display-name formatting, collation, or likely subtags: without ICU, `new Intl.NumberFormat("de-DE").format(1234567.891)` gives `1234567.891`,
`Intl.DateTimeFormat` formats a date as `Date.prototype.toString` does, `Intl.Collator` compares code units and
`new Intl.Locale("zh").maximize()` stays `zh`.

An embedded CLDR resource answers, with or without ICU, locale aliases (`iw` becomes `he`), the patterns
`Intl.RelativeTimeFormat` fills, a currency's default number of digits, and
parts of `Intl.Locale`'s information, such as its hour cycles and the numbering systems a locale uses
(`source/engine/Goccia.Intl.pas`). A locale's default numbering system, which `Intl.NumberFormat`,
`Intl.DateTimeFormat`, `Intl.RelativeTimeFormat` and `Intl.DurationFormat` resolve as their `numberingSystem`, comes from this resource too.
The categories `Intl.PluralRules` lists come from ICU, as those `select()` returns do; the resource names them where ICU
cannot.

The available locales are ICU's, regional ones included (`ar-EG`, `de-AT`), so a regional tag resolves to itself and
takes its own defaults: `new Intl.NumberFormat("ar-EG").format(123)` gives `١٢٣`, while `ar` gives `123`.
ICU lists some locales only with their script, as `zh-Hant-HK`. Each is available without it too, and takes the data of
its likely script, or of the only one ICU has: dates, numbers and names are in traditional Chinese for `zh-HK`, and in
Latin letters for `sr-ME`, which ICU has in two scripts.
The default digits are CLDR 49's for every locale and with every ICU version, so `ar` gives `latn` with
ICU 74 too, whose own data has `arab`.

Every numbering system in `Intl.supportedValuesOf("numberingSystem")` works with each ICU. For one that the ICU lacks,
such as `gara` with ICU 74, ICU formats the number or date in another system's digits, which are then replaced by the
requested ones (`BorrowDigits` in `source/engine/Goccia.Intl.pas`).

### Platform ICU details

| Platform | Library | Notes |
|----------|---------|-------|
| macOS | `libicucore` | Ships with the OS; available on all supported macOS versions |
| Linux | `libicui18n` | Typically provided by the `libicu` or `icu` system package |
| Windows | `icuin79.dll`, `icuuc79.dll`, `icudt79.dll` | ICU's own build, shipped beside the executables ([ADR 0189](adr/0189-windows-builds-carry-icu-s-own-libraries.md)); the system `icu.dll` (Windows 10 1903+) is the fallback |
| WebAssembly (`wasm32-wasip1`) | ICU 79.1 linked into the module, data in `icudt79l.dat` | The host offers the data file at `/.goccia/icu`; it holds 22 locales; another is not supported, so locale matching falls back to the default locale ([ADR 0245](adr/0245-webassembly-modules-link-icu.md)) |

On Windows, GocciaScript loads the newest `icuin<major>.dll` and `icuuc<major>.dll` (major 70 or later) found beside the executable, or beside the shared library when a program uses [that](build-system.md#shared-library), or on `PATH`, and falls back to the system's `icu.dll`. Windows' `icu.dll` exports only part of ICU's C API: without `udtitvfmt_formatCalendarToResult`, `formatRange` cannot keep the proleptic Gregorian calendar before 1582. Release archives and CI builds for Windows carry ICU 79.1, fetched and checked by `scripts/fetch-windows-icu.sh`, with ICU's license as `ICU-LICENSE.txt`.

`Intl.supportedValuesOf("currency")` lists the currencies `Intl.DisplayNames` names in the loaded data (ECMA-402 §6.4 AvailableCanonicalCurrencies), so it follows the ICU in use: ICU 79 no longer names CNX, for example.

The embedded CLDR data is generated from the CLDR 49.0.0 JSON distribution and linked as a FreePascal `.res` resource ([Build System — Generated Intl Data](build-system.md#generated-intl-data)). Define `GOCCIA_INTL_NO_EMBEDDED_CLDR` at compile time to omit it.

## Namespace Structure

```javascript
Intl.Locale             // Unicode locale identifier
Intl.Collator           // Locale-sensitive string comparison
Intl.NumberFormat       // Locale-sensitive number formatting
Intl.DateTimeFormat     // Locale-sensitive date and time formatting
Intl.PluralRules        // Plural-sensitive formatting
Intl.RelativeTimeFormat // Locale-sensitive relative time formatting
Intl.ListFormat         // Locale-sensitive list formatting
Intl.DisplayNames       // Locale-sensitive display names
Intl.Segmenter          // Unicode segmentation
Intl.DurationFormat     // Locale-sensitive duration formatting
```

**Static methods:**

| Method | Description |
|--------|-------------|
| `Intl.getCanonicalLocales(locales)` | Return an array of canonical locale strings |
| `Intl.supportedValuesOf(key)` | Return an array of supported values for a given key (`"calendar"`, `"collation"`, `"currency"`, `"numberingSystem"`, `"timeZone"`, `"unit"`) |

## Intl.Locale

Represents a Unicode locale identifier with parsed subtags and extension keys.

| Constructor / Static | Description |
|---------------------|-------------|
| `new Intl.Locale(tag, options?)` | Create from a BCP 47 language tag string with optional override options |

| Getter | Description |
|--------|-------------|
| `baseName` | Base locale identifier without extension keys |
| `calendar` | Calendar type (Unicode `ca` extension) |
| `caseFirst` | Case-first sort order (`"upper"`, `"lower"`, `"false"`) |
| `collation` | Collation type (Unicode `co` extension) |
| `firstDayOfWeek` | First day of the week (Unicode `fw` extension, `"mon"`…`"sun"`). The option accepts weekday names and the numbers `0`–`7`; other values throw `RangeError` rather than being stringified ([#1268](https://github.com/frostney/GocciaScript/issues/1268)) |
| `hourCycle` | Hour cycle (`"h11"`, `"h12"`, `"h23"`, `"h24"`) |
| `language` | Language subtag |
| `numberingSystem` | Numbering system (Unicode `nu` extension) |
| `numeric` | Whether numeric collation is enabled |
| `region` | Region subtag |
| `script` | Script subtag |
| `variants` | Variant subtags joined with `-` (e.g. `"1996-fonipa"`), or `undefined` |

| Method | Description |
|--------|-------------|
| `maximize()` | Return a new Locale with likely subtags added |
| `minimize()` | Return a new Locale with likely subtags removed |
| `getCalendars()` | Return an array of preferred calendars |
| `getCollations()` | Return an array of preferred collations |
| `getHourCycles()` | Return an array of preferred hour cycles |
| `getNumberingSystems()` | Return the numbering systems in common use in the locale that `Intl.NumberFormat` supports, the default first: `["latn", "arab"]` for `ar`, `["arab"]` for `ar-SA` ([ecma402#1074](https://github.com/tc39/ecma402/pull/1074)) |
| `getTimeZones()` | Return an array of preferred time zones |
| `getTextInfo()` | Return an object with `direction` (`"ltr"` or `"rtl"`) |
| `getWeekInfo()` | Return an object with `firstDay` and `weekend` |
| `toString()` | Return the canonical locale string |

## Intl.Collator

Provides locale-sensitive string comparison.

| Constructor / Static | Description |
|---------------------|-------------|
| `new Intl.Collator(locales?, options?)` | Create a collator for the given locale(s) |
| `Intl.Collator.supportedLocalesOf(locales, options?)` | Return supported locales from the requested list |

| Method | Description |
|--------|-------------|
| `compare(x, y)` | Compare two strings; returns negative, zero, or positive |
| `resolvedOptions()` | Return an object reflecting the locale and collation options |

## Intl.NumberFormat

Provides locale-sensitive number formatting.

| Constructor / Static | Description |
|---------------------|-------------|
| `new Intl.NumberFormat(locales?, options?)` | Create a number formatter for the given locale(s) |
| `Intl.NumberFormat.supportedLocalesOf(locales, options?)` | Return supported locales from the requested list |

| Method | Description |
|--------|-------------|
| `format(value)` | Format a number as a locale-specific string |
| `formatToParts(value)` | Return an array of format parts with `type` and `value` |
| `formatRange(start, end)` | Format a range between two numbers |
| `formatRangeToParts(start, end)` | Return an array of format parts for a range |
| `resolvedOptions()` | Return an object reflecting the locale and formatting options |

## Intl.DateTimeFormat

Provides locale-sensitive date and time formatting.

| Constructor / Static | Description |
|---------------------|-------------|
| `new Intl.DateTimeFormat(locales?, options?)` | Create a date/time formatter for the given locale(s) |
| `Intl.DateTimeFormat.supportedLocalesOf(locales, options?)` | Return supported locales from the requested list |

| Method | Description |
|--------|-------------|
| `format(date)` | Format a date as a locale-specific string |
| `formatToParts(date)` | Return an array of format parts with `type` and `value` |
| `formatRange(startDate, endDate)` | Format a date range |
| `formatRangeToParts(startDate, endDate)` | Return an array of format parts for a date range |
| `resolvedOptions()` | Return an object reflecting the locale and formatting options |

ICU 78 loads no abbreviated or wide month names and no era names for the `iso8601` calendar ([ICU-23262](https://unicode-org.atlassian.net/browse/ICU-23262), fixed in ICU 79), so a date that should read `January 1, 2020 AD` comes out with blanks where the month and era go. When the loaded ICU lacks those names, GocciaScript formats every `iso8601` date and range with ICU's Gregorian calendar data, as ICU 77 and earlier format `iso8601`. Names are then always present and `format()` and `formatRange()` agree; the cost is that on such an ICU, ICU's own `iso8601` patterns such as `2020-01-02` for `dateStyle: "short"` give way to the Gregorian `1/2/20`. `resolvedOptions().calendar` still reports `iso8601`, and the dates are the same in both calendars. GocciaScript checks the loaded library rather than its version, so ICU 77 and earlier, ICU 79, and an ICU 78 build with the fix applied keep their own `iso8601` formatting.

## Intl.PluralRules

Provides plural-sensitive formatting and plural category selection.

| Constructor / Static | Description |
|---------------------|-------------|
| `new Intl.PluralRules(locales?, options?)` | Create plural rules for the given locale(s) |
| `Intl.PluralRules.supportedLocalesOf(locales, options?)` | Return supported locales from the requested list |

| Method | Description |
|--------|-------------|
| `select(value)` | Return the plural category (`"zero"`, `"one"`, `"two"`, `"few"`, `"many"`, `"other"`) |
| `selectRange(start, end)` | Return the plural category for a range |
| `resolvedOptions()` | Return an object reflecting the locale and plural options; `pluralCategories` lists every category `select()` can return for the locale |

## Intl.RelativeTimeFormat

Provides locale-sensitive relative time formatting.

| Constructor / Static | Description |
|---------------------|-------------|
| `new Intl.RelativeTimeFormat(locales?, options?)` | Create a relative time formatter for the given locale(s) |
| `Intl.RelativeTimeFormat.supportedLocalesOf(locales, options?)` | Return supported locales from the requested list |

| Method | Description |
|--------|-------------|
| `format(value, unit)` | Format a relative time value (e.g., `"in 3 days"`, `"2 hours ago"`) |
| `formatToParts(value, unit)` | Return an array of format parts with `type` and `value` |
| `resolvedOptions()` | Return an object reflecting the locale and formatting options |

## Intl.ListFormat

Provides locale-sensitive list formatting.

| Constructor / Static | Description |
|---------------------|-------------|
| `new Intl.ListFormat(locales?, options?)` | Create a list formatter for the given locale(s) |
| `Intl.ListFormat.supportedLocalesOf(locales, options?)` | Return supported locales from the requested list |

| Method | Description |
|--------|-------------|
| `format(list)` | Format a list of strings (e.g., `"A, B, and C"`) |
| `formatToParts(list)` | Return an array of format parts with `type` and `value` |
| `resolvedOptions()` | Return an object reflecting the locale and formatting options |

## Intl.DisplayNames

Provides localized display names for languages, regions, scripts, currencies, calendars, and date-time fields.

| Constructor / Static | Description |
|---------------------|-------------|
| `new Intl.DisplayNames(locales, options)` | Create a display name resolver for the given locale(s) and type |
| `Intl.DisplayNames.supportedLocalesOf(locales, options?)` | Return supported locales from the requested list |

| Method | Description |
|--------|-------------|
| `of(code)` | Return the display name for the given code, or `undefined` |
| `resolvedOptions()` | Return an object reflecting the locale and display name options |

## Intl.Segmenter

Provides Unicode-aware text segmentation by grapheme, word, or sentence boundaries.

| Constructor / Static | Description |
|---------------------|-------------|
| `new Intl.Segmenter(locales?, options?)` | Create a segmenter for the given locale(s) and granularity |
| `Intl.Segmenter.supportedLocalesOf(locales, options?)` | Return supported locales from the requested list |

| Method | Description |
|--------|-------------|
| `segment(string)` | Return a `Segments` object for iterating over segments |
| `resolvedOptions()` | Return an object reflecting the locale and segmentation options |

**Segments object:**

| Method | Description |
|--------|-------------|
| `containing(index)` | Return the segment at the given index |
| `[Symbol.iterator]()` | Iterate over segments, each with `segment`, `index`, `input`, and `isWordLike` (word granularity only) |

## Intl.DurationFormat

Provides locale-sensitive duration formatting.

| Constructor / Static | Description |
|---------------------|-------------|
| `new Intl.DurationFormat(locales?, options?)` | Create a duration formatter for the given locale(s) |
| `Intl.DurationFormat.supportedLocalesOf(locales, options?)` | Return supported locales from the requested list |

| Method | Description |
|--------|-------------|
| `format(duration)` | Format a duration object as a locale-specific string |
| `formatToParts(duration)` | Return an array of format parts with `type` and `value` |
| `resolvedOptions()` | Return an object reflecting the locale and formatting options |

## Related documents

- [Built-in Objects](built-ins.md) -- Full built-ins reference (all other types)
- [Language Features](language.md) -- Language-level syntax and semantics
- [Language Tables](language-tables.md) -- ECMAScript feature coverage
