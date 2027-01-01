/*---
description: every numbering system that Intl offers writes its own digits, whether or not ICU has it
features: [Intl]
---*/

// numbering systems that ICU 74 lacks, with their digit zero, and one that every ICU has
const zeros = {
  gara: 0x10d40,
  gukh: 0x16130,
  krai: 0x16d70,
  mymrepka: 0x116da,
  mymrpao: 0x116d0,
  onao: 0x1e5f1,
  outlined: 0x1ccf0,
  sunu: 0x11bf0,
  tols: 0x11de0,
  java: 0xa9d0,
};
const numberingSystems = Object.keys(zeros);

// Brahmi digits, which every ICU has and no locale prefers: they stand for the numbers of a text and not for the digits
// in a name, such as those of the month "4月"
const reference = "brah";
const referenceDigits = /[\u{11066}-\u{1106F}]/gu;

// ES2026 402 §16.5.5 PartitionNotationSubPattern, step 4: each digit of a number is the system's own
const inDigitsOf = (numberingSystem, text) =>
  text.replace(referenceDigits, (digit) =>
    String.fromCodePoint(zeros[numberingSystem] + digit.codePointAt(0) - 0x11066),
  );

const inDigitsOfParts = (numberingSystem, parts) =>
  parts.map((part) => ({ ...part, value: inDigitsOf(numberingSystem, part.value) }));

describe("a requested numbering system", () => {
  // an ICU can lack a locale, which then resolves to another one: without ICU all of them, on WebAssembly most
  const isAvailable = (locale) => new Intl.NumberFormat(locale).resolvedOptions().locale === locale;
  const millis = Date.UTC(2023, 3, 4, 15, 6, 7);
  const later = Date.UTC(2023, 5, 24, 18, 9, 0);

  // ar-EG, fa and mr have digits of their own, which are not the requested ones either
  for (const locale of ["en-US", "de", "ja", "zh", "ar-EG", "fa", "mr"]) {
    const both = (Format, numberingSystem, options, use) => [
      use(new Format(locale, { ...options, numberingSystem })),
      use(new Format(locale, { ...options, numberingSystem: reference })),
    ];

    test.runIf(isAvailable(locale))(`${locale} writes numbers with it`, () => {
      for (const numberingSystem of numberingSystems) {
        for (const [value, options] of [
          [-1234567.891, {}],
          ["12345678901234567890", {}],
          [0.256, { style: "percent", maximumFractionDigits: 1 }],
          [1234.5, { style: "currency", currency: "EUR" }],
          [1234567, { notation: "compact" }],
          [1234567, { notation: "scientific" }],
        ]) {
          const [text, known] = both(Intl.NumberFormat, numberingSystem, options, (f) => f.format(value));
          expect(text).toBe(inDigitsOf(numberingSystem, known));
          const [parts, knownParts] = both(Intl.NumberFormat, numberingSystem, options, (f) => f.formatToParts(value));
          expect(parts).toEqual(inDigitsOfParts(numberingSystem, knownParts));
        }
        const [range, knownRange] = both(Intl.NumberFormat, numberingSystem, {}, (f) => f.formatRange(12, 3456));
        expect(range).toBe(inDigitsOf(numberingSystem, knownRange));
        const [parts, knownParts] = both(Intl.NumberFormat, numberingSystem, {}, (f) => f.formatRangeToParts(12, 3456));
        expect(parts).toEqual(inDigitsOfParts(numberingSystem, knownParts));
      }
    });

    test.runIf(isAvailable(locale))(`${locale} writes dates with it`, () => {
      for (const numberingSystem of numberingSystems) {
        for (const options of [
          { timeZone: "Asia/Kolkata" },
          { timeZone: "UTC", dateStyle: "full", timeStyle: "short" },
          { timeZone: "UTC", year: "numeric", month: "long", day: "2-digit", hour: "2-digit", minute: "2-digit" },
          { timeZone: "UTC", calendar: "chinese", dateStyle: "long" },
          { timeZone: "Asia/Kolkata", hour: "numeric", timeZoneName: "longOffset" },
        ]) {
          const [text, known] = both(Intl.DateTimeFormat, numberingSystem, options, (f) => f.format(millis));
          expect(text).toBe(inDigitsOf(numberingSystem, known));
          const [parts, knownParts] = both(Intl.DateTimeFormat, numberingSystem, options, (f) => f.formatToParts(millis));
          expect(parts).toEqual(inDigitsOfParts(numberingSystem, knownParts));
          const [range, knownRange] = both(Intl.DateTimeFormat, numberingSystem, options, (f) =>
            f.formatRange(millis, later),
          );
          expect(range).toBe(inDigitsOf(numberingSystem, knownRange));
          const [rangeParts, knownRangeParts] = both(Intl.DateTimeFormat, numberingSystem, options, (f) =>
            f.formatRangeToParts(millis, later),
          );
          expect(rangeParts).toEqual(inDigitsOfParts(numberingSystem, knownRangeParts));
        }
      }
    });

    test.runIf(isAvailable(locale))(`${locale} writes durations with it`, () => {
      const duration = { hours: 12, minutes: 3, seconds: 45 };
      for (const numberingSystem of numberingSystems) {
        for (const style of ["long", "digital"]) {
          const [text, known] = both(Intl.DurationFormat, numberingSystem, { style }, (f) => f.format(duration));
          expect(text).toBe(inDigitsOf(numberingSystem, known));
        }
      }
    });
  }

  test.runIf(isAvailable("de"))("writes the digits themselves", () => {
    const options = { numberingSystem: "gara", timeZone: "UTC" };
    expect(new Intl.NumberFormat("de", options).format(12)).toBe("\u{10D41}\u{10D42}");
    expect(new Intl.DateTimeFormat("de", options).format(0)).toBe("\u{10D41}.\u{10D41}.\u{10D41}\u{10D49}\u{10D47}\u{10D40}");
  });

  test.runIf(isAvailable("zh-Hant"))("leaves the digits in a month's name", () => {
    const options = { numberingSystem: "gara", month: "long", timeZone: "UTC" };
    expect(new Intl.DateTimeFormat("zh-Hant", options).format(millis)).toBe("4月");
  });

  test.runIf(isAvailable("en-US"))("leaves the digits in a currency's name", () => {
    const format = new Intl.NumberFormat("en-US", {
      numberingSystem: "gara",
      style: "currency",
      currency: "AOR",
      currencyDisplay: "name",
      maximumFractionDigits: 0,
    });
    expect(format.format(2)).toBe("\u{10D42} Angolan readjusted kwanzas (1995–1999)");
  });
});
