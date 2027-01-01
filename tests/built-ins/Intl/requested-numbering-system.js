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

// Brahmi digits, which every ICU has and no locale prefers: they stand for the numbers of a text and not for the digits
// in a name, such as those of the month "4月"
const reference = "brah";
const referenceDigits = /[\u{11066}-\u{1106F}]/gu;

// ES2026 402 §16.5.5 PartitionNotationSubPattern, step 4: each digit of a number is the system's own
const inDigitsOf = (numberingSystem, text) =>
  text.replace(referenceDigits, (digit) =>
    String.fromCodePoint(zeros[numberingSystem] + digit.codePointAt(0) - 0x11066),
  );

describe("a requested numbering system", () => {
  // an ICU can lack a locale, which then resolves to another one: without ICU all of them, on WebAssembly most
  const isAvailable = (locale) => new Intl.NumberFormat(locale).resolvedOptions().locale === locale;
  const millis = Date.UTC(2023, 3, 4, 15, 6, 7);
  const later = Date.UTC(2023, 5, 24, 18, 9, 0);

  const numberOptions = [
    {},
    { style: "percent", maximumFractionDigits: 1 },
    { style: "currency", currency: "EUR" },
    { notation: "compact" },
  ];
  // ICU itself splits the two digits of an exponent over 9 when they are outside the basic plane
  const scientific = { notation: "scientific" };
  const dateOptions = [
    { timeZone: "Asia/Kolkata" },
    { timeZone: "UTC", dateStyle: "full", timeStyle: "short" },
    { timeZone: "UTC", year: "numeric", month: "long", day: "2-digit", hour: "2-digit", minute: "2-digit" },
    { timeZone: "UTC", calendar: "chinese", dateStyle: "long" },
    { timeZone: "Asia/Kolkata", hour: "numeric", timeZoneName: "longOffset" },
  ];
  const duration = { hours: 12, minutes: 3, seconds: 45 };

  const cases = [
    ["NumberFormat format", Intl.NumberFormat, [...numberOptions, scientific], (f) => f.format(-1234567.891)],
    ["NumberFormat format of a string", Intl.NumberFormat, numberOptions, (f) => f.format("12345678901234567890")],
    ["NumberFormat formatToParts", Intl.NumberFormat, [...numberOptions, scientific], (f) => f.formatToParts(-1234567.891)],
    ["NumberFormat formatRange", Intl.NumberFormat, numberOptions, (f) => f.formatRange(12, 3456)],
    ["NumberFormat formatRangeToParts", Intl.NumberFormat, numberOptions, (f) => f.formatRangeToParts(12, 3456)],
    ["DateTimeFormat format", Intl.DateTimeFormat, dateOptions, (f) => f.format(millis)],
    ["DateTimeFormat formatToParts", Intl.DateTimeFormat, dateOptions, (f) => f.formatToParts(millis)],
    ["DateTimeFormat formatRange", Intl.DateTimeFormat, dateOptions, (f) => f.formatRange(millis, later)],
    ["DateTimeFormat formatRangeToParts", Intl.DateTimeFormat, dateOptions, (f) => f.formatRangeToParts(millis, later)],
    ["DurationFormat format", Intl.DurationFormat, [{ style: "long" }, { style: "digital" }], (f) => f.format(duration)],
    ["DurationFormat formatToParts", Intl.DurationFormat, [{ style: "long" }], (f) => f.formatToParts(duration)],
  ];

  // ar-EG, fa and mr have digits of their own, which are not the requested ones either
  for (const locale of ["en-US", "de", "ja", "zh", "ar-EG", "fa", "mr"]) {
    for (const [name, Format, formatOptions, use] of cases) {
      test.runIf(isAvailable(locale))(`${name} in ${locale}`, () => {
        // one line for each system and set of options, so that a failure names them
        const results = (write) =>
          ["gara", "outlined", "java"].flatMap((numberingSystem) =>
            formatOptions.map((options) => `${numberingSystem} ${JSON.stringify(options)} ${write(numberingSystem, options)}`),
          );
        const written = results((numberingSystem, options) =>
          JSON.stringify(use(new Format(locale, { ...options, numberingSystem }))),
        );
        const expected = results((numberingSystem, options) =>
          inDigitsOf(numberingSystem, JSON.stringify(use(new Format(locale, { ...options, numberingSystem: reference })))),
        );
        expect(written).toEqual(expected);
      });
    }
  }

  for (const [numberingSystem, zero] of Object.entries(zeros)) {
    test.runIf(isAvailable("de"))(`${numberingSystem} has its own digits in numbers and dates`, () => {
      const one = String.fromCodePoint(zero + 1);
      const two = String.fromCodePoint(zero + 2);
      expect(new Intl.NumberFormat("de", { numberingSystem }).format(12)).toBe(one + two);
      const options = { numberingSystem, timeZone: "UTC", day: "numeric", month: "numeric" };
      expect(new Intl.DateTimeFormat("de", options).format(Date.UTC(2023, 1, 1))).toBe(`${one}.${two}.`);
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
