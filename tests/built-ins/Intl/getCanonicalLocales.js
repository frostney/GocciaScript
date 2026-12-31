/*---
description: Intl.getCanonicalLocales
features: [Intl]
---*/

const isIntl = typeof Intl !== "undefined";

describe.runIf(isIntl)("Intl.getCanonicalLocales", () => {
  test("canonicalises lowercase locale tag to BCP 47", () => {
    const result = Intl.getCanonicalLocales("en-us");
    expect(result[0]).toBe("en-US");
  });

  test("preserves already-canonical locale tag", () => {
    const result = Intl.getCanonicalLocales("de-DE");
    expect(result[0]).toBe("de-DE");
  });

  test("returns an array", () => {
    const result = Intl.getCanonicalLocales("en-US");
    expect(Array.isArray(result)).toBe(true);
  });

  test("accepts an array of locales", () => {
    const result = Intl.getCanonicalLocales(["en-us", "fr-fr"]);
    expect(result.length).toBe(2);
    expect(result[0]).toBe("en-US");
    expect(result[1]).toBe("fr-FR");
  });

  test("canonicalises grandfathered tags through CLDR aliases", () => {
    expect(Intl.getCanonicalLocales("zh-guoyu")[0]).toBe("zh");
  });

  // UTS 35 Annex C, Territory Alias: of several regions the one likely for the
  // language and script, else for the language, else the first
  test.each([
    ["uk-SU", "uk-UA"],
    ["uk-Cyrl-SU", "uk-Cyrl-UA"],
    ["uk-Latn-810", "uk-Latn-UA"],
    ["az-Latn-SU", "az-Latn-AZ"],
    ["ka-Geor-SU", "ka-Geor-GE"],
    ["hy-Armn-SU", "hy-Armn-AM"],
    ["hy-Cyrl-SU", "hy-Cyrl-AM"],
    ["und-Geor-SU", "und-Geor-GE"],
    ["und-Armn-SU", "und-Armn-AM"],
    ["sk-Latn-200", "sk-Latn-SK"],
    ["ku-Arab-NT", "ku-Arab-IQ"],
    ["sh-YU", "sr-Latn-RS"],
    ["en-Armn-SU", "en-Armn-RU"],
    ["de-Latn-DD", "de-Latn-DE"],
    ["uk-su", "uk-UA"],
    ["UK-CYRL-SU", "uk-Cyrl-UA"],
  ])("replaces the withdrawn region of %s", (tag, canonical) => {
    expect(Intl.getCanonicalLocales(tag)).toEqual([canonical]);
  });

  // UTS 35 Annex C, Language Alias: a rule replaces the fields it names, and
  // the tag keeps its others
  test.each([
    ["sgn-DE", "gsg"],
    ["sgn-Latn-DE", "gsg-Latn"],
    ["sgn-DD", "gsg"],
    ["sgn-US", "ase"],
    ["sgn-US-aaland", "ase-AX"],
    ["sgn-840-aaland", "ase-AX"],
    ["sgn-BR-1996", "bzs-1996"],
    ["sgn-GR", "gss"],
    ["sgn-Latn-GR", "gss-Latn"],
    ["sgn-US-u-nu-latn-x-foo", "ase-u-nu-latn-x-foo"],
    ["sgn-Latn", "sgn-Latn"],
    ["hy-arevmda", "hyw"],
    ["hy-AM-arevmda", "hyw-AM"],
    ["hy-arevela", "hy"],
    ["hy-AM-arevela", "hy-AM"],
    ["hy-Armn-arevela", "hy-Armn"],
    ["en-arevela-arevmda", "en"],
    ["sv-aaland", "sv-AX"],
    ["sv-FI-aaland", "sv-FI"],
    ["ja-Latn-hepburn-heploc", "ja-Latn-alalc97"],
    ["nor-bokmal", "nb"],
    ["no-nynorsk-bokmal", "nb"],
    ["cmn-xiang", "hsn"],
    ["cnr", "sr-ME"],
    ["cnr-BA", "sr-BA"],
    ["en-US-posix", "en-US-posix"],
  ])("applies the language rules to %s", (tag, canonical) => {
    expect(Intl.getCanonicalLocales(tag)).toEqual([canonical]);
  });

  test("replaces a withdrawn script", () => {
    expect(Intl.getCanonicalLocales("en-qaai")).toEqual(["en-Zinh"]);
  });

  test("replaces a withdrawn variant", () => {
    expect(Intl.getCanonicalLocales("ja-Latn-heploc")).toEqual(["ja-Latn-alalc97"]);
    expect(Intl.getCanonicalLocales("ja-Latn-alalc97-heploc")).toEqual(["ja-Latn-alalc97"]);
    expect(Intl.getCanonicalLocales("el-polytoni")).toEqual(["el-polyton"]);
  });

  test("applies the same rules to the language of a transformed text", () => {
    expect(Intl.getCanonicalLocales("en-t-iw")).toEqual(["en-t-he"]);
    expect(Intl.getCanonicalLocales("en-t-sgn-de")).toEqual(["en-t-gsg"]);
    expect(Intl.getCanonicalLocales("und-t-uk-cyrl-su-m0-names")).toEqual(["und-t-uk-cyrl-ua-m0-prprname"]);
    expect(Intl.getCanonicalLocales("und-t-m0-names")).toEqual(["und-t-m0-prprname"]);
  });

  test("Intl.Locale resolves the replacement", () => {
    expect(new Intl.Locale("uk-Cyrl-SU").toString()).toBe("uk-Cyrl-UA");
    expect(new Intl.Locale("sgn-DE").language).toBe("gsg");
  });

  test("reads no variant out of a private-use part", () => {
    expect(Intl.getCanonicalLocales("en-x-lvariant-foobar")[0]).toBe("en-x-lvariant-foobar");
    expect(Intl.getCanonicalLocales("sl-rozaj-biske-1994")[0]).toBe("sl-1994-biske-rozaj");
  });

  test("throws RangeError for structurally invalid locale tag", () => {
    expect(() => Intl.getCanonicalLocales("!")).toThrow(RangeError);
  });
});
