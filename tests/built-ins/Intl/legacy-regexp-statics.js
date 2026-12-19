/*---
description: Intl's string parsing (decimal and non-decimal number strings, offset time zones, a duration's fractional seconds) leaves RegExp's legacy statics as the script's last match set them (#2649)
features: [Intl, RegExp]
---*/

const isIntl = typeof Intl !== "undefined";

// RegExp.$1, lastMatch and input, read before any assertion helper runs
const statics = () => [RegExp.$1, RegExp.lastMatch, RegExp.input];

describe.runIf(isIntl)("Intl and RegExp's legacy statics", () => {
  test("NumberFormat's format of a decimal string leaves the script's last match", () => {
    /(keep)/.exec("xkeepx");
    const text = new Intl.NumberFormat("en").format("1.5");
    expect([...statics(), text]).toEqual(["keep", "keep", "xkeepx", "1.5"]);
  });

  test("NumberFormat's format of a hexadecimal string leaves the script's last match", () => {
    /(keep)/.exec("xkeepx");
    const text = new Intl.NumberFormat("en").format("0x10");
    expect([...statics(), text]).toEqual(["keep", "keep", "xkeepx", "16"]);
  });

  test("an offset time zone leaves the script's last match", () => {
    /(keep)/.exec("xkeepx");
    const zone = new Intl.DateTimeFormat("en", { timeZone: "+01:00" }).resolvedOptions().timeZone;
    expect([...statics(), zone]).toEqual(["keep", "keep", "xkeepx", "+01:00"]);
  });

  test("an offset time zone out of range leaves the script's last match when it throws", () => {
    /(keep)/.exec("xkeepx");
    let name = "";
    try { new Intl.DateTimeFormat("en", { timeZone: "+25:00" }); } catch (e) { name = e.name; }
    expect([...statics(), name]).toEqual(["keep", "keep", "xkeepx", "RangeError"]);
  });

  test("DurationFormat's zero test of fractional seconds leaves the script's last match", () => {
    /(keep)/.exec("xkeepx");
    const text = new Intl.DurationFormat("en", { milliseconds: "numeric" }).format({ hours: 1, seconds: 0 });
    expect([...statics(), text]).toEqual(["keep", "keep", "xkeepx", "1 hr"]);
  });
});
