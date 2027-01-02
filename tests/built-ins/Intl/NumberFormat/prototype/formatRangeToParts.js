/*---
description: Intl.NumberFormat.prototype.formatRangeToParts
features: [Intl]
---*/

const isIntl = typeof Intl !== "undefined";
const hasFullICU = isIntl && new Intl.NumberFormat("en-US").format(NaN) === "NaN";
// without ICU a number has no locale's format
const hasLocaleFormats = isIntl && new Intl.NumberFormat("en-US").format(1234) === "1,234";

describe.runIf(isIntl)("Intl.NumberFormat.prototype.formatRangeToParts", () => {
  test("formatRangeToParts is exposed", () => {
    const nf = new Intl.NumberFormat("en-US");
    expect(typeof nf.formatRangeToParts).toBe("function");
  });

  test("emits source-tagged parts for a currency range", () => {
    const nf = new Intl.NumberFormat("en-US", {
      style: "currency",
      currency: "USD",
      maximumFractionDigits: 0
    });
    const parts = nf.formatRangeToParts(3, 5);
    if (!hasFullICU) {
      expect(parts.map((part) => part.value).join("")).toBe(nf.formatRange(3, 5));
      return;
    }
    expect(parts.map((part) => part.source)).toEqual([
      "startRange",
      "startRange",
      "shared",
      "endRange",
      "endRange"
    ]);
    expect(parts.map((part) => part.type)).toEqual([
      "currency",
      "integer",
      "literal",
      "currency",
      "integer"
    ]);
    expect(parts.map((part) => part.value).join("")).toBe("$3 – $5");
  });

  test("emits shared approximate parts when rounded endpoints match", () => {
    const nf = new Intl.NumberFormat("en-US", {
      style: "currency",
      currency: "USD",
      maximumFractionDigits: 0
    });
    const parts = nf.formatRangeToParts(2.9, 3.1);
    if (!hasFullICU) {
      expect(parts.map((part) => part.value).join("")).toBe(nf.formatRange(2.9, 3.1));
      return;
    }
    expect(parts.map((part) => part.source)).toEqual(["shared", "shared", "shared"]);
    expect(parts.map((part) => part.type)).toEqual(["approximatelySign", "currency", "integer"]);
    expect(parts.map((part) => part.value).join("")).toBe("~$3");
  });

  test("formatRangeToParts gives an infinite end the type infinity", () => {
    const nf = new Intl.NumberFormat("en-US");
    for (const [start, end] of [[Infinity, 10000], ["1e400", 10000n], [5, Infinity], [Infinity, Infinity]]) {
      const parts = nf.formatRangeToParts(start, end);
      const infinite = parts.filter((part) => part.value === "\u221e");
      expect(infinite.length).toBe(1);
      expect(infinite[0].type).toBe("infinity");
    }
  });

  test.runIf(hasLocaleFormats)("formatRangeToParts gives equal ends of a percent range the percentage once", () => {
    expect(new Intl.NumberFormat("en", { style: "percent" }).formatRangeToParts(3, 3)).toEqual([
      { type: "approximatelySign", value: "~", source: "shared" },
      { type: "integer", value: "300", source: "shared" },
      { type: "percentSign", value: "%", source: "shared" },
    ]);
  });
});
