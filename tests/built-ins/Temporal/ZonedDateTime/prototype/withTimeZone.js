/*---
description: Temporal.ZonedDateTime.prototype.withTimeZone
features: [Temporal]
---*/

const isTemporal = typeof Temporal !== "undefined";

describe.runIf(isTemporal)("Temporal.ZonedDateTime.prototype.withTimeZone", () => {
  test("withTimeZone", () => {
    const zdt = new Temporal.ZonedDateTime(0n, "UTC");
    const rezoned = zdt.withTimeZone("UTC");
    expect(rezoned.timeZoneId).toBe("UTC");
    expect(rezoned.epochMilliseconds).toBe(0);
  });

  test("a zone keeps the identifier's own spelling however it is written", () => {
    const zdt = new Temporal.ZonedDateTime(0n, "UTC");
    for (const id of ["Europe/London", "Asia/Calcutta", "Etc/GMT+5", "UTC", "Zulu"]) {
      for (const spelled of [id, id.toLowerCase(), id.toUpperCase(), id]) {
        expect(zdt.withTimeZone(spelled).timeZoneId).toBe(id);
        expect(new Temporal.ZonedDateTime(0n, spelled).timeZoneId).toBe(id);
      }
    }
  });

  test("an ISO string names its zone after a zone of that name was used", () => {
    const zdt = new Temporal.ZonedDateTime(0n, "Europe/London");
    expect(zdt.withTimeZone("2020-01-01T00:00[europe/london]").timeZoneId).toBe("Europe/London");
    expect(() => new Temporal.ZonedDateTime(0n, "2020-01-01T00:00[Europe/London]")).toThrow(RangeError);
  });

  test("a string that names no zone throws", () => {
    const zdt = new Temporal.ZonedDateTime(0n, "UTC");
    for (const name of ["", "Europe/Nowhere", "__proto__", "constructor", "\u212Akst", "UTC "]) {
      expect(() => zdt.withTimeZone(name)).toThrow(RangeError);
      expect(() => new Temporal.ZonedDateTime(0n, name)).toThrow(RangeError);
    }
  });
});
