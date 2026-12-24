/*---
description: Temporal.ZonedDateTime.prototype.equals
features: [Temporal]
---*/

const isTemporal = typeof Temporal !== "undefined";

describe.runIf(isTemporal)("Temporal.ZonedDateTime.prototype.equals", () => {
  test("equals", () => {
    const a = new Temporal.ZonedDateTime(1000000000n, "UTC");
    const b = new Temporal.ZonedDateTime(1000000000n, "UTC");
    const c = new Temporal.ZonedDateTime(2000000000n, "UTC");
    expect(a.equals(b)).toBe(true);
    expect(a.equals(c)).toBe(false);
  });

  test("compares zones by their primary identifiers", () => {
    const equal = (one, two) => new Temporal.ZonedDateTime(0n, one).equals(new Temporal.ZonedDateTime(0n, two));
    expect(equal("Asia/Calcutta", "Asia/Kolkata")).toBe(true);
    expect(equal("asia/kolkata", "Asia/Calcutta")).toBe(true);
    expect(equal("Etc/GMT+0", "Zulu")).toBe(true);
    expect(equal("UTC", "GMT")).toBe(true);
    expect(equal("Asia/Calcutta", "UTC")).toBe(false);
    expect(equal("Europe/London", "Europe/Berlin")).toBe(false);
    expect(equal("+00:00", "UTC")).toBe(false);
    expect(equal("+01:00", "+0100")).toBe(true);
  });
});
