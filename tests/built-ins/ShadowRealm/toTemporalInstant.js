/*---
description: Date.prototype.toTemporalInstant in a ShadowRealm makes that realm's instant, whatever its global Temporal holds
features: [ShadowRealm, Date, Temporal]
---*/

test("the realm's own Temporal.Instant, with the realm's global Temporal taken away", () => {
  const realm = new ShadowRealm();
  expect(realm.evaluate("new Date(0).toTemporalInstant() instanceof Temporal.Instant")).toBe(true);
  expect(realm.evaluate(`
    const Instant = Temporal.Instant;
    Temporal.Instant.fromEpochMilliseconds = () => 1;
    globalThis.Temporal = undefined;
    const instant = new Date(0).toTemporalInstant();
    Object.getPrototypeOf(instant) === Instant.prototype && Instant.prototype.toString.call(instant)
  `)).toBe("1970-01-01T00:00:00Z");
  expect(() => realm.evaluate("new Date(NaN).toTemporalInstant()")).toThrow(TypeError);
});

test("the outer realm's Temporal taken away changes nothing in a realm", () => {
  const Outer = Temporal;
  const Instant = Temporal.Instant;
  try {
    globalThis.Temporal = undefined;
    const realm = new ShadowRealm();
    expect(realm.evaluate("String(new Date(5).toTemporalInstant())")).toBe("1970-01-01T00:00:00.005Z");
    expect(Object.getPrototypeOf(new Date(5).toTemporalInstant())).toBe(Instant.prototype);
  } finally {
    globalThis.Temporal = Outer;
  }
});
