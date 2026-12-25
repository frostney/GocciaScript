/*---
description: Date.prototype.toTemporalInstant in a ShadowRealm makes that realm's instant, whatever its global Temporal holds
features: [ShadowRealm, Date, Temporal]
---*/

test("the realm's own Temporal.Instant", () => {
  const realm = new ShadowRealm();
  expect(realm.evaluate("new Date(0).toTemporalInstant() instanceof Temporal.Instant")).toBe(true);
});

test("the realm's own Temporal.Instant, with the realm's Temporal taken away", () => {
  const realm = new ShadowRealm();
  expect(realm.evaluate(`
    const Instant = Temporal.Instant;
    Temporal.Instant.fromEpochMilliseconds = () => 1;
    globalThis.Temporal = undefined;
    const instant = new Date(0).toTemporalInstant();
    Object.getPrototypeOf(instant) === Instant.prototype && Instant.prototype.toString.call(instant)
  `)).toBe("1970-01-01T00:00:00Z");
});

// evaluate turns every error into a TypeError, so the realm tells the kind
test("an invalid date in a realm is a RangeError", () => {
  const realm = new ShadowRealm();
  expect(realm.evaluate("try { new Date(NaN).toTemporalInstant(); 'none' } catch (e) { e instanceof RangeError ? 'RangeError' : String(e) }"))
    .toBe("RangeError");
});

// a guard: realms never read the outer realm's Temporal, before this change too
test("the outer realm's Temporal taken away changes nothing in a realm", () => {
  const Outer = Temporal;
  try {
    globalThis.Temporal = undefined;
    const realm = new ShadowRealm();
    expect(realm.evaluate("String(new Date(5).toTemporalInstant())")).toBe("1970-01-01T00:00:00.005Z");
  } finally {
    globalThis.Temporal = Outer;
  }
});
