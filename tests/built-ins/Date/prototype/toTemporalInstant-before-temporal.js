/*---
description: Date.prototype.toTemporalInstant makes its instant when a script deleted Temporal before its first use
features: [Date, Temporal]
---*/

// Temporal is built on its first use (ADR 0266). A delete of the global
// before anything has used it builds nothing; the method then runs the build
// itself, which leaves the global deleted.
test("the Temporal global deleted before its first use", () => {
  delete globalThis.Temporal;
  const instant = new Date(0).toTemporalInstant();
  expect("Temporal" in globalThis).toBe(false);
  expect(instant.epochNanoseconds).toBe(0n);
  expect(instant.toString()).toBe("1970-01-01T00:00:00Z");
  expect(new Date(-1).toTemporalInstant().epochMilliseconds).toBe(-1);
  const Instant = Object.getPrototypeOf(instant).constructor;
  expect(Instant.name).toBe("Instant");
  expect(Instant.compare(instant, Instant.fromEpochMilliseconds(0))).toBe(0);
});
