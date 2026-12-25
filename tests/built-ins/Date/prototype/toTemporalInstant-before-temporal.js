/*---
description: Date.prototype.toTemporalInstant makes its instant when a script took Temporal away before its first use
features: [Date, Temporal]
---*/

// Temporal is built on its first use (ADR 0266). A script that deletes the
// global, or puts an accessor in its place, before anything has used it
// still gets the instant: the method runs the build itself, which leaves the
// global as the script made it.
test("the Temporal global deleted before its first use", () => {
  delete globalThis.Temporal;
  const instant = new Date(0).toTemporalInstant();
  expect("Temporal" in globalThis).toBe(false);
  expect(instant.epochNanoseconds).toBe(0n);
  expect(instant.toString()).toBe("1970-01-01T00:00:00Z");
  expect(new Date(-1).toTemporalInstant().epochMilliseconds).toBe(-1);
  expect(() => new Date(NaN).toTemporalInstant()).toThrow(RangeError);
  const Instant = Object.getPrototypeOf(instant).constructor;
  expect(Instant.name).toBe("Instant");
  expect(Instant.compare(instant, Instant.fromEpochMilliseconds(0))).toBe(0);
});
