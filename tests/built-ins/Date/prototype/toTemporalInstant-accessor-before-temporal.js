/*---
description: Date.prototype.toTemporalInstant reads no Temporal global a script defined before Temporal's first use
features: [Date, Temporal]
---*/

test("an accessor in place of the Temporal global, defined before its first use, is not read", () => {
  let reads = 0;
  Object.defineProperty(globalThis, "Temporal", { get() { reads++; throw new Error("read"); }, configurable: true });
  const instant = new Date(0).toTemporalInstant();
  expect(reads).toBe(0);
  expect(instant.epochNanoseconds).toBe(0n);
  expect(instant.toString()).toBe("1970-01-01T00:00:00Z");
});
