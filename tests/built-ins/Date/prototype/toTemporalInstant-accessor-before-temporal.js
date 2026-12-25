/*---
description: Date.prototype.toTemporalInstant reads no Temporal global a script defined before Temporal's first use
features: [Date, Temporal]
---*/

// Defining the global runs Temporal's build first (ADR 0266), which leaves the
// script's accessor in place; the method reads none of it.
test("an accessor in place of the Temporal global, defined before its first use, is not read and stays", () => {
  let reads = 0;
  const get = () => {
    reads++;
    throw new Error("read");
  };
  Object.defineProperty(globalThis, "Temporal", { get, configurable: true });
  const instant = new Date(0).toTemporalInstant();
  expect(reads).toBe(0);
  expect(instant.epochNanoseconds).toBe(0n);
  expect(instant.toString()).toBe("1970-01-01T00:00:00Z");
  expect(Object.getOwnPropertyDescriptor(globalThis, "Temporal").get).toBe(get);
});
