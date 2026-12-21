/*---
description: Temporal, then Intl through a locale method, set up on first use, look up nothing a script can replace while they are set up
features: [Temporal, Intl]
---*/

import { DEFERRED_SETUP, installTripwire } from "./helpers/tripwire.js";

// captured before the tripwire: the probes below read nothing of the realm's but the property under test
const G = globalThis;
// a first use builds inside the watch, which allocates what the build makes: each test prints what its watch allocated,
// and scripts/test-cli-apps.ts requires a build's worth of it (a test that ran after the build would pass for nothing).
// With GOCCIA_LAZY_SETUP=0, or with heap snapshots (which name every built-in first), the builds have run before
const gc = Goccia.gc;
const numberProto = Number.prototype;
const wire = installTripwire({ defer: DEFERRED_SETUP });
afterAll(() => wire.uninstall());

test("the first use of Temporal sets it up with no lookup a script could change", () => {
  const before = gc.bytesAllocated;
  const r = wire.watch(() => G.Temporal);
  console.log(`first use allocated: Temporal ${gc.bytesAllocated - before}`);
  expect(r.threw).toBe(false);
  expect(r.hits).toEqual([]);
  expect(typeof r.value.PlainDate).toBe("function");
});

test("the first use of a locale method sets Intl up with no lookup a script could change", () => {
  const before = gc.bytesAllocated;
  const r = wire.watch(() => numberProto.toLocaleString);
  console.log(`first use allocated: Number.prototype.toLocaleString ${gc.bytesAllocated - before}`);
  expect(r.threw).toBe(false);
  expect(r.hits).toEqual([]);
  expect(r.value.name).toBe("toLocaleString");
  expect(wire.watch(() => G.Intl).hits).toEqual([]);
});
