/*---
description: Intl, then Temporal, set up on first use, look up nothing a script can replace while they are set up
features: [Temporal, Intl]
---*/

import { DEFERRED_SETUP, installTripwire } from "./helpers/tripwire.js";

// captured before the tripwire: the probes below read nothing of the realm's but the property under test
const G = globalThis;
// a first use builds inside the watch, which allocates what the build makes: each test prints what its watch allocated,
// and scripts/test-cli-apps.ts requires a build's worth of it (a test that ran after the build would pass for nothing).
// With GOCCIA_LAZY_SETUP=0, or with heap snapshots (which name every built-in first), the builds have run before
const gc = Goccia.gc;
const wire = installTripwire({ defer: DEFERRED_SETUP });
afterAll(() => wire.uninstall());

test("the first use of Intl sets it up, and not Temporal, with no lookup a script could change", () => {
  const before = gc.bytesAllocated;
  const r = wire.watch(() => G.Intl);
  console.log(`first use allocated: Intl ${gc.bytesAllocated - before}`);
  expect(r.threw).toBe(false);
  expect(r.hits).toEqual([]);
  expect(typeof r.value.DateTimeFormat).toBe("function");
  // Temporal's set-up is twice Intl's: a build's worth here says that Intl did not run it
  const beforeTemporal = gc.bytesAllocated;
  const t = wire.watch(() => G.Temporal);
  console.log(`first use allocated: Temporal ${gc.bytesAllocated - beforeTemporal}`);
  expect(t.hits).toEqual([]);
  expect(typeof t.value.Duration).toBe("function");
});
