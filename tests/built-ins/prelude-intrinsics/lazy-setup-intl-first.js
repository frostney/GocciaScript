/*---
description: Intl, and Temporal through it, set up on first use, look up nothing a script can replace while they are set up
features: [Temporal, Intl]
---*/

import { DEFERRED_SETUP, installTripwire } from "./helpers/tripwire.js";

// captured before the tripwire: the probes below read nothing of the realm's but the property under test
const G = globalThis;
const wire = installTripwire({ defer: DEFERRED_SETUP });
afterAll(() => wire.uninstall());

test("the first use of Intl sets it and Temporal up with no lookup a script could change", () => {
  const r = wire.watch(() => G.Intl);
  expect(r.threw).toBe(false);
  expect(r.hits).toEqual([]);
  expect(typeof r.value.DateTimeFormat).toBe("function");
  const t = wire.watch(() => G.Temporal);
  expect(t.hits).toEqual([]);
  expect(typeof t.value.Duration).toBe("function");
});
