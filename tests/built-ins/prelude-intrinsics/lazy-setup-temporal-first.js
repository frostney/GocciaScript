/*---
description: Temporal, then Intl through a locale method, set up on first use, look up nothing a script can replace while they are set up
features: [Temporal, Intl]
---*/

import { DEFERRED_SETUP, installTripwire } from "./helpers/tripwire.js";

// captured before the tripwire: the probes below read nothing of the realm's but the property under test
const G = globalThis;
const numberProto = Number.prototype;
const wire = installTripwire({ defer: DEFERRED_SETUP });
afterAll(() => wire.uninstall());

test("the first use of Temporal sets it up with no lookup a script could change", () => {
  const r = wire.watch(() => G.Temporal);
  expect(r.threw).toBe(false);
  expect(r.hits).toEqual([]);
  expect(typeof r.value.PlainDate).toBe("function");
});

test("the first use of a locale method sets Intl up with no lookup a script could change", () => {
  const r = wire.watch(() => numberProto.toLocaleString);
  expect(r.threw).toBe(false);
  expect(r.hits).toEqual([]);
  expect(r.value.name).toBe("toLocaleString");
  expect(wire.watch(() => G.Intl).hits).toEqual([]);
});
