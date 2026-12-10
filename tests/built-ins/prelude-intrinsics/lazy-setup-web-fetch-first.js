/*---
description: fetch first sets up URL, TextEncoder and TextDecoder, Blob and File inside its own set-up, and looks up nothing a script can replace while they are set up
features: [fetch, URL, TextEncoder, Blob]
---*/

import { DEFERRED_SETUP, installTripwire } from "./helpers/tripwire.js";

const G = globalThis;
// printed for scripts/test-cli-apps.ts, as lazy-setup-web-first.js prints it
const gc = Goccia.gc;
const wire = installTripwire({ defer: DEFERRED_SETUP });
afterAll(() => wire.uninstall());

test("the first use of fetch sets up the groups its own set-up uses with no lookup a script could change", () => {
  const before = gc.bytesAllocated;
  const r = wire.watch(() => G.fetch);
  console.log(`first use allocated: fetch ${gc.bytesAllocated - before}`);
  expect(r.threw).toBe(false);
  expect(r.hits).toEqual([]);
  expect(r.value.name).toBe("fetch");
  for (const k of ["URL", "URLSearchParams", "TextEncoder", "TextDecoder", "Blob", "File", "Headers", "Response"])
    expect(wire.watch(() => G[k]).hits).toEqual([]);
});
