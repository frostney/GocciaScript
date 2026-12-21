/*---
description: The web platform's globals, set up on first use one group at a time, look up nothing a script can replace while they are set up
features: [URL, TextEncoder, DOMException, EventTarget, Blob, fetch]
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

// each group in turn: DOMException's, TextEncoder and TextDecoder's, URL's, the events', Blob and File's, then
// Headers, Response and fetch's, whose build finds the others built
const firstUse = (name, read) => {
  const before = gc.bytesAllocated;
  const r = wire.watch(read);
  console.log(`first use allocated: ${name} ${gc.bytesAllocated - before}`);
  expect(r.threw).toBe(false);
  expect(r.hits).toEqual([]);
  return r.value;
};

test("the first use of DOMException sets it up with no lookup a script could change", () => {
  expect(firstUse("DOMException", () => G.DOMException).name).toBe("DOMException");
});

test("the first use of TextEncoder sets it and TextDecoder up with no lookup a script could change", () => {
  expect(firstUse("TextEncoder", () => G.TextEncoder).name).toBe("TextEncoder");
  expect(wire.watch(() => G.TextDecoder).hits).toEqual([]);
});

test("the first use of URL sets it and URLSearchParams up with no lookup a script could change", () => {
  expect(firstUse("URL", () => G.URL).name).toBe("URL");
  expect(wire.watch(() => G.URLSearchParams).hits).toEqual([]);
});

test("the first use of Event sets the events up with no lookup a script could change", () => {
  expect(firstUse("Event", () => G.Event).name).toBe("Event");
  for (const k of ["ErrorEvent", "PromiseRejectionEvent", "CustomEvent", "AbortController", "AbortSignal"]) expect(wire.watch(() => G[k]).hits).toEqual([]);
});

test("the first use of Blob sets it and File up with no lookup a script could change", () => {
  expect(firstUse("Blob", () => G.Blob).name).toBe("Blob");
  expect(wire.watch(() => G.File).hits).toEqual([]);
});

test("the first use of Headers sets Headers, Response and fetch up with no lookup a script could change", () => {
  expect(firstUse("Headers", () => G.Headers).name).toBe("Headers");
  for (const k of ["Response", "fetch"]) expect(wire.watch(() => G[k]).hits).toEqual([]);
});
