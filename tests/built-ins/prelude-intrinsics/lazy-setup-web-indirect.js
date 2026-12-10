/*---
description: The web platform's groups set up by a first use that does not name them (structuredClone, an atob error, an error report) look up nothing a script can replace, and a first clone sets up only its own refused prototypes
features: [DOMException, structuredClone, reportError, Blob]
---*/

import { DEFERRED_SETUP, installTripwire } from "./helpers/tripwire.js";

// captured before the tripwire, with what the tests pass them
const atob = globalThis.atob;
const structuredClone = globalThis.structuredClone;
const G = globalThis;
const reportError = globalThis.reportError;
const plain = { a: [1, 2] };
const error = new Error("reported");
// printed for scripts/test-cli-apps.ts, as lazy-setup-web-first.js prints it
const gc = Goccia.gc;
const wire = installTripwire({ defer: DEFERRED_SETUP });
afterAll(() => wire.uninstall());

const watched = (name, fn) => {
  const before = gc.bytesAllocated;
  const r = wire.watch(fn);
  console.log(`first use allocated: ${name} ${gc.bytesAllocated - before}`);
  expect(r.hits).toEqual([]);
  return r;
};

// first, so the tests after it show what it did not build: scripts/test-cli-apps.ts requires the atob error,
// TextEncoder, URL, Blob, Headers and the error report below to allocate their groups' builds, as they would not if
// the clone had built them
test("structuredClone of an object sets up its refused prototypes with no lookup a script could change", () => {
  const r = watched("structuredClone", () => structuredClone(plain));
  expect(r.threw).toBe(false);
  expect(r.value).toEqual({ a: [1, 2] });
  expect(r.value === plain).toBe(false);
});

test("atob's first error after the first clone sets DOMException up with no lookup a script could change", () => {
  const r = watched("atob", () => atob("!"));
  expect(r.threw).toBe(true);
  expect(r.error.name).toBe("InvalidCharacterError");
  expect(r.error instanceof globalThis.DOMException).toBe(true);
});

test("TextEncoder after the first clone still sets the encoding classes up, with no lookup a script could change", () => {
  const r = watched("TextEncoderAfterClone", () => G.TextEncoder);
  expect(r.threw).toBe(false);
  expect(r.value.name).toBe("TextEncoder");
});

test("URL after the first clone still sets URL and URLSearchParams up, with no lookup a script could change", () => {
  const r = watched("URLAfterClone", () => G.URL);
  expect(r.threw).toBe(false);
  expect(r.value.name).toBe("URL");
});

test("a Blob after the first clone still sets Blob and File up, with no lookup a script could change", () => {
  const r = watched("BlobAfterClone", () => G.Blob);
  expect(r.threw).toBe(false);
  expect(r.value.name).toBe("Blob");
});

test("Headers after the first clone still sets Headers, Response and fetch up, with no lookup a script could change", () => {
  const r = watched("HeadersAfterClone", () => G.Headers);
  expect(r.threw).toBe(false);
  expect(r.value.name).toBe("Headers");
});

test("the first error report sets the events up with no lookup a script could change", () => {
  let seen;
  globalThis.onerror = (message, source, line, column, e) => { seen = [message, e]; return true; };
  try {
    const r = watched("reportError", () => reportError(error));
    expect(r.threw).toBe(false);
    expect(seen[0]).toBe("Uncaught Error: reported");
    expect(seen[1]).toBe(error);
  } finally {
    globalThis.onerror = null;
  }
});
