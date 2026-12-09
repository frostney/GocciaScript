/*---
description: The web platform's groups set up by a first use that does not name them (an atob error, structuredClone, an error report) look up nothing a script can replace
features: [DOMException, structuredClone, reportError, Blob]
---*/

import { DEFERRED_SETUP, installTripwire } from "./helpers/tripwire.js";

// captured before the tripwire, with what the tests pass them
const atob = globalThis.atob;
const structuredClone = globalThis.structuredClone;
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

test("atob's first error sets DOMException up with no lookup a script could change", () => {
  const r = watched("atob", () => atob("!"));
  expect(r.threw).toBe(true);
  expect(r.error.name).toBe("InvalidCharacterError");
  expect(r.error instanceof globalThis.DOMException).toBe(true);
});

test("structuredClone of an object sets Blob and File up with no lookup a script could change", () => {
  const r = watched("structuredClone", () => structuredClone(plain));
  expect(r.threw).toBe(false);
  expect(r.value).toEqual({ a: [1, 2] });
  expect(r.value === plain).toBe(false);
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
