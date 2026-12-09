/*---
description: The host modules set up on their first import (json5, jsonl, csv and tsv, yaml and toml, semver, async_hooks) look up nothing a script can replace while they are set up
features: [Goccia]
---*/

import { installTripwire } from "./helpers/tripwire.js";

// a first import builds inside the watch, which allocates what the build makes: each test prints what its watch
// allocated, and scripts/test-cli-apps.ts requires a build's worth of it (a test that ran after the build would pass
// for nothing). With GOCCIA_LAZY_SETUP=0, or with heap snapshots (which run every build first), the builds have run
// before
const gc = Goccia.gc;
const wire = installTripwire();
afterAll(() => wire.uninstall());

// each module's first import in this engine: nothing above imported any of them
const SPECIFIERS = ["goccia:json5", "goccia:jsonl", "goccia:csv", "goccia:tsv", "goccia:yaml", "goccia:toml",
  "goccia:semver", "node:async_hooks"];

for (const specifier of SPECIFIERS) {
  test(`the first import of ${specifier} sets it up with no lookup a script could change`, async () => {
    const before = gc.bytesAllocated;
    const r = await wire.watchAsync(() => import(specifier));
    console.log(`first import allocated: ${specifier} ${gc.bytesAllocated - before}`);
    expect(r.threw).toBe(false);
    expect(r.hits).toEqual([]);
    expect(Object.keys(r.value).length > 0).toBe(true);
  });
}

test("the set-up modules work after their first import", async () => {
  const JSON5 = await import("goccia:json5");
  expect(JSON5.parse("{a: 1,}")).toEqual({ a: 1 });
  const CSV = await import("goccia:csv");
  expect(CSV.parse("a,b\n1,2")).toEqual([{ a: "1", b: "2" }]);
  const semver = await import("goccia:semver");
  expect(semver.satisfies("1.2.3", "^1.0.0")).toBe(true);
  const { AsyncLocalStorage } = await import("node:async_hooks");
  const storage = new AsyncLocalStorage();
  expect(storage.run(5, () => storage.getStore())).toBe(5);
});
