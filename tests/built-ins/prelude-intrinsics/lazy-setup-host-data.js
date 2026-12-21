/*---
description: A data file (JSON5, JSONL, CSV, TOML) imported before its host module sets the module up with no lookup a script can replace
features: [Goccia]
---*/

import { installTripwire } from "./helpers/tripwire.js";

// ADR 0267: a data file's format calls its host module's build, so the first import of a .json5, .jsonl, .csv or .toml
// file builds the module inside the watch (one file per group; YAML shares TOML's). As in lazy-setup-host-modules.js,
// each test prints what its watch allocated for scripts/test-cli-apps.ts to compare with GOCCIA_LAZY_SETUP=0
const gc = Goccia.gc;
const wire = installTripwire();
afterAll(() => wire.uninstall());

// nothing above imported a host module or a data file; each import names its file literally, which the test runner
// grants it to read
const FILES = [
  ["./helpers/lazy-fixture.json5", () => import("./helpers/lazy-fixture.json5"), (m) => expect(m.b).toEqual([2])],
  ["./helpers/lazy-fixture.jsonl", () => import("./helpers/lazy-fixture.jsonl"), (m) => expect([m[0], m[1]]).toEqual([{ a: 1 }, { a: 2 }])],
  ["./helpers/module-fixture.csv", () => import("./helpers/module-fixture.csv"), (m) => expect(m[0]).toEqual({ a: "1", b: "2" })],
  ["./helpers/lazy-fixture.toml", () => import("./helpers/lazy-fixture.toml"), (m) => expect(m.b).toEqual({ c: "x" })],
];

for (const [file, load, check] of FILES) {
  test(`the first import of ${file} sets its format up with no lookup a script could change`, async () => {
    const before = gc.bytesAllocated;
    const r = await wire.watchAsync(load);
    console.log(`first import allocated: ${file} ${gc.bytesAllocated - before}`);
    expect(r.threw).toBe(false);
    expect(r.hits).toEqual([]);
    check(r.value);
  });
}
