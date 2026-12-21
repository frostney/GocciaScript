/*---
description: A data file whose format shares a host module's build with another (TSV with CSV, YAML with TOML, JSONC with JSON5) sets the module up with no lookup a script can replace when it is imported first
features: [Goccia]
---*/

import { installTripwire } from "./helpers/tripwire.js";

// ADR 0267: lazy-setup-host-data.js makes the first use of each group a .json5, .jsonl, .csv or .toml file; this file
// makes it the group's other formats, in an engine of its own (each test file gets one). As there, each test prints
// what its watch allocated for scripts/test-cli-apps.ts to compare with GOCCIA_LAZY_SETUP=0
const gc = Goccia.gc;
const wire = installTripwire();
afterAll(() => wire.uninstall());

// nothing above imported a host module or a data file; each import names its file literally, which the test runner
// grants it to read
const FILES = [
  ["./helpers/lazy-fixture.jsonc", () => import("./helpers/lazy-fixture.jsonc"), (m) => expect(m.b).toEqual([2])],
  ["./helpers/lazy-fixture.tsv", () => import("./helpers/lazy-fixture.tsv"), (m) => expect(m[0]).toEqual({ x: "1", y: "2" })],
  ["./helpers/lazy-fixture.yaml", () => import("./helpers/lazy-fixture.yaml"), (m) => expect(m.b).toEqual([2, 3])],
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
