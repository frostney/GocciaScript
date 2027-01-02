/*---
description: >
  A struct keeps a native record for each pointer written into it, so that the
  pointer's library stays known. The records count against the memory limit
  while the struct lives, and no longer once it is collected: 50,000 structs of
  64 pointers, about 40 MB of records, can be made one after the other under a
  32 MiB limit.
features: [FFI, Goccia.gc]
---*/

import { refusalOf, times } from "./helpers/fill.js";

describe("a struct's pointers under the memory limit", () => {
  const lib = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
  const Pointers = FFI.array("pointer", 64);
  const Table = FFI.struct({ entries: Pointers });
  const negate = lib.symbol("negate_i32");
  const written = Pointers.create(Array.from({ length: 64 }, () => negate));
  const none = Pointers.create();

  /** How many structs that stay fit under the limit. */
  const fitting = (entries) => {
    const kept = [];
    const refusal = refusalOf(100, () => { kept.push(Table.create({ entries })); });
    const count = kept.length;
    kept.length = 0;
    expect(refusal).toBeInstanceOf(RangeError);
    return count;
  };

  test("give their records back when the struct is collected", () => {
    let last = null;
    times(50, () => { last = Table.create({ entries: written }); });
    expect(last.entries[63].address).toBe(negate.address);
  });

  test("take room while the struct lives", () => {
    // about 800 bytes of records for each, beside about 1,070 of its own
    expect(fitting(written) < 0.75 * fitting(none)).toBe(true);
    expect(Table.create({ entries: written }).entries[0].address).toBe(negate.address);
  });
});
