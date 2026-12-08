/*---
description: JSON.parse with a reviver preserves parsed values when garbage collection runs while parse records grow
features: [JSON.parse, Goccia.gc]
---*/

import { sweepCollectionInStore } from "../../../../fixtures/gc/nursery.js";

const hasGocciaGc =
  typeof Goccia !== "undefined" &&
  typeof Goccia.gc === "function" &&
  typeof Goccia.gc.bytesAllocated === "number";

const identity = (key, value) => value;

// Each document puts its fifth parsed value (in post-order) on the parse-record
// array's first growth (4 to 8 entries, an 80-byte allocation that stays young at
// every nursery size the helper measures). Sweeping in 56-byte steps across the
// parse's allocation window places a minor collection inside that growth regardless
// of nursery size or surrounding allocations (56 bytes plus the helper's 16-byte
// overshoot is still below the 80-byte growth cell).
// A run means something plainly and under --gc-verify. Under --gc-stress every
// allocation collects into old space, so the nursery helper cannot place a
// boundary sweep and throws its measurement or no-collection error on both
// broken and fixed builds. Under --gc-stress with --gc-verify together,
// verifying the heap at every allocation during test boot exceeds typical
// per-test deadlines.
describe.runIf(hasGocciaGc)("JSON.parse reviver record growth across garbage collection", () => {
  test("an array property survives a collection while parse records grow", () => {
    const text = '{"a":1,"b":2,"c":[1,2]}';
    let bad = 0;
    sweepCollectionInStore((trackStore) => {
      let out;
      trackStore(() => { out = JSON.parse(text, identity); });
      if (!Array.isArray(out.c) || out.c.length !== 2 || out.c[0] !== 1 || out.c[1] !== 2) {
        bad += 1;
      }
    }, 56);
    expect(bad).toBe(0);
  });

  test("a nested object property survives a collection while parse records grow", () => {
    const text = '{"a":1,"b":2,"o":{"x":1,"y":2}}';
    let bad = 0;
    sweepCollectionInStore((trackStore) => {
      let out;
      trackStore(() => { out = JSON.parse(text, identity); });
      if (typeof out.o !== "object" || out.o === null || out.o.x !== 1 || out.o.y !== 2) {
        bad += 1;
      }
    }, 56);
    expect(bad).toBe(0);
  });

  test("a string property survives a collection while parse records grow", () => {
    const text = '{"a":1,"b":2,"c":3,"d":4,"s":"val"}';
    let bad = 0;
    sweepCollectionInStore((trackStore) => {
      let out;
      trackStore(() => { out = JSON.parse(text, identity); });
      if (out.s !== "val") {
        bad += 1;
      }
    }, 56);
    expect(bad).toBe(0);
  });

  test("the root object survives a collection while parse records grow", () => {
    const text = '{"a":1,"b":2,"c":3,"d":4}';
    let bad = 0;
    sweepCollectionInStore((trackStore) => {
      let out;
      trackStore(() => { out = JSON.parse(text, identity); });
      if (typeof out !== "object" || out === null || out.a !== 1 || out.d !== 4) {
        bad += 1;
      }
    }, 56);
    expect(bad).toBe(0);
  });
});
