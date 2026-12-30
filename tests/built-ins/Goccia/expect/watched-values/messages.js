/*---
description: A failure message prints any value without calling its getters or a Proxy's traps (#2834), and the matcher reads each value as Vitest 4.1.10's message reads it (#3263)
features: [Goccia]
---*/

import { watchedValues } from "../../../console/helpers/watched-values.js";

// The text of a failure message runs none of a value's code; apart from it, the matcher makes the reads Vitest's
// message makes (ADR 0334). VITEST holds, for each of watchedValues()'s values in order and then for the list of all of
// them, what Vitest 4.1.10 ran during the five assertions below (the last: one), measured, as [name, times] runs.
const VITEST = [
  [["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1]],
  [["proxy.has", 2], ["proxy.get", 3]],
  [["outer proxy.has", 2], ["outer proxy.get", 3]],
  [["proxied array.has", 2], ["proxied array.get", 3]],
  [["proxied function.get", 5]],
  [],
  [["prototype proxy.has", 2], ["prototype proxy.get", 3]],
  [["prototype.constructor", 1], ["prototype[Symbol.toStringTag]", 2], ["prototype.constructor", 2], ["prototype[Symbol.toStringTag]", 1], ["prototype.constructor", 1], ["prototype[Symbol.toStringTag]", 2], ["prototype.constructor", 2], ["prototype[Symbol.toStringTag]", 3], ["prototype.constructor", 2], ["prototype[Symbol.toStringTag]", 2], ["prototype.constructor", 2], ["prototype[Symbol.toStringTag]", 2], ["prototype.constructor", 2], ["prototype[Symbol.toStringTag]", 2], ["prototype.constructor", 2], ["prototype[Symbol.toStringTag]", 2]],
  [["error.name", 5]],
  [["error prototype.name", 5]],
  [["aggregate.errors", 5]],
  [],
  [],
  [["regexp.source", 1], ["regexp.flags", 1], ["regexp.source", 2], ["regexp.flags", 1], ["regexp.source", 2], ["regexp.flags", 1], ["regexp.source", 2], ["regexp.flags", 1], ["regexp.source", 2], ["regexp.flags", 1], ["regexp.source", 2], ["regexp.flags", 1], ["regexp.source", 1]],
  [],
  [["array.x", 6]],
  [["arrayLike.length", 6]],
  [["set.size", 1], ["accessors.get", 1], ["accessors.throws", 1], ["set.size", 1], ["accessors.get", 1], ["accessors.throws", 1], ["set.size", 1], ["accessors.get", 1], ["accessors.throws", 1], ["set.size", 1], ["accessors.get", 1], ["accessors.throws", 1], ["set.size", 1], ["accessors.get", 1], ["accessors.throws", 1]],
  [["map.size", 1], ["proxy.get", 1], ["map.size", 1], ["proxy.get", 1], ["map.size", 1], ["proxy.get", 1], ["map.size", 1], ["proxy.get", 1], ["map.size", 1], ["proxy.get", 1]],
  [["typed array.length", 90]],
  [["function.name", 6]],
  [["function prototype[Symbol.toStringTag]", 16]],
  [["class parent proxy.get", 5]],
  [["array[1]", 12]],
  [["sparse array[3]", 12]],
  [["object[0]", 6]],
  [],
  [["deleted.g", 6]],
  [["frozen.g", 6]],
  [["wide.g", 6]],
  [["instance.g", 6]],
  [["null prototype.g", 6]],
  [],
  [],
  [],
  [["aggregate hidden errors", 5]],
  [["class.name", 6]],
  [["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1]],
  [["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1]],
  [["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1]],
  [["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1]],
  [],
  [["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1]],
  [["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1], ["accessors.get", 1], ["accessors.throws", 1]],
  [["accessors.get", 1], ["accessors.throws", 1]],
];
const expand = (runs) => runs.flatMap(([name, times]) => Array.from({ length: times }, () => name));
const fails = (f) => {
  try {
    f();
  } catch {
    return;
  }
  throw new Error("the assertion passed");
};

test("a failure message reads each value as Vitest's message reads it, and its text runs none of the value's code", () => {
  const { values, ran } = watchedValues();
  const got = [];
  for (const v of values) {
    const start = ran.length;
    fails(() => expect(v).toBe(1));
    fails(() => expect(1).toBe(v));
    fails(() => expect(v).toBeNull());
    fails(() => expect(v).toBeUndefined());
    fails(() => expect(v).not.toBe(v));
    got.push(ran.slice(start));
  }
  const start = ran.length;
  fails(() => expect(values).toBe(1));
  got.push(ran.slice(start));
  // each value whose reads differ, by its index, with what it read
  const differing = got.flatMap((reads, i) =>
    (JSON.stringify(reads) === JSON.stringify(expand(VITEST[i])) ? [] : [[i, reads]]));
  expect(differing).toEqual([]);
});
