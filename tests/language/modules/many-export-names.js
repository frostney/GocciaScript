/*---
description: A module with more than a handful of export names answers each name, and lists them in code unit order
features: [modules]
---*/

// The engine looks a module's names up through a table once it has 16 or more of them (#3001); each helper here has
// more, declared out of order, so every read below goes through that table.
import * as ns from "./helpers/many-exports.js";
import { mango, apple, honeydew, $dollar, _under, quince } from "./helpers/many-exports.js";
import * as star from "./helpers/many-exports-star.js";
import { kiwi as starKiwi, plum as starPlum } from "./helpers/many-exports-star.js";
import * as indirect from "./helpers/many-exports-indirect.js";
import { re_mango, Zulu } from "./helpers/many-exports-indirect.js";
import * as keys from "./helpers/many-keys.json";
import { m as firstKey, h as lateKey } from "./helpers/many-keys.json";

const sortedNames = [
  "$dollar", "Alpha", "Echo", "Kilo", "Mike", "Zulu", "_under", "apple", "banana", "cherry", "date", "fig", "grape",
  "honeydew", "kiwi", "lemon", "lime", "mango", "nectarine", "olive", "papaya", "pear", "plum", "quince",
];

describe("a module with 24 export names", () => {
  test("a namespace lists every name once, in code unit order", () => {
    expect(Object.keys(ns)).toEqual(sortedNames);
  });

  test("each name answers its own binding, whatever form exported it", () => {
    // constants, an aliasing export list, and bindings that hold functions
    expect(mango).toBe("mango");
    expect($dollar).toBe("$dollar");
    expect(_under).toBe("_under");
    expect(apple).toBe("apple");
    expect(quince()).toBe("quince");
    expect(honeydew()).toBe("honeydew");
    for (const name of sortedNames) {
      const value = ns[name];
      expect(typeof value === "function" ? value() : value).toBe(name);
    }
  });

  test("a name the module does not export is undefined on its namespace", () => {
    expect(ns.missing).toBeUndefined();
    expect("missing" in ns).toBe(false);
    expect("mango" in ns).toBe(true);
  });
});

describe("export * of a module with 24 export names", () => {
  test("the namespace holds the star names and the module's own, in code unit order", () => {
    expect(Object.keys(star)).toEqual([...sortedNames, "own"].sort());
  });

  test("a local export wins over the star name it shares", () => {
    expect(star.kiwi).toBe("local kiwi");
    expect(starKiwi).toBe("local kiwi");
    expect(ns.kiwi).toBe("kiwi");
  });

  test("a star name answers the binding of the module that declares it", () => {
    expect(starPlum).toBe("plum");
    expect(star.own).toBe("own");
    expect(star.lime()).toBe("lime");
  });
});

describe("17 names re-exported by name", () => {
  test("the namespace lists the exported names, aliases included, in code unit order", () => {
    expect(Object.keys(indirect)).toEqual([
      "Alpha", "Zulu", "_under", "apple", "banana", "cherry", "date", "grape", "kiwi", "lemon", "olive", "plum",
      "re_Echo", "re_Mike", "re_fig", "re_mango", "re_papaya",
    ]);
  });

  test("a re-exported name and an alias answer the original binding", () => {
    expect(re_mango).toBe("mango");
    expect(Zulu).toBe("Zulu");
    expect(indirect.re_fig).toBe("fig");
    expect(indirect.mango).toBeUndefined();
  });
});

describe("a JSON module with 20 keys", () => {
  test("the namespace lists default and every key, in code unit order", () => {
    expect(Object.keys(keys)).toEqual([
      "10", "2", "A", "E", "M", "Z", "a", "b", "c", "d", "default", "f", "g", "h", "k", "l", "m", "n", "o", "p", "q",
    ]);
  });

  test("a key answers its value by name and on the namespace", () => {
    expect(firstKey).toBe(0);
    expect(lateKey).toBe(17);
    expect(keys["10"]).toBe(18);
    expect(keys.q).toBe(15);
    expect(keys.default.q).toBe(15);
  });
});
