/*---
description: >
  A built-in function that the standards do not identify as a constructor has no [[Construct]] and no own
  "prototype" (ECMA-262, ECMAScript Standard Built-in Objects; Web IDL's operations), in the main realm and in a
  ShadowRealm; the standards' constructors still construct. The functions checked are the ones a walk reaches from
  the global object and from the hidden roots helpers/walk.js lists.
features: [built-in-function-objects, ShadowRealm]
---*/

import {
  CONSTRUCTORS,
  CONSTRUCTORS_WITHOUT_PROTOTYPE,
  findingsText,
  isConstructor,
  missingHiddenRoots,
  reachableFunctions,
} from "./helpers/walk.js";

const found = reachableFunctions();
const byPath = new Map(found);
const findings = JSON.parse(findingsText());
const getter = (o, k) => Object.getOwnPropertyDescriptor(o, k).get;

describe("built-in functions that are not constructors", () => {
  test("no function reached from the global object or a hidden root, other than the standards' constructors, is a constructor", () => {
    expect(findings.constructors).toEqual([]);
  });

  test("no function reached from the global object or a hidden root, other than the standards' constructors, has an own prototype", () => {
    expect(findings.prototypes).toEqual([]);
  });

  test("new on a global operation, RegExp.prototype.compile or a Temporal getter throws a TypeError", () => {
    expect(() => new atob("")).toThrow(TypeError);
    expect(() => new structuredClone(1)).toThrow(TypeError);
    expect(() => new fetch("data:,")).toThrow(TypeError);
    expect(() => new RegExp.prototype.compile()).toThrow(TypeError);
    const year = getter(Temporal.PlainDate.prototype, "year");
    expect(() => new year()).toThrow(TypeError);
    expect(() => Reflect.construct(Object, [], btoa)).toThrow(TypeError);
  });

  test("new agrees with Reflect.construct on every function reached that is not a constructor", () => {
    const constructed = [];
    for (const [path, f] of found) {
      if (isConstructor(f)) continue;
      try {
        new f();
        constructed.push(path);
      } catch (e) {
        if (!(e instanceof TypeError)) constructed.push(`${path} threw ${e}`);
      }
    }
    expect(constructed).toEqual([]);
  });

  test("in a ShadowRealm, no function reached from the global object or a hidden root, other than the standards' constructors, is a constructor or has an own prototype", async () => {
    const realm = new ShadowRealm();
    const realmFindingsText = await realm.importValue("./helpers/walk.js", "findingsText");
    expect(JSON.parse(realmFindingsText())).toEqual({ constructors: [], prototypes: [] });
  });
});

describe("the hidden roots of the walk", () => {
  test("each one is there in the main realm, and each capture caught a function", () => {
    expect(missingHiddenRoots()).toEqual([]);
  });
});

describe("the standards' constructors", () => {
  test("each is reached from the built-ins and is a constructor", () => {
    const missing = CONSTRUCTORS.filter((path) => !byPath.has(path) || !isConstructor(byPath.get(path)));
    expect(missing).toEqual([]);
  });

  test("each but Proxy has an own prototype", () => {
    const missing = CONSTRUCTORS.filter(
      (path) => byPath.has(path) && !CONSTRUCTORS_WITHOUT_PROTOTYPE.includes(path) && !Object.hasOwn(byPath.get(path), "prototype"),
    );
    expect(missing).toEqual([]);
    expect(Object.hasOwn(Proxy, "prototype")).toBe(false);
  });
});
