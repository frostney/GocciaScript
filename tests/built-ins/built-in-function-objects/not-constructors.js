/*---
description: >
  A built-in function that the standards do not identify as a constructor has no [[Construct]] and no own
  "prototype" (ECMA-262, ECMAScript Standard Built-in Objects; Web IDL's operations), in the main realm and in a
  ShadowRealm; the standards' constructors still construct.
features: [built-in-function-objects, ShadowRealm]
---*/

import {
  CONSTRUCTORS,
  CONSTRUCTORS_WITHOUT_PROTOTYPE,
  findingsText,
  isConstructor,
  reachableFunctions,
} from "./helpers/walk.js";

const found = reachableFunctions();
const byPath = new Map(found);
const findings = JSON.parse(findingsText());
const getter = (o, k) => Object.getOwnPropertyDescriptor(o, k).get;

describe("built-in functions that are not constructors", () => {
  test("no function a script reaches from the built-ins, other than the standards' constructors, is a constructor", () => {
    expect(findings.constructors).toEqual([]);
  });

  test("no function a script reaches from the built-ins, other than the standards' constructors, has an own prototype", () => {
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

  test("new agrees with Reflect.construct on every function that is not a constructor", () => {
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

  test("in a ShadowRealm, no function a script reaches, other than the standards' constructors, is a constructor or has an own prototype", async () => {
    const realm = new ShadowRealm();
    const realmFindingsText = await realm.importValue("./helpers/walk.js", "findingsText");
    expect(JSON.parse(realmFindingsText())).toEqual({ constructors: [], prototypes: [] });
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

describe("the prelude functions written as methods keep what a script sees", () => {
  const usp = Object.getPrototypeOf(new URLSearchParams("a=1").entries());
  const values = [
    [globalThis, "atob", "atob", 1],
    [globalThis, "btoa", "btoa", 1],
    [globalThis, "structuredClone", "structuredClone", 1],
    [globalThis, "fetch", "fetch", 1],
    [globalThis, "setTimeout", "setTimeout", 1],
    [globalThis, "setInterval", "setInterval", 1],
    [globalThis, "clearTimeout", "clearTimeout", 0],
    [globalThis, "clearInterval", "clearInterval", 0],
    [RegExp.prototype, "compile", "compile", 2],
    [usp, "next", "next", 0],
  ];
  const dateGetters = ["calendarId", "era", "eraYear", "year", "month", "monthCode", "day", "dayOfWeek", "dayOfYear",
    "weekOfYear", "yearOfWeek", "daysInWeek", "daysInMonth", "daysInYear", "monthsInYear", "inLeapYear"];
  const getters = [];
  for (const C of ["PlainDate", "PlainDateTime", "ZonedDateTime"]) for (const k of dateGetters) getters.push([C, k]);
  for (const k of ["calendarId", "era", "eraYear", "year", "month", "monthCode", "daysInYear", "daysInMonth",
    "monthsInYear", "inLeapYear"]) getters.push(["PlainYearMonth", k]);
  for (const k of ["calendarId", "monthCode", "day"]) getters.push(["PlainMonthDay", k]);
  const nativeSource = (name) => `function ${name}() { [native code] }`;

  test("the operations and methods keep their name, length and native source", () => {
    const differ = [];
    for (const [owner, key, name, length] of values) {
      const f = owner[key];
      if (f.name !== name || f.length !== length || Function.prototype.toString.call(f) !== nativeSource(name))
        differ.push(key);
    }
    expect(differ).toEqual([]);
  });

  test("the operations and methods stay writable and configurable data properties", () => {
    const differ = values.filter(([owner, key]) => {
      const d = Object.getOwnPropertyDescriptor(owner, key);
      return typeof d.value !== "function" || d.writable !== true || d.configurable !== true;
    });
    expect(differ.map(([, key]) => key)).toEqual([]);
  });

  test("the Temporal getters keep their name, length and native source", () => {
    const differ = getters.filter(([C, k]) => {
      const f = getter(Temporal[C].prototype, k);
      return f.name !== `get ${k}` || f.length !== 0 || Function.prototype.toString.call(f) !== nativeSource(`get ${k}`);
    });
    expect(differ.map(([C, k]) => `${C}.prototype.${k}`)).toEqual([]);
  });

  test("the Temporal getters stay configurable, not enumerable accessors without a setter", () => {
    const differ = getters.filter(([C, k]) => {
      const d = Object.getOwnPropertyDescriptor(Temporal[C].prototype, k);
      return d.set !== undefined || d.enumerable !== false || d.configurable !== true;
    });
    expect(differ.map(([C, k]) => `${C}.prototype.${k}`)).toEqual([]);
  });
});
