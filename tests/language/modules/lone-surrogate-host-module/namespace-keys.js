/*---
description: >
  A host's JSON module (a virtual module of the config) lists each export name once under its own UTF-16 code units,
  a lone surrogate included, and reads its value.
features: [modules, namespace-imports]
---*/

import * as data from "host:lone-surrogate-keys";

describe("a host module with lone-surrogate export names", () => {
  test("lists each name once, in code unit order", () => {
    expect(Object.keys(data)).toEqual(["a", "default", "\ud800", "\ud801", "\ufffd"]);
  });

  test("reads the value of each name", () => {
    expect(data["\ud800"]).toBe(1);
    expect(data["\ud801"]).toBe(2);
    expect(data["\ufffd"]).toBe(3);
    expect(data.a).toBe(4);
  });
});
