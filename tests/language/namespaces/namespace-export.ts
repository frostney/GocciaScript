/*---
description: A module exports a namespace with export namespace, once for every declaration of the name
features: [namespace-declaration, modules]
---*/

import { Geometry, internalSecret } from "./helpers/geometry-namespace.ts";
import * as everything from "./helpers/geometry-namespace.ts";

test("an exported namespace is imported as its object", () => {
  expect(Geometry.unit).toBe(1);
  expect(Geometry.double(4)).toBe(8);
});

test("a second exported declaration of the namespace adds to the same export", () => {
  expect(Geometry.half(4)).toBe(2);
  expect(Object.keys(everything).sort()).toEqual(["Geometry", "internalSecret"]);
});

test("a namespace that is not exported stays inside its module", () => {
  expect(internalSecret()).toBe("internal");
});
