/*---
description: A module with top-level await starts without calling a property a script can replace (ES2026 §16.2.1.7.3.2 ExecuteModule step 10, AsyncBlockStart)
features: [top-level-await, async-generators]
---*/

import { calls, restore } from "./helpers/replaces-async-generator-next.js";

const value = await Promise.resolve("awaited");
const callsAsTheModuleRan = [...calls];
restore();

test("a replaced %AsyncGeneratorPrototype%.next does not start the module", () => {
  expect(value).toBe("awaited");
  expect(callsAsTheModuleRan).toEqual([]);
});
