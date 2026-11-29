/*---
description: >
  A class with decorators before its default export is the entry's first module syntax, and it still
  makes an entry with no explicit source type a Module (ADR 0140), even with
  --compat-var: its top-level var lives in the module environment, and
  top-level this is undefined (ES2026 §16.2.1.6.4).
features: [modules, decorators, compat-var]
---*/

var detectedModuleVar = "module";
const topLevelThis = this;
const decoratedNames = [];
const record = (value, context) => {
  decoratedNames.push(context.name);
};

@record export default class {}

describe("an entry whose first module syntax is a decorated export", () => {
  test("the class is decorated", () => {
    expect(decoratedNames.length).toBe(1);
  });

  test("a top-level var is not a global property", () => {
    expect(globalThis.detectedModuleVar).toBeUndefined();
    expect(detectedModuleVar).toBe("module");
  });

  test("top-level this is undefined", () => {
    expect(topLevelThis).toBeUndefined();
  });
});
