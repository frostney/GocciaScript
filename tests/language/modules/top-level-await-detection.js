/*---
description: Module top-level await detection classifies top-level await forms as async and nested await inside functions, methods, static blocks, and class fields as synchronous
features: [top-level-await, defer-import-eval, explicit-resource-management, decorators, class-static-block, class-fields-public]
---*/

import defer * as tlaExpr from "./helpers/tla-detect-expr.js";
import defer * as tlaForAwait from "./helpers/tla-detect-for-await.js";
import defer * as tlaAwaitUsing from "./helpers/tla-detect-await-using.js";
import defer * as tlaForAwaitUsing from "./helpers/tla-detect-for-await-using.js";
import defer * as tlaTemplate from "./helpers/tla-detect-template.js";
import defer * as tlaDestructuringDefault from "./helpers/tla-detect-destructuring-default.js";
import defer * as tlaComputedClassKey from "./helpers/tla-detect-computed-class-key.js";
import defer * as tlaClassExtends from "./helpers/tla-detect-class-extends.js";
import defer * as tlaDecorator from "./helpers/tla-detect-decorator.js";
import defer * as tlaElementDecorator from "./helpers/tla-detect-element-decorator.js";
import defer * as tlaEnumInitializer from "./helpers/tla-detect-enum-initializer.ts";
import defer * as tlaJsxContainer from "./helpers/tla-detect-jsx-container.jsx";

import defer * as nonTlaAsyncArrow from "./helpers/tla-detect-non-tla-async-arrow.js";
import defer * as nonTlaAsyncMethod from "./helpers/tla-detect-non-tla-async-method.js";
import defer * as nonTlaClassStaticBlock from "./helpers/tla-detect-non-tla-class-static-block.js";
import defer * as nonTlaClassField from "./helpers/tla-detect-non-tla-class-field.js";

// Snapshot which deferred dependencies evaluated eagerly before any property access.
// Per Deferred Import Evaluation, only modules with top-level await evaluate eagerly.
const evaluatedBeforeAccess = [...(globalThis.__gocciaTLADetectLog || [])];

describe("module top-level await detection", () => {
  test("top-level await forms mark the module asynchronous and evaluate eagerly under import defer", () => {
    expect([...evaluatedBeforeAccess].sort()).toEqual([
      "await-using",
      "class-extends",
      "computed-class-key",
      "decorator",
      "destructuring-default",
      "element-decorator",
      "enum-initializer",
      "expr",
      "for-await",
      "for-await-using",
      "jsx-container",
      "template",
    ]);

    expect(tlaExpr.value).toBe("expr");
    expect(tlaForAwait.value).toBe(6);
    expect(tlaAwaitUsing.wasDisposed()).toBe(true);
    expect(tlaForAwaitUsing.value).toBe(1);
    expect(tlaTemplate.value).toBe("tpl:42");
    expect(tlaDestructuringDefault.value).toBe("default-val");
    expect(tlaComputedClassKey.value).toBe("computed-key");
    expect(tlaClassExtends.value).toBe("extended");
    expect(tlaDecorator.value).toBe("decorated");
    expect(tlaElementDecorator.value).toBe("decorated-method");
    expect(tlaEnumInitializer.value).toBe(3);
    expect(tlaJsxContainer.value).toBe("contained");
  });

  test("await inside async arrows, async methods, static blocks, and class fields stays deferred", async () => {
    expect(evaluatedBeforeAccess.includes("non-tla-async-arrow")).toBe(false);
    expect(evaluatedBeforeAccess.includes("non-tla-async-method")).toBe(false);
    expect(evaluatedBeforeAccess.includes("non-tla-class-static-block")).toBe(false);
    expect(evaluatedBeforeAccess.includes("non-tla-class-field")).toBe(false);

    expect(await nonTlaAsyncArrow.run()).toEqual(["arrow", "single"]);
    expect(globalThis.__gocciaTLADetectLog.includes("non-tla-async-arrow")).toBe(true);

    expect(await nonTlaAsyncMethod.run()).toEqual(["obj-method", "class-method"]);
    expect(globalThis.__gocciaTLADetectLog.includes("non-tla-async-method")).toBe(true);

    expect(await nonTlaClassStaticBlock.run()).toBe("static-block");
    expect(globalThis.__gocciaTLADetectLog.includes("non-tla-class-static-block")).toBe(true);

    expect(await nonTlaClassField.run()).toBe("class-field");
    expect(globalThis.__gocciaTLADetectLog.includes("non-tla-class-field")).toBe(true);
  });
});
