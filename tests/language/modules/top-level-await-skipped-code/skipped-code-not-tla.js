/*---
description: An await in code the parser reads and then drops does not mark the module as having top-level await
features: [top-level-await, defer-import-eval]
---*/

import defer * as loopHead from "../helpers/tla-detect-non-tla-skipped-loop.js";
import defer * as loopBody from "../helpers/tla-detect-non-tla-skipped-while.js";
import defer * as equality from "../helpers/tla-detect-non-tla-refused-equality.js";
import defer * as member from "../helpers/tla-detect-non-tla-dropped-member.ts";
import defer * as awaitBefore from "../helpers/tla-detect-await-before-skipped-loop.js";

const evaluatedBeforeAccess = [...(globalThis.__gocciaTLADetectLoopLog || [])];

describe("an await in dropped code of a deferred module", () => {
  test("only an await in code that runs evaluates the module eagerly", () => {
    expect(evaluatedBeforeAccess).toEqual(["await-before-loop"]);
    expect(awaitBefore.value).toBe("key");
  });

  test("a skipped loop's head", () => {
    expect(loopHead.value).toBe(0);
    expect(globalThis.__gocciaTLADetectLoopLog.at(-1)).toBe("skipped-loop");
  });

  test("the bodies of a skipped while and do-while loop", () => {
    expect(loopBody.value).toBe(1);
    expect(globalThis.__gocciaTLADetectLoopLog.at(-1)).toBe("skipped-while");
  });

  test("an operand of ==, whose result warning recovery makes undefined", () => {
    expect(equality.value).toBe(undefined);
    expect(globalThis.__gocciaTLADetectLoopLog.at(-1)).toBe("refused-equality");
  });

  test("the computed key of an abstract member", () => {
    expect(member.value).toBe(2);
    expect(globalThis.__gocciaTLADetectLoopLog.at(-1)).toBe("dropped-member");
  });
});
