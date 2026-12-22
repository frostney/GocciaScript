/*---
description: A function may capture 65,536 bindings of the functions around it; one that captures more is a catchable SyntaxError
features: [ShadowRealm]
---*/

const UPVALUE_LIMIT = "Too many upvalues in one function: more than 65536";
const realm = new ShadowRealm();
const list = (count, item, separator = " ") =>
  Array.from({ length: count }, (_, i) => item(i)).join(separator);

// inner captures every a<i> of outer (through mid) and every b<i> of mid; outer's and mid's own bindings stay below
// the register limit
const captures = (total) => {
  const outer = 33000;
  const mid = total - outer;
  return `(() => {
    ${list(outer, (i) => `const a${i} = ${i};`)}
    const m = () => {
      ${list(mid, (i) => `const b${i} = ${100000 + i};`)}
      const inner = () => [${list(outer, (i) => `a${i}`, ",")}, ${list(mid, (i) => `b${i}`, ",")}].length;
      return inner();
    };
    return m();
  })()`;
};

const compileError = (compile) => {
  try {
    compile();
  } catch (error) {
    return error;
  }
  return undefined;
};

describe("captured binding limit", () => {
  test("a function that captures 65,536 bindings runs", () => {
    expect(realm.evaluate(captures(65536))).toBe(65536);
  });

  test("a function that captures 65,537 bindings is a SyntaxError", () => {
    const error = compileError(() => realm.evaluate(captures(65537)));
    expect(error instanceof SyntaxError).toBe(true);
    expect(error.message.includes(UPVALUE_LIMIT)).toBe(true);
  });

  test("the Function constructor refuses it with a SyntaxError too", () => {
    const error = compileError(() => new Function(`return ${captures(65537)};`));
    expect(error instanceof SyntaxError).toBe(true);
    expect(error.message.includes(UPVALUE_LIMIT)).toBe(true);
  });
});
