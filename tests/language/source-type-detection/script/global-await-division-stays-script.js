/*---
description: >
  Top-level await division statements in a detected entry with no local await
  binding (only globalThis.await) fall back from the Module pass to Script
  when the token after await fails to lex under the regular-expression goal or
  cannot parse as a Module (ADR 0140).
features: [async-await, compat-var]
---*/

var globalAwaitScriptVar = "global";
const topLevelThis = this;

globalThis.await = 10;

await /= 2;
const afterDivAssign = globalThis.await;
globalThis.await = 10;

let chainedSideEffect = 0;
await / (chainedSideEffect = 5) / 2;

let statementDivSideEffect = 0;
await / (statementDivSideEffect = 2);

let ifSideEffect = 0;
if (true) await / (ifSideEffect = 1);

const exprQuotient = ((v) => v)(await / 2);

let newlineSideEffect = 0;
await
/ (newlineSideEffect = 4);

let x = 2;
let invalidFlagCalls = 0;
const zz = {
  valueOf() {
    invalidFlagCalls += 1;
    return 5;
  },
};
await /x/zz;

describe("top-level globalThis.await division statements in a detected entry", () => {
  test("applies division assignment to globalThis.await", () => {
    expect(afterDivAssign).toBe(5);
  });

  test("evaluates chained division after globalThis.await", () => {
    expect(chainedSideEffect).toBe(5);
  });

  test("evaluates statement-leading division on globalThis.await", () => {
    expect(statementDivSideEffect).toBe(2);
  });

  test("evaluates division on globalThis.await in an if consequent", () => {
    expect(ifSideEffect).toBe(1);
  });

  test("evaluates division on globalThis.await in expression position", () => {
    expect(exprQuotient).toBe(5);
  });

  test("evaluates division on globalThis.await across a line break", () => {
    expect(newlineSideEffect).toBe(4);
  });

  test("evaluates await /x/zz with non-flag identifier as two divisions", () => {
    expect(invalidFlagCalls).toBe(1);
  });

  test("keeps the entry a Script so top-level var stays on globalThis", () => {
    expect(globalThis.globalAwaitScriptVar).toBe("global");
  });

  test("keeps the entry a Script so top-level this is globalThis", () => {
    expect(topLevelThis).toBe(globalThis);
  });
});
