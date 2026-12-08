/*---
description: >
  A detected entry that declares await and then divides it by something shaped
  like a regular expression: the Module pass can lex the regular expression, so
  the file reaches Script through the declared identifier (ADR 0140), and the
  statement is two divisions.
features: [async-await]
---*/

let await = 20;
let x = 2;
let gConversions = 0;
const g = {
  valueOf() {
    gConversions += 1;
    return 5;
  },
};
await /x/g;
const conversionsAfterSameLine = gConversions;
await
/x/g;
const conversionsAfterLineBreak = gConversions;
const callArgQuotient = ((v) => v)(await / 2);

describe("a declared top-level await before a regular-expression-shaped division in a detected entry", () => {
  test("evaluates the statement await /x/g as two divisions", () => {
    expect(conversionsAfterSameLine).toBe(1);
  });

  test("evaluates /x/g on the line after await as two divisions", () => {
    expect(conversionsAfterLineBreak).toBe(2);
  });

  test("evaluates await / 2 in expression position at top level", () => {
    expect(callArgQuotient).toBe(10);
  });
});
