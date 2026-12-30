/*---
description: >
  The head of a loop that warning mode skips reads `await` and `yield` by
  the kind of the place it stands in, as before: outside an async function
  or a generator they are names, so a `/` after one divides, even after an
  `async` or a `*` in the head. The code after the loop runs.
features: [parser-warnings, unsupported-features]
---*/

const hasGoccia = typeof Goccia !== "undefined";

describe.runIf(hasGoccia)("a skipped loop head reads await and yield as names", () => {
  test("await after async, and yield after a *, in a while head", () => {
    let async = () => 0, await = 4, n = 0;
    while (async(), await / 2 > 9) { n++; }
    let yield = 4;
    while (n * 2, yield / 2 > 9) { n++; }
    while (`${async(), await / 2}` === "x") { n++; }
    const after = 18 / 9;
    expect(n).toBe(0);
    expect(after).toBe(2);
  });
});
