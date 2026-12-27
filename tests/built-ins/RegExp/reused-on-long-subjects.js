/*---
description: A regular expression used on many long subjects finds the match in each of them
features: [RegExp]
---*/

// On a subject this long, the matcher keeps the steps that failed in a table
// that stays with the expression from one subject to the next. A step that
// failed on an earlier subject must not count as failed on a later one, however
// many matches lie between them. FPC before 3.3.1+22 compiled the table's
// lookup wrongly for x86_64, and the later match was missed.
test("a match is found after the same expression failed on other long subjects", () => {
  const rest = "X".repeat(2_000_000);
  const failing = "bbbbb" + rest;
  const matching = "cbaa" + rest;
  const missed = [];

  for (const between of Array.from({ length: 130 }, (_, index) => index)) {
    // The added alternative gives each round an expression of its own.
    const pattern = new RegExp("(?:a?b?)*c|d" + between, "y");
    pattern.exec(failing);
    pattern.lastIndex = 0;
    Array.from({ length: between }, () => pattern.exec(rest));
    const match = pattern.exec(matching);
    if (match === null || match[0] !== "c") missed.push(between);
  }

  expect(missed).toEqual([]);
});
