/*---
description: With traditional loops enabled a for(init; test; update) head keeps its reading when a regular expression follows await, which the scan for the head's own semicolon takes for a division, so that the brackets in the regular expression pair up with those after the loop (ES2026 §14.7.4)
features: [compat-traditional-for-loop, async-await, regexp]
---*/

describe("a for head holding a regular expression after await", () => {
  test("a let initializer that awaits a regular expression holding an opening parenthesis and brace", async () => {
    let n = 0;
    for (let r = await /[({]/; r; r = null) n++;
    expect(n).toBe(1);
  });

  test("an initializer that assigns an awaited regular expression", async () => {
    let n = 0;
    let r;
    for (r = await /[({]/; r; r = null) n++;
    expect(n).toBe(1);
  });

  test("a test that awaits a regular expression", async () => {
    let n = 0;
    for (let i = 0; (await /[({]/) && i < 1; i++) n++;
    expect(n).toBe(1);
  });

  test("an update that awaits a regular expression", async () => {
    let source = "";
    for (let i = 0; i < 1; i++, source = (await /[({]/).source) {}
    expect(source).toBe("[({]");
  });

  test("a for-of loop over an awaited regular expression's source is no for(init; test; update) loop", async () => {
    const seen = [];
    for (const c of await /[({]/.source) seen.push(c);
    expect(seen).toEqual(["[", "(", "{", "]"]);
  });
});
