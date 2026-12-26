/*---
description: >
  The body of a loop or `with` statement that warning mode skips, when it is
  not a block, ends where its statement's parse ends it: an `if` after its
  `else` branch, a `do` after its `while (...)`, a loop or `with` after its
  body, a `try` after its last block, a labelled statement after the
  statement it labels, an expression statement at a line break it cannot go
  on across, as after an arrow function's block body. Inside it, a `/` after
  the `}` of a block begins a regular expression, and an `async` arrow's
  `await` is an operator (#3584).
features: [parser-warnings, unsupported-features]
---*/

const hasGoccia = typeof Goccia !== "undefined";

describe.runIf(hasGoccia)("a skipped body that is not a block", () => {
  test("an if statement with an else branch", () => {
    let a = 0;
    let after = 0;
    for (let i = 0; i < 2; i++) if (a) a++; else a--;
    after++;
    for (let i = 0; i < 2; i++) if (a) { a++; } else if (a) a--; else { a = 9; }
    after++;
    for (const k in { p: 1 }) if (a) a++; else a--;
    after++;
    with ({ b: 1 }) if (a) a++; else a--;
    after++;
    expect(a).toBe(0);
    expect(after).toBe(4);
  });

  test("a try statement", () => {
    let after = 0;
    for (let i = 0; i < 2; i++) try { after = 5; } finally { after = 6; }
    after++;
    for (let i = 0; i < 2; i++) try {} catch { after = 5; }
    after++;
    for (let i = 0; i < 2; i++) try {} catch (e) {} finally {}
    after++;
    expect(after).toBe(3);
  });

  test("a nested loop, a while, a do and a switch", () => {
    let ran = 0;
    let after = 0;
    for (let i = 0; i < 2; i++) for (const x of [1]) { ran++; }
    after++;
    for (let i = 0; i < 2; i++) for (let j = 0; j < 2; j++) for (const x of [1]) ran++;
    after++;
    for (let i = 0; i < 2; i++) while (ran < 3) { ran++; }
    after++;
    for (let i = 0; i < 2; i++) do ran++; while (ran < 3);
    after++;
    for (let i = 0; i < 2; i++) switch (ran) { case 0: ran++; }
    after++;
    expect(ran).toBe(0);
    expect(after).toBe(5);
  });

  test("a labelled statement", () => {
    let a = 0;
    let after = 0;
    for (let i = 0; i < 2; i++) outer: inner: if (a) a++; else a--;
    after++;
    for (let i = 0; i < 2; i++) outer: for (const x of [1]) { a++; }
    after++;
    expect(a).toBe(0);
    expect(after).toBe(2);
  });

  test("a body on the line after its head", () => {
    let a = 0;
    let after = 0;
    for (let i = 0; i < 2; i++)
      a++;
    after++;
    for (const k in { p: 1 })
      a++;
    after++;
    with ({ b: 1 })
      a++;
    after++;
    for (let i = 0; i < 2; i++)
      if (a)
        a++;
      else
        a--;
    after++;
    for (let i = 0; i < 2; i++)
      outer:
        for (const x of [1])
          a++;
    after++;
    expect(a).toBe(0);
    expect(after).toBe(5);
  });

  test("an arrow function's block body and an async arrow's at the statement's level", () => {
    let a = 0;
    let after = 0;
    for (let i = 0; i < 2; i++) a = () => {}
    [1].forEach(() => after++);
    for (let i = 0; i < 2; i++) a = 1
      ? () => {}
      : null;
    after++;
    for (let i = 0; i < 2; i++) a = async (s) => { await /{/; };
    after++;
    expect(a).toBe(0);
    expect(after).toBe(3);
  });

  test("an expression statement that ends at its line break", () => {
    let a = 0;
    let after = 0;
    for (let i = 0; i < 2; i++) a++
    after++;
    for (let i = 0; i < 2; i++) if (a) a++
    after++;
    for (let i = 0; i < 2; i++) a = [1]
      .length; after++;
    expect(a).toBe(0);
    expect(after).toBe(3);
  });

  test("an await after an async arrow in a group of the body", () => {
    let a = 0;
    let after = 0;
    for (let i = 0; i < 2; i++) a = (async () => { await /{/; });
    after++;
    for (let i = 0; i < 2; i++) a = [async () => { await /{/; }];
    after++;
    for (let i = 0; i < 2; i++) a = `${async () => { await /{/; }}`;
    after++;
    for (let i = 0; i < 2; i++) if ((async () => { await /{/; })()) a++;
    after++;
    for (let i = 0; i < 2; i++) while ((async () => { await /{/; })()) a++;
    after++;
    var v = [async () => { await /{/; }];
    after++;
    expect(a).toBe(0);
    expect(after).toBe(6);
  });

  test("a regular expression after a block in a function in the body", () => {
    let a = 0;
    let after = 0;
    for (let i = 0; i < 2; i++) a = () => { if (a) {} /[/]/.test("x"); };
    after++;
    for (let i = 0; i < 2; i++) a = function () { { } /[}]{1}/.test("x"); };
    after++;
    for (const k in { p: 1 }) a = [() => { while (a) {} /a\/b/g.test("x"); }];
    after++;
    expect(a).toBe(0);
    expect(after).toBe(3);
  });

  test("a template in the body and a skipped var declaration", () => {
    let a = 0;
    let after = 0;
    for (const k in { p: 1 }) a = `t${(() => { function g(p) { return p; } /}{/.test("x"); return 1; })()}`;
    after++;
    var w = (() => { if (a) /a\/b/g.test("x"); else a = 1 / 2; return 1; })() / 2;
    after++;
    var v = `${(() => { { } /[}]/.test("x"); return 1; })()}`, u = 4 / 2;
    after++;
    expect(a).toBe(0);
    expect(after).toBe(3);
  });

  test("a class expression in an optional call in the body", () => {
    let a = 0;
    let after = 0;
    const f = undefined;
    for (let i = 0; i < 2; i++) a = f?.(class {} / 2);
    after++;
    for (let i = 0; i < 2; i++) a = f?.[function () {} / 2];
    after++;
    expect(a).toBe(0);
    expect(after).toBe(2);
  });

  test("a division after an operand in the body", () => {
    let a = 8;
    for (let i = 0; i < 2; i++) a = (a) / 2 / 1;
    const after = a / 2;
    expect(after).toBe(4);
  });
});
