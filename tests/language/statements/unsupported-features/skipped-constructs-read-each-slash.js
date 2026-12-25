/*---
description: >
  Every construct that warning mode skips is stepped over with the goal each
  token needs: a `/` after an operand divides, and one where an operand starts
  begins a regular expression, in a template's substitution and around
  comments too. The code after the skipped part runs. A statement body and a
  `var` declaration are read by their own skip, as before; their tests guard
  that.
features: [parser-warnings, unsupported-features]
---*/

const hasGoccia = typeof Goccia !== "undefined";

describe.runIf(hasGoccia)("each construct that warning mode skips reads a slash with the goal it needs", () => {
  test("a function declaration", () => {
    let x = 1;
    function f(s) {
      const a = 4 / 2;
      let b = 8;
      b /= 2;
      const re = /[/{]/;
      const t = `${a / 2}}{${{ a }.a / 2}`;
      // a } and a /
      /* } / */
      x = 2;
    }
    const after = 2 / 2;
    expect(x).toBe(1);
    expect(after).toBe(1);
  });

  test("a function expression", () => {
    let x = 1;
    const f = function (s) {
      const a = 4 / 2;
      let b = 8;
      b /= 2;
      const re = /[/{]/;
      const t = `${a / 2}}{${{ a }.a / 2}`;
      // a } and a /
      /* } / */
      x = 2;
    };
    const after = 4 / 2;
    expect(f).toBe(undefined);
    expect(x).toBe(1);
    expect(after).toBe(2);
  });

  test("a named function expression", () => {
    let x = 1;
    const f = function g(s) {
      const a = 4 / 2;
      let b = 8;
      b /= 2;
      const re = /[/{]/;
      const t = `${a / 2}}{${{ a }.a / 2}`;
      // a } and a /
      /* } / */
      x = 2;
    };
    const after = 6 / 2;
    expect(f).toBe(undefined);
    expect(x).toBe(1);
    expect(after).toBe(3);
  });

  test("an async function declaration", () => {
    let x = 1;
    async function f() {
      const a = 4 / 2;
      let b = 8;
      b /= 2;
      const re = /[/{]/;
      const t = `${a / 2}}{${{ a }.a / 2}`;
      // a } and a /
      /* } / */
      await /}/;
      x = 2;
    }
    const after = 8 / 2;
    expect(x).toBe(1);
    expect(after).toBe(4);
  });

  test("an async function expression", () => {
    let x = 1;
    const f = async function () {
      const a = 4 / 2;
      let b = 8;
      b /= 2;
      const re = /[/{]/;
      const t = `${a / 2}}{${{ a }.a / 2}`;
      // a } and a /
      /* } / */
      await /}/;
      x = 2;
    };
    const after = 10 / 2;
    expect(f).toBe(undefined);
    expect(x).toBe(1);
    expect(after).toBe(5);
  });

  test("a generator declaration", () => {
    let x = 1;
    function* g() {
      const a = 4 / 2;
      let b = 8;
      b /= 2;
      const re = /[/{]/;
      const t = `${a / 2}}{${{ a }.a / 2}`;
      // a } and a /
      /* } / */
      yield /}/;
      x = 2;
    }
    const after = 12 / 2;
    expect(x).toBe(1);
    expect(after).toBe(6);
  });

  test("a generator expression", () => {
    let x = 1;
    const g = function* () {
      const a = 4 / 2;
      let b = 8;
      b /= 2;
      const re = /[/{]/;
      const t = `${a / 2}}{${{ a }.a / 2}`;
      // a } and a /
      /* } / */
      yield /}/;
      x = 2;
    };
    const after = 14 / 2;
    expect(g).toBe(undefined);
    expect(x).toBe(1);
    expect(after).toBe(7);
  });

  test("a function expression inside a method", () => {
    let x = 1;
    const o = { m() { return function () {
      const a = 4 / 2;
      let b = 8;
      b /= 2;
      const re = /[/{]/;
      const t = `${a / 2}}{${{ a }.a / 2}`;
      // a } and a /
      /* } / */
      x = 2;
    }; } };
    const after = 16 / 2;
    expect(o.m()).toBe(undefined);
    expect(x).toBe(1);
    expect(after).toBe(8);
  });

  test("the body of a for(;;) loop", () => {
    let x = 1;
    for (let i = 0; i < 4 / 2; i++) {
      const a = 4 / 2;
      let b = 8;
      b /= 2;
      const re = /[/{]/;
      const t = `${a / 2}}{${{ a }.a / 2}`;
      // a } and a /
      /* } / */
      x = 2;
    }
    const after = 18 / 2;
    expect(x).toBe(1);
    expect(after).toBe(9);
  });

  test("the body of a for-in loop", () => {
    let x = 1;
    for (const k in { a: 1 }) {
      const a = 4 / 2;
      let b = 8;
      b /= 2;
      const re = /[/{]/;
      const t = `${a / 2}}{${{ a }.a / 2}`;
      // a } and a /
      /* } / */
      x = 2;
    }
    const after = 20 / 2;
    expect(x).toBe(1);
    expect(after).toBe(10);
  });

  test("the body of a with statement", () => {
    let x = 1;
    with ({ y: 4 }) {
      const a = 4 / 2;
      let b = 8;
      b /= 2;
      const re = /[/{]/;
      const t = `${a / 2}}{${{ a }.a / 2}`;
      // a } and a /
      /* } / */
      x = 2;
    }
    const after = 22 / 2;
    expect(x).toBe(1);
    expect(after).toBe(11);
  });

  test("a for(;;) loop's statement body, read by its own skip as before", () => {
    let x = 1;
    for (let i = 0; i < 2; i++) x = 4 / 2 + /[/{]/.source.length + `${1 / 1}}`.length; // } /
    const after = 24 / 2;
    expect(x).toBe(1);
    expect(after).toBe(12);
  });

  test("a for(;;) loop's statement body with a division-assignment, read by its own skip as before", () => {
    let x = 1;
    for (let i = 0; i < 2; i++) x /= 2;
    const after = 26 / 2;
    expect(x).toBe(1);
    expect(after).toBe(13);
  });

  test("a with statement's statement body, read by its own skip as before", () => {
    let x = 1;
    with ({ y: 4 }) x = y / 2 + /[/{]/.source.length; /* } */
    const after = 28 / 2;
    expect(x).toBe(1);
    expect(after).toBe(14);
  });

  test("a var declaration, read by its own skip as before", () => {
    let x = 1;
    var v = 4 / 2, w = /[/{]/, z = `${1 / 1}}`; // } /
    const after = 30 / 2;
    expect(x).toBe(1);
    expect(after).toBe(15);
  });
});
