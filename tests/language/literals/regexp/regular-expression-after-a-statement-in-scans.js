/*---
description: A scan ahead of the parse reads a `/` as the parse does, a regular expression after a token that ends a statement and a division after one that ends an operand
features: [regexp, arrow-function, default-parameters, template, destructuring, async-functions, generators, class]
---*/

const Q = "})],{(\"'x,y`";

describe("a regular expression after a statement's end, inside a scan", () => {
  test("after the ) of an if head, in a parameter default", () => {
    const f = (a = () => {
      let n = 0;
      if (1) /[}]/.test(Q) && n++;
      if (1) !/[)]/.test(Q) || n++;
      return n;
    }) => a;
    expect(f()()).toBe(2);
  });

  test("after the ) of a for-of head and after its of, in a parameter default", () => {
    const f = (a = () => {
      let n = 0;
      for (const x of [1]) /[}]/.test(Q) && n++;
      for (const x of /[}]/.source) n++;
      for (const x of [/[)]/]) n += x.test(Q) ? 1 : 0;
      return n;
    }) => a;
    expect(f()()).toBe(5);
  });

  test("after a block, an else block, a try statement and a switch", () => {
    const f = (a = () => {
      let n = 0;
      {} /[}]/.test(Q) && n++;
      if (1) {} /[)]/.test(Q) && n++;
      if (0) {} else {} /[\]]/.test(Q) && n++;
      try {} finally {} /[{]/.test(Q) && n++;
      try { n += 0; } catch {} /[(]/.test(Q) && n++;
      switch (1) {} /[,]/.test(Q) && n++;
      switch (1) { case 1: /["]/.test(Q) && n++; }
      return n;
    }) => a;
    expect(f()()).toBe(7);
  });

  test("after a class declaration's body", () => {
    const f = (a = () => {
      let n = 0;
      class K {} /[}]/.test(Q) && n++;
      class L extends Object { m() { return 1; } } !/[)]/.test(Q) || n++;
      return n;
    }) => a;
    expect(f()()).toBe(2);
  });

  test("after a generator method's yield and an async arrow's await", async () => {
    const f = (a = () => {
      const o = { *g() { yield /[)]/; } };
      class G { static *g() { yield /[}]/.source; } }
      return [o.g().next().value.test(Q), G.g().next().value];
    }) => a;
    expect(f()()).toEqual([true, "[}]"]);

    const h = (a = async () => {
      let n = 0;
      n += await /[}]/.test(Q) ? 1 : 0;
      if (await 1) /[)]/.test(Q) && n++;
      return n;
    }) => a;
    expect(await h()()).toBe(2);
  });

  test("with a regular expression holding a bracket, a comma or a quote", () => {
    const f = (a = () => {
      const r = [];
      if (1) r.push(/,/.test(Q));
      if (1) r.push(/"/.test(Q));
      if (1) r.push(/'/.test(Q));
      if (1) r.push(/`/.test(Q));
      if (1) r.push(/\)/.test(Q));
      if (1) r.push(/\}/.test(Q));
      if (1) r.push(/[}),"']/.test(Q));
      return r;
    }) => a;
    expect(f()()).toEqual([true, true, true, true, true, true, true]);
  });

  test("in a template substitution, a conditional's branch, a pattern's default and a for head", () => {
    const t = (a = `${(() => { let n = 0; if (1) /[}]/.test(Q) && n++; return n; })()}`) => a;
    expect(t()).toBe("1");

    const c = 1;
    const v = c ? (p) => { let n = 0; {} /[}]/.test(Q) && n++; return n; } : 0;
    expect(v()).toBe(1);

    const [g = () => { let n = 0; class K {} /[)]/.test(Q) && n++; return n; }] = [];
    expect(g()).toBe(1);

    const { h = () => { let n = 0; if (1) /[\]]/.test(Q) && n++; return n; } } = {};
    expect(h()).toBe(1);

    const r = [];
    for (const k of [() => { let n = 0; try {} finally {} /[{]/.test(Q) && n++; return n; }]) r.push(k());
    expect(r).toEqual([1]);
  });
});

describe("a division after the end of an operand, inside a scan", () => {
  test("after the body of a class expression", () => {
    const f = (a = () => {
      let n = 0;
      n = n + class { static valueOf() { return 8; } } / 8;
      return n;
    }) => a;
    expect(f()()).toBe(1);
  });

  test("after an object literal following each binary operator", () => {
    const f = (a = () => [
      1 + { valueOf() { return 8; } } / 8,
      1 - { valueOf() { return 8; } } / 8,
      1 * { valueOf() { return 8; } } / 8,
      1 % { valueOf() { return 8; } } / 8,
      1 ** { valueOf() { return 8; } } / 8,
      1 < { valueOf() { return 8; } } / 8,
      1 > { valueOf() { return 8; } } / 8,
      1 <= { valueOf() { return 8; } } / 8,
      1 >= { valueOf() { return 8; } } / 8,
      1 === { valueOf() { return 8; } } / 8,
      1 !== { valueOf() { return 8; } } / 8,
      1 & { valueOf() { return 8; } } / 8,
      1 | { valueOf() { return 8; } } / 8,
      1 ^ { valueOf() { return 8; } } / 8,
      1 << { valueOf() { return 8; } } / 8,
      1 >> { valueOf() { return 8; } } / 8,
      1 >>> { valueOf() { return 8; } } / 8,
      0 && { valueOf() { return 8; } } / 8,
      0 || { valueOf() { return 8; } } / 8,
      null ?? { valueOf() { return 8; } } / 8,
      (0, { valueOf() { return 8; } } / 8),
      1 ? { valueOf() { return 8; } } / 8 : 0,
      0 ? 0 : { valueOf() { return 8; } } / 8,
    ]) => a;
    expect(f()()).toEqual([2, 0, 1, 0.125, 0.125, false, false, true, true, true, false, 1, 1, 0, 2, 0, 0, 0, 1, 1, 1, 1, 1]);
  });

  test("after an object literal following each unary operator and an assignment", () => {
    const f = (a = () => {
      const o = { valueOf() { return 8; } } / 8;
      return [o, -{ valueOf() { return 8; } } / 8, +{ valueOf() { return 8; } } / 8,
        ~{ valueOf() { return 8; } } / 8, !{ valueOf() { return 8; } } / 8,
        void { valueOf() { return 8; } } / 8, typeof { valueOf() { return 8; } } / 8];
    }) => a;
    expect(f()()).toEqual([1, -1, 1, -9 / 8, 0, NaN, NaN]);
  });

  test("after an object literal following await, yield and of as operators", async () => {
    const f = (a = async () => await { valueOf() { return 8; } } / 8) => a;
    expect(await f()()).toBe(1);

    const g = (a = () => ({ *g() { yield { valueOf() { return 8; } } / 8; } })) => a;
    expect(g()().g().next().value).toBe(1);

    const h = (a = () => {
      const r = [];
      for (const x of { valueOf() { return 8; } } / 8 > 0 ? [7] : [1]) r.push(x);
      return r;
    }) => a;
    expect(h()()).toEqual([7]);
  });

  test("after a call, an index, a member and a template", () => {
    const f = (a = () => [(4) / 2, [4][0] / 2, { v: 4 }.v / 2, `ab`.length / 2, `${4}`.length / 1]) => a;
    expect(f()()).toEqual([2, 2, 2, 1, 1]);
  });
});
