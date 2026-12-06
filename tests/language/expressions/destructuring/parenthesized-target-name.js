/*---
description: Parenthesized destructuring targets do not infer names for anonymous function or class defaults
features: [destructuring, Function.name]
---*/

describe("parenthesized destructuring targets leave anonymous defaults unnamed", () => {
  test("array destructuring target with arrow default", () => {
    let x;
    [(x) = () => {}] = [];

    expect(x.name).toBe("");
  });

  test("doubly parenthesized array destructuring target", () => {
    let r;
    [((r)) = () => {}] = [];

    expect(r.name).toBe("");
  });

  test("object property destructuring target", () => {
    let z;
    ({ p: (z) = () => {} } = {});

    expect(z.name).toBe("");
  });

  test("computed object property destructuring target", () => {
    let z;
    const key = "p";
    ({ [key]: (z) = () => {} } = {});

    expect(z.name).toBe("");
  });

  test("nested array destructuring target", () => {
    let x;
    [[(x) = () => {}]] = [[]];

    expect(x.name).toBe("");
  });

  test("nested object destructuring target inside array", () => {
    let x;
    [{ p: (x) = () => {} }] = [{}];

    expect(x.name).toBe("");
  });

  test("for-of array destructuring head target", () => {
    let l;
    for ([(l) = () => {}] of [[]]) {}

    expect(l.name).toBe("");
  });

  test("for-of object destructuring head target", () => {
    let l;
    for ({ p: (l) = () => {} } of [{}]) {}

    expect(l.name).toBe("");
  });

  test("for-await-of destructuring head target", async () => {
    let l;
    for await ([(l) = () => {}] of [[]]) {}

    expect(l.name).toBe("");
  });

  test("async arrow default on parenthesized target", () => {
    let x;
    [(x) = async () => {}] = [];

    expect(x.name).toBe("");
  });

  test("anonymous class expression default on parenthesized target", () => {
    let c;
    [(c) = class {}] = [];

    expect(c.name).toBe("");
  });

  test("parenthesized anonymous arrow default on parenthesized target", () => {
    let x;
    [(x) = (() => {})] = [];

    expect(x.name).toBe("");
  });
});

describe("neighbouring function-name inference forms remain unchanged", () => {
  test("named class expression default keeps its own name on parenthesized target", () => {
    let c;
    [(c) = class Named {}] = [];

    expect(c.name).toBe("Named");
  });

  test("unparenthesized array destructuring target still infers name", () => {
    let y;
    [y = () => {}] = [];

    expect(y.name).toBe("y");
  });

  test("unparenthesized object destructuring target still infers name", () => {
    let y;
    ({ p: y = () => {} } = {});

    expect(y.name).toBe("y");
  });

  test("shorthand object destructuring target still infers name", () => {
    let y;
    ({ y = () => {} } = {});

    expect(y.name).toBe("y");
  });

  test("destructuring binding pattern still infers name", () => {
    const [x = () => {}] = [];

    expect(x.name).toBe("x");
  });

  test("object property key still infers name", () => {
    const obj = { x: () => {} };

    expect(obj.x.name).toBe("x");
  });

  test("member destructuring target never infers name", () => {
    const obj = {};
    [obj.x = () => {}] = [];

    expect(obj.x.name).toBe("");
  });

  test("plain parenthesized assignment leaves arrow unnamed", () => {
    let w;
    (w) = () => {};

    expect(w.name).toBe("");
  });

  test("parenthesized nullish coalescing assignment leaves arrow unnamed", () => {
    let w;
    (w) ??= () => {};

    expect(w.name).toBe("");
  });

  test("parenthesized logical OR assignment leaves arrow unnamed", () => {
    let w = false;
    (w) ||= () => {};

    expect(w.name).toBe("");
  });

  test("parenthesized logical AND assignment leaves arrow unnamed", () => {
    let w = true;
    (w) &&= () => {};

    expect(w.name).toBe("");
  });
});
