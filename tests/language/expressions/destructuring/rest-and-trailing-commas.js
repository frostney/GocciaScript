/*---
description: Valid trailing commas, elisions, and final rest elements in destructuring binding patterns
features: [destructuring, trailing-commas]
---*/

describe("destructuring binding patterns with trailing commas and rest elements", () => {
  test("trailing comma after ordinary array binding elements", () => {
    const [a, b,] = [1, 2, 3];
    expect(a).toBe(1);
    expect(b).toBe(2);
  });

  test("trailing comma after ordinary object binding properties", () => {
    const { a, b, } = { a: 1, b: 2, c: 3 };
    expect(a).toBe(1);
    expect(b).toBe(2);
  });

  test("elision between array binding elements", () => {
    const [a, , b] = [1, 2, 3];
    expect(a).toBe(1);
    expect(b).toBe(3);
  });

  test("elision before array rest element", () => {
    const [, ...r] = [1, 2, 3];
    expect(r).toEqual([2, 3]);
  });

  test("array rest element as the only element", () => {
    const [...r] = [1, 2];
    expect(r).toEqual([1, 2]);
  });

  test("object rest property as the only property", () => {
    const { ...r } = { a: 1, b: 2 };
    expect(r).toEqual({ a: 1, b: 2 });
  });

  test("array rest element after ordinary element", () => {
    const [a, ...r] = [1, 2, 3];
    expect(a).toBe(1);
    expect(r).toEqual([2, 3]);
  });

  test("object rest property after ordinary property", () => {
    const { a, ...r } = { a: 1, b: 2, c: 3 };
    expect(a).toBe(1);
    expect(r).toEqual({ b: 2, c: 3 });
  });

  test("nested array rest pattern without trailing comma", () => {
    const [[a, ...r]] = [[1, 2, 3]];
    expect(a).toBe(1);
    expect(r).toEqual([2, 3]);
  });

  test("nested object rest pattern without trailing comma", () => {
    const [{ b, ...o }] = [{ b: 4, c: 5 }];
    expect(b).toBe(4);
    expect(o).toEqual({ c: 5 });
  });

  test("nested array rest inside array rest element", () => {
    const [...[a, ...r]] = [1, 2, 3];
    expect(a).toBe(1);
    expect(r).toEqual([2, 3]);
  });

  test("arrow parameter with trailing comma after ordinary elements", () => {
    const pick = ([a, b,]) => ({ a, b });
    expect(pick([1, 2])).toEqual({ a: 1, b: 2 });
  });

  test("arrow parameter with elision before rest element", () => {
    const tail = ([, ...r]) => r;
    expect(tail([3, 4, 5])).toEqual([4, 5]);
  });

  test("arrow parameter with rest element and default binds the argument", () => {
    const take = ([...r] = [9]) => r;
    expect(take([1, 2])).toEqual([1, 2]);
  });

  test("arrow parameter with rest element and default binds the default when no argument is passed", () => {
    const take = ([...r] = [9]) => r;
    expect(take()).toEqual([9]);
  });

  test("for-of binding pattern with rest element", () => {
    const collected = [];
    for (const [, ...r] of [[1, 2, 3], [4, 5]]) {
      collected.push(r);
    }
    expect(collected).toEqual([[2, 3], [5]]);
  });

  test("catch binding pattern with rest element", () => {
    let caught;
    try {
      throw [1, 2, 3];
    } catch ([, ...r]) {
      caught = r;
    }
    expect(caught).toEqual([2, 3]);
  });
});
