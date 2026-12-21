/*---
description: Valid typed destructuring binding patterns with trailing commas and final rest elements
features: [destructuring, trailing-commas, type-annotations]
---*/

describe("typed destructuring binding patterns with trailing commas and rest elements", () => {
  test("typed array binding pattern with trailing comma", () => {
    const [a, b,]: number[] = [1, 2];
    expect(a).toBe(1);
    expect(b).toBe(2);
  });

  test("typed object binding pattern with trailing comma", () => {
    const { a, b, }: { a: number; b: number } = { a: 1, b: 2 };
    expect(a).toBe(1);
    expect(b).toBe(2);
  });

  test("typed array binding pattern with rest element", () => {
    const [, ...r]: number[] = [1, 2, 3];
    expect(r).toEqual([2, 3]);
  });

  test("typed object binding pattern with rest property", () => {
    const { ...r }: { a: number; b: number } = { a: 1, b: 2 };
    expect(r).toEqual({ a: 1, b: 2 });
  });

  test("typed arrow parameter with rest element", () => {
    const tail = <T>([, ...r]: T[]): T[] => r;
    expect(tail([1, 2, 3])).toEqual([2, 3]);
  });
});
