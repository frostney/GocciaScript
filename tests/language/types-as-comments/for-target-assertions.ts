/*---
description: An as or satisfies assertion on a for-of target is erased, and the loop assigns to the target under it
features: [types-as-comments, for-of]
---*/

describe("an assertion on a for-of target", () => {
  test("as on a variable", () => {
    const seen: number[] = [];
    let item;
    for (item as any of [1, 2]) seen.push(item);

    expect(seen).toEqual([1, 2]);
    expect(item).toBe(2);
  });

  test("as on a member", () => {
    const box = { value: 0 };
    const seen: number[] = [];
    for (box.value as number of [3, 4]) seen.push(box.value);

    expect(seen).toEqual([3, 4]);
    expect(box.value).toBe(4);
  });

  test("as on a computed member", () => {
    const box = { value: 0 };
    const key = "value";
    for (box[key] as number of [5, 6]);

    expect(box.value).toBe(6);
  });

  test("satisfies on a member", () => {
    const box = { value: 0 };
    for (box.value satisfies number of [7, 8]);

    expect(box.value).toBe(8);
  });

  test("two assertions in a row", () => {
    let item;
    for (item as unknown as number of [9]);
    expect(item).toBe(9);

    for (item as unknown satisfies unknown of [10]);
    expect(item).toBe(10);
  });

  test("a type with type arguments and a union", () => {
    let item;
    for (item as Array<number> | undefined of [[11]]);

    expect(item).toEqual([11]);
  });

  test("as on a destructuring target", () => {
    let first;
    let named;
    for ([first] as [number] of [[12]]);
    for ({ named } as { named: number } of [{ named: 13 }]);

    expect(first).toBe(12);
    expect(named).toBe(13);
  });

  test("the iterable is an expression of its own", () => {
    const seen: number[] = [];
    let item;
    for (item as any of [1, 2].map((n) => n * 2)) seen.push(item);

    expect(seen).toEqual([2, 4]);
  });

  test("an iterable named of", () => {
    const of = [14];
    let item;
    for (item as any of of);

    expect(item).toBe(14);
  });

  test("for await", async () => {
    const seen: number[] = [];
    let item;
    for await (item as any of [Promise.resolve(15), 16]) seen.push(item);

    expect(seen).toEqual([15, 16]);
  });

  test("a target in parentheses keeps working", () => {
    let item;
    for ((item as any) of [17]);

    expect(item).toBe(17);
  });
});
