// Vitest's toContainEqual compares each element through equals with no testers, so without iterableEquality
describe("toContainEqual compares without iterableEquality", () => {
  const text = (extra) => Object.assign(new String("a"), extra);
  // what it yields comes from its prototype, so two of them hold the same own keys
  const iterable = (xs) => Object.create({ *[Symbol.iterator]() { yield* xs; } });

  test("a String object compares by its value, not its own keys", () => {
    expect([text({ x: 1 })]).toContainEqual(text({ x: 2 }));
    expect([text({ x: 1 })]).not.toContainEqual(new String("b"));
  });

  test("what an iterable yields is not compared", () => {
    expect([iterable([1])]).toContainEqual(iterable([2]));
  });

  // Goccia's own rule: Vitest takes any two Sets, or any two Maps, as equal here
  test("a Set's members and a Map's entries are still compared", () => {
    expect([new Set([1])]).toContainEqual(new Set([1]));
    expect([new Set([1])]).not.toContainEqual(new Set([2]));
    expect([new Map([[1, 1]])]).not.toContainEqual(new Map([[1, 2]]));
  });
});
