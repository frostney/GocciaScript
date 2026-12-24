describe("expect.arrayContaining", () => {
  test("matches a subset in any order with nested matchers", () => {
    expect(["extra", 42, { active: true }]).toEqual(
      expect.arrayContaining([expect.any(Number), { active: true }]),
    );
    expect([1]).toEqual(expect.arrayContaining([]));
    expect("not an array").toEqual(expect.arrayContaining([]));
    expect([1]).toEqual(expect.arrayContaining([1, 1]));
    expect([]).toEqual(expect.arrayContaining([,]));
  });

  test("supports expect.not.arrayContaining", () => {
    expect([1, 2]).toEqual(expect.not.arrayContaining([3]));
    expect([1, 2]).not.toEqual(expect.not.arrayContaining([2]));
  });

  test("compares the sample's element first, so each member of its Set needs a partner in the received one", () => {
    expect([new Set([{ n: 1 }, { n: 1 }])]).not.toEqual(expect.arrayContaining([new Set([{ n: 1 }, { n: 2 }])]));
    expect([new Set([{ n: 1 }, { n: 2 }])]).toEqual(expect.arrayContaining([new Set([{ n: 1 }, { n: 2 }])]));
  });

  test("rejects a non-array sample when matched", () => {
    expect(() => expect([]).toEqual(expect.arrayContaining({}))).toThrow(
      "You must provide an array to ArrayContaining",
    );
  });
});

describe("expect.arrayContaining compares symbol keys as toEqual does", () => {
  const s = Symbol("s");

  test("a member's symbol key counts", () => {
    expect([{ [s]: 1 }]).toEqual(expect.arrayContaining([{ [s]: 1 }]));
    expect([{ [s]: 1 }]).not.toEqual(expect.arrayContaining([{ [s]: 2 }]));
    expect([{ [s]: 1 }]).not.toEqual(expect.arrayContaining([{}]));
  });
});

describe("expect.arrayContaining skips the received array's holes, as Vitest does", () => {
  test("a hole holds no undefined element", () => {
    expect([, 1]).not.toEqual(expect.arrayContaining([undefined]));
  });

  test("a hole matches nothing under expect.not.arrayContaining", () => {
    expect([,]).toEqual(expect.not.arrayContaining([expect.objectContaining({})]));
  });
});

describe("a direct asymmetricMatch call compares without iterableEquality, as Vitest's does", () => {
  test("what an iterable yields is not compared", () => {
    const iterable = (xs) => Object.create({ *[Symbol.iterator]() { yield* xs; } });
    expect(expect.arrayContaining([iterable([2])]).asymmetricMatch([iterable([1])])).toBe(true);
    expect(expect.arrayContaining([iterable([2])]).asymmetricMatch([2])).toBe(false);
  });
});
