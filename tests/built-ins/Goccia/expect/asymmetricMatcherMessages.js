/*---
description: A failure message prints an asymmetric matcher inside a value as it prints one on its own
features: [Goccia]
---*/

// the message of the assertion f makes fail
const messageOf = (f) => {
  try {
    f();
  } catch (e) {
    return e.message;
  }
  throw new Error("the assertion passed");
};
const messageOfAsync = async (f) => {
  try {
    await f();
  } catch (e) {
    return e.message;
  }
  throw new Error("the assertion passed");
};

expect.extend({
  toBeDivisibleBy(received, divisor) {
    return { pass: typeof received === "number" && received % divisor === 0, message: () => "not divisible" };
  },
  toHoldAnything() {
    return { pass: true, message: () => "held" };
  },
});

class Box {
  constructor(v) {
    this.v = v;
  }
}

const nested = (depth, leaf) => Array.from({ length: depth }).reduce((inner) => ({ k: inner }), leaf);

describe("where the matcher sits", () => {
  test("inside an object", () => {
    expect(messageOf(() => expect({ n: "a" }).toEqual({ n: expect.any(Number) }))).toBe(
      "Expected { n: 'a' } to equal { n: Any<Number> }",
    );
  });

  test("inside an array", () => {
    expect(messageOf(() => expect(["a"]).toEqual([expect.any(Number)]))).toBe(
      "Expected [ 'a' ] to equal [ Any<Number> ]",
    );
  });

  test("inside a Set", () => {
    expect(messageOf(() => expect(new Set(["a"])).toEqual(new Set([expect.any(Number)])))).toBe(
      "Expected Set(1) { 'a' } to equal Set(1) { Any<Number> }",
    );
  });

  test("as a Map's key", () => {
    expect(messageOf(() => expect(new Map([["a", 1]])).toEqual(new Map([[expect.any(Number), 1]])))).toBe(
      "Expected Map(1) { 'a' => 1 } to equal Map(1) { Any<Number> => 1 }",
    );
  });

  test("as a Map's value", () => {
    expect(messageOf(() => expect(new Map([["k", "a"]])).toEqual(new Map([["k", expect.any(Number)]])))).toBe(
      "Expected Map(1) { 'k' => 'a' } to equal Map(1) { 'k' => Any<Number> }",
    );
  });

  test("inside a class instance", () => {
    expect(messageOf(() => expect(new Box("a")).toEqual(new Box(expect.any(Number))))).toBe(
      "Expected { v: 'a' } to equal { v: Any<Number> }",
    );
  });

  test("as an error's own property", () => {
    const withV = (v) => Object.assign(new Error("e"), { v });
    expect(messageOf(() => expect(withV("a")).toEqual(withV(expect.any(Number))))).toBe(
      "Expected Error: e { v: 'a' } to equal Error: e { v: Any<Number> }",
    );
  });

  test("as an error's cause", () => {
    expect(messageOf(() => expect(new Error("e", { cause: "a" })).toEqual(new Error("e", { cause: expect.any(Number) })))).toBe(
      "Expected Error: e { [cause]: 'a' } to equal Error: e { [cause]: Any<Number> }",
    );
  });

  test("four objects deep", () => {
    expect(messageOf(() => expect(nested(4, "a")).toEqual(nested(4, expect.any(Number))))).toBe(
      "Expected { k: { k: { k: { k: 'a' } } } } to equal { k: { k: { k: { k: Any<Number> } } } }",
    );
  });

  test("past the display's depth, as [Object], as every object there prints", () => {
    expect(messageOf(() => expect(nested(5, "a")).toEqual(nested(5, expect.any(Number))))).toBe(
      "Expected { k: { k: { k: { k: { k: 'a' } } } } } to equal { k: { k: { k: { k: { k: [Object] } } } } }",
    );
  });

  test("on the received side", () => {
    expect(messageOf(() => expect({ n: expect.any(Number) }).toEqual({ n: "a" }))).toBe(
      "Expected { n: Any<Number> } to equal { n: 'a' }",
    );
  });

  test("on both sides of two values that print alike, when the message prints them again in full", () => {
    // the received error has its name as an own property, which the first printing leaves to the heading
    class Inherited extends Error {}
    Inherited.prototype.name = "E";
    const own = Object.assign(new Error("m"), { name: "E" });
    expect(messageOf(() => expect({ e: own, n: expect.any(Number) }).toEqual({ e: new Inherited("m"), n: expect.any(Number) }))).toBe(
      "Expected { e: E: m { name: 'E' }, n: Any<Number> } to equal { e: E: m, n: Any<Number> }",
    );
  });
});

describe("each matcher prints as it does on its own", () => {
  const schema = {
    "~standard": { version: 1, vendor: "test", validate: (v) => (typeof v === "number" ? { value: v } : { issues: [{ message: "nan" }] }) },
  };
  const bench = { latency: { mean: 1 } };
  test.each([
    ["anything", () => expect.anything(), null, "Anything"],
    ["closeTo", () => expect.closeTo(1), 5, "NumberCloseTo 1 (2 digits)"],
    ["not.closeTo", () => expect.not.closeTo(1, 3), 1, "NumberNotCloseTo 1 (3 digits)"],
    ["stringContaining", () => expect.stringContaining("x"), "a", 'StringContaining "x"'],
    ["not.stringContaining", () => expect.not.stringContaining("x"), "x", 'StringNotContaining "x"'],
    ["stringMatching", () => expect.stringMatching(/x/), "a", "StringMatching /x/"],
    ["not.stringMatching", () => expect.not.stringMatching(/x/), "x", "StringNotMatching /x/"],
    ["arrayContaining", () => expect.arrayContaining([1]), [2], "ArrayContaining [1]"],
    ["not.arrayContaining", () => expect.not.arrayContaining([1]), [1], "ArrayNotContaining [1]"],
    ["objectContaining", () => expect.objectContaining({ k: 1 }), {}, 'ObjectContaining {"k": 1}'],
    ["not.objectContaining", () => expect.not.objectContaining({ k: 1 }), { k: 1 }, 'ObjectNotContaining {"k": 1}'],
    ["schemaMatching", () => expect.schemaMatching(schema), "a", "SchemaMatching"],
    ["not.schemaMatching", () => expect.not.schemaMatching(schema), 1, "SchemaNotMatching"],
    ["toBeOneOf", () => expect.toBeOneOf([1, 2]), 3, "toBeOneOf<[1, 2]>"],
    ["not.toBeOneOf", () => expect.not.toBeOneOf([1, 2]), 1, "not.toBeOneOf<[1, 2]>"],
    ["toSatisfy", () => expect.toSatisfy((v) => v === 1), 2, "ToSatisfy"],
    ["not.toSatisfy", () => expect.not.toSatisfy((v) => v === 1), 1, "NotToSatisfy"],
    ["toBeFasterThan", () => expect.toBeFasterThan(bench), { latency: { mean: 2 } }, "ToBeFasterThan"],
    ["not.toBeFasterThan", () => expect.not.toBeFasterThan(bench), { latency: { mean: 0 } }, "NotToBeFasterThan"],
    ["toBeSlowerThan", () => expect.toBeSlowerThan(bench), { latency: { mean: 0 } }, "ToBeSlowerThan"],
    ["not.toBeSlowerThan", () => expect.not.toBeSlowerThan(bench), { latency: { mean: 2 } }, "NotToBeSlowerThan"],
    ["an expect.extend matcher", () => expect.toBeDivisibleBy(2), 3, "toBeDivisibleBy<2>"],
    ["an expect.extend matcher's expect.not form", () => expect.not.toBeDivisibleBy(2), 4, "not.toBeDivisibleBy<2>"],
  ])("%s", (name, make, received, text) => {
    const alone = messageOf(() => expect(received).toEqual(make()));
    expect(alone.slice(alone.indexOf(" to equal ") + 10)).toBe(text);
    // the received side as the display prints it inside an array, from a message with no matcher in it
    const inArray = messageOf(() => expect([received]).toEqual(0));
    expect(messageOf(() => expect([received]).toEqual([make()]))).toBe(
      inArray.slice(0, inArray.length - " to equal 0".length) + ` to equal [ ${text} ]`,
    );
  });
});

describe("a matcher's sample", () => {
  test("an expect.extend matcher prints a matcher in its sample by name", () => {
    expect(messageOf(() => expect({ n: 1 }).toEqual({ n: expect.toBeDivisibleBy({ a: expect.any(String) }) }))).toBe(
      'Expected { n: 1 } to equal { n: toBeDivisibleBy<Object {\n  "a": Any<String>,\n}> }',
    );
  });

  test("an expect.extend matcher inside another's sample prints with its own sample", () => {
    expect(messageOf(() => expect({ n: 1 }).toEqual({ n: expect.toBeDivisibleBy([expect.toBeDivisibleBy(2)]) }))).toBe(
      "Expected { n: 1 } to equal { n: toBeDivisibleBy<Array [\n  toBeDivisibleBy<2>,\n]> }",
    );
  });

  test("an expect.extend matcher whose sample holds it prints it there as [Circular]", () => {
    const sample = {};
    const m = expect.toBeDivisibleBy(sample);
    sample.m = m;
    expect(messageOf(() => expect({ n: 1 }).toEqual({ n: m }))).toBe(
      'Expected { n: 1 } to equal { n: toBeDivisibleBy<Object {\n  "m": [Circular],\n}> }',
    );
  });

  test("on its own, an expect.extend matcher whose sample holds it prints it there as [Circular]", () => {
    const sample = [];
    const m = expect.toBeDivisibleBy(sample);
    sample.push(m);
    expect(m.toAsymmetricMatcher()).toBe("toBeDivisibleBy<Array [\n  [Circular],\n]>");
  });

  test("an expect.extend matcher whose sample holds it fails under toEqual beside its expect.not form", () => {
    const holding = (make) => {
      const sample = [];
      const m = make(sample);
      sample.push(m);
      return m;
    };
    const m = holding((s) => expect.toBeDivisibleBy(s));
    const notM = holding((s) => expect.not.toHoldAnything(s));
    expect(messageOf(() => expect(1).toEqual(m))).toBe(
      "Expected 1 to equal toBeDivisibleBy<Array [\n  [Circular],\n]>",
    );
    expect(messageOf(() => expect(1).toEqual(notM))).toBe(
      "Expected 1 to equal not.toHoldAnything<Array [\n  [Circular],\n]>",
    );
    expect(messageOf(() => expect({ a: 1, b: 1 }).toEqual({ a: m, b: notM }))).toBe(
      "Expected { a: 1, b: 1 } to equal { a: toBeDivisibleBy<Array [\n  [Circular],\n]>, " +
        "b: not.toHoldAnything<Array [\n  [Circular],\n]> }",
    );
  });

  test("two expect.extend matchers that hold each other print and end", () => {
    const a = {}, b = {};
    const ma = expect.toBeDivisibleBy(a), mb = expect.toBeDivisibleBy(b);
    a.next = mb;
    b.next = ma;
    expect(ma.toAsymmetricMatcher()).toBe(
      'toBeDivisibleBy<Object {\n  "next": toBeDivisibleBy<Object {\n  "next": [Circular],\n}>,\n}>',
    );
  });

  test("an expect.extend matcher printed twice in one value prints in full both times", () => {
    const m = expect.toBeDivisibleBy(2);
    expect(messageOf(() => expect({ a: 1, b: 1 }).toEqual({ a: m, b: m }))).toBe(
      "Expected { a: 1, b: 1 } to equal { a: toBeDivisibleBy<2>, b: toBeDivisibleBy<2> }",
    );
  });

  test("an expect.extend matcher's sample whose getter throws once is read again, as Vitest's stringify reads it", () => {
    let reads = 0;
    const sample = {
      get g() {
        reads++;
        if (reads === 1) throw new RangeError("first read");
        return 1;
      },
    };
    const m = expect.toBeDivisibleBy(sample);
    // Vitest 4.1.10 prints each argument again without toJSON when printing it throws, so the failure is reported:
    // 2 reads, then 1 in the next message (measured); the text prints the getter without calling it
    const text = 'Expected { n: 1 } to equal { n: toBeDivisibleBy<Object {\n  "g": [Getter],\n}> }';
    expect(messageOf(() => expect({ n: 1 }).toEqual({ n: m }))).toBe(text);
    expect(reads).toBe(2);
    expect(messageOf(() => expect({ n: 1 }).toEqual({ n: m }))).toBe(text);
    expect(reads).toBe(3);
  });

  test("a matcher whose sample holds it prints [Circular] there", () => {
    const sample = [];
    const m = expect.arrayContaining(sample);
    sample.push(m);
    expect(messageOf(() => expect({ n: 1 }).toEqual({ n: m }))).toBe(
      "Expected { n: 1 } to equal { n: ArrayContaining [[Circular]] }",
    );
  });
});

describe("every message that prints a value", () => {
  const matcher = () => ({ n: expect.any(Number) });

  test("toBeInstanceOf, which reads a matcher's sample once, as Vitest's message does", () => {
    let reads = 0;
    const sample = {
      get g() {
        reads++;
        return 1;
      },
    };
    expect(messageOf(() => expect(new Box(expect.toBeDivisibleBy(sample))).toBeInstanceOf(Error))).toBe(
      'Expected Box{ v: toBeDivisibleBy<Object {\n  "g": [Getter],\n}> } to be an instance of Error',
    );
    expect(reads).toBe(1);
  });

  test("not.toEqual", () => {
    expect(messageOf(() => expect({ n: 1 }).not.toEqual(matcher()))).toBe("Expected { n: 1 } not to equal { n: Any<Number> }");
  });

  test("toStrictEqual", () => {
    expect(messageOf(() => expect({ n: "a" }).toStrictEqual(matcher()))).toBe(
      "Expected { n: 'a' } to strictly equal { n: Any<Number> }",
    );
  });

  test("toMatchObject", () => {
    expect(messageOf(() => expect({ n: "a" }).toMatchObject(matcher()))).toBe("Expected { n: 'a' } to match object { n: Any<Number> }");
  });

  test("toHaveProperty", () => {
    expect(messageOf(() => expect({ p: { n: "a" } }).toHaveProperty("p", matcher()))).toBe(
      "Expected { p: { n: 'a' } } to have property p with value { n: Any<Number> } but received { n: 'a' }",
    );
  });

  test("toContainEqual", () => {
    expect(messageOf(() => expect([{ n: "a" }]).toContainEqual(matcher()))).toBe(
      "Expected [ { n: 'a' } ] to contain equal { n: Any<Number> }",
    );
  });

  test("toBe", () => {
    expect(messageOf(() => expect({ n: 1 }).toBe(matcher()))).toBe("Expected { n: 1 } to be { n: Any<Number> }");
  });

  test("toHaveReturnedWith", () => {
    const fn = mock(() => ({ n: "a" }));
    fn();
    expect(messageOf(() => expect(fn).toHaveReturnedWith(matcher()))).toBe("Expected mock to have returned with { n: Any<Number> }");
  });

  test("not.toThrow, of a thrown value that holds a matcher", () => {
    expect(messageOf(() => expect(() => { throw matcher(); }).not.toThrow())).toBe(
      "Expected the function not to throw an exception but it threw: { n: Any<Number> }",
    );
  });

  test("toThrow, of an expected value that holds a matcher", () => {
    expect(messageOf(() => expect(() => { throw new Error("a"); }).toThrow({ message: expect.any(Number) }))).toBe(
      "Expected the function to throw { message: Any<Number> } but it threw: Error: a",
    );
  });

  test("resolves", async () => {
    expect(await messageOfAsync(() => expect(Promise.resolve({ n: "a" })).resolves.toEqual(matcher()))).toBe(
      "Expected { n: 'a' } to equal { n: Any<Number> }",
    );
  });

  test("rejects, of a promise that resolved", async () => {
    expect(await messageOfAsync(() => expect(Promise.resolve(matcher())).rejects.toEqual(1))).toBe(
      "Expected Promise to reject but it resolved with: { n: Any<Number> }",
    );
  });

  test("resolves, of a promise that rejected", async () => {
    expect(await messageOfAsync(() => expect(Promise.reject(matcher())).resolves.toEqual(1))).toBe(
      "Expected Promise to resolve but it rejected with: { n: Any<Number> }",
    );
  });
});

describe("what a script cannot change", () => {
  test("an object that only looks like a matcher prints as an object", () => {
    const lookalike = {
      asymmetricMatch: () => false,
      toAsymmetricMatcher: () => "Lookalike",
      $$typeof: Symbol.for("jest.asymmetricMatcher"),
    };
    expect(messageOf(() => expect({ n: 1 }).toEqual({ n: lookalike }))).toBe(
      "Expected { n: 1 } to equal { n: { asymmetricMatch: [Function asymmetricMatch], toAsymmetricMatcher: [Function toAsymmetricMatcher], $$typeof: Symbol(jest.asymmetricMatcher) } }",
    );
  });

  test("a matcher's own toString and toAsymmetricMatcher do not change how it prints", () => {
    const m = expect.any(Number);
    m.toString = () => "Replaced";
    m.toAsymmetricMatcher = () => "Replaced";
    expect(messageOf(() => expect({ n: "a" }).toEqual({ n: m }))).toBe("Expected { n: 'a' } to equal { n: Any<Number> }");
  });
});
