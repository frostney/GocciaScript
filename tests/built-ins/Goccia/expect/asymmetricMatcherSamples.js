/*---
description: A failure message prints what stringContaining, stringMatching, arrayContaining, objectContaining and toBeOneOf were given, within the limits a plain value has there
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
// what follows " to equal " in the message of expect(received).toEqual(expected)
const expectedText = (received, expected) => {
  const m = messageOf(() => expect(received).toEqual(expected));
  return m.slice(m.indexOf(" to equal ") + " to equal ".length);
};

expect.extend({
  wraps() {
    return { pass: false, message: () => "never" };
  },
});

// each matcher, a value it fails for and the text it prints, as Vitest 4.1.10 prints it after "to deeply equal",
// except toBeOneOf: Vitest breaks its sample over lines (toBeOneOf<Array [ ... ]>), the library keeps one line
const CASES = [
  ["stringContaining", () => expect.stringContaining("x"), "a", 'StringContaining "x"'],
  ["not.stringContaining", () => expect.not.stringContaining("x"), "ax", 'StringNotContaining "x"'],
  ["stringMatching", () => expect.stringMatching(/x/i), "a", "StringMatching /x/i"],
  ["not.stringMatching", () => expect.not.stringMatching("x"), "x", "StringNotMatching /x/"],
  ["arrayContaining", () => expect.arrayContaining([1]), [2], "ArrayContaining [1]"],
  ["not.arrayContaining", () => expect.not.arrayContaining([2]), [2], "ArrayNotContaining [2]"],
  ["objectContaining", () => expect.objectContaining({ k: 1 }), {}, 'ObjectContaining {"k": 1}'],
  ["not.objectContaining", () => expect.not.objectContaining({ z: 1 }), { z: 1 }, 'ObjectNotContaining {"z": 1}'],
  ["toBeOneOf", () => expect.toBeOneOf([1, 2]), 3, "toBeOneOf<[1, 2]>"],
  ["not.toBeOneOf", () => expect.not.toBeOneOf([3]), 3, "not.toBeOneOf<[3]>"],
];

// (at the top of the message and inside an array: asymmetricMatcherMessages.js, "each matcher prints as it does on
// its own")
describe("each matcher prints its sample after its name", () => {
  test.each(CASES)("%s inside an object", (name, make, received, text) => {
    expect(expectedText({ s: received }, { s: make() })).toBe(`{ s: ${text} }`);
  });

  test.each(CASES)("%s inside a Set", (name, make, received, text) => {
    expect(expectedText(new Set([received]), new Set([make()]))).toBe(`Set(1) { ${text} }`);
  });

  test.each(CASES)("%s inside a Map", (name, make, received, text) => {
    expect(expectedText(new Map([[1, received]]), new Map([[1, make()]]))).toBe(`Map(1) { 1 => ${text} }`);
  });
});

describe("toString and toAsymmetricMatcher", () => {
  test.each([
    ["stringContaining", () => expect.stringContaining("x"), "StringContaining"],
    ["not.stringContaining", () => expect.not.stringContaining("x"), "StringNotContaining"],
    ["stringMatching", () => expect.stringMatching("x"), "StringMatching"],
    ["not.stringMatching", () => expect.not.stringMatching("x"), "StringNotMatching"],
    ["arrayContaining", () => expect.arrayContaining([1]), "ArrayContaining"],
    ["not.arrayContaining", () => expect.not.arrayContaining([1]), "ArrayNotContaining"],
    ["objectContaining", () => expect.objectContaining({ k: 1 }), "ObjectContaining"],
    ["not.objectContaining", () => expect.not.objectContaining({ k: 1 }), "ObjectNotContaining"],
  ])("%s keeps its name for both", (name, make, text) => {
    // Vitest's toString is the name; these four have no toAsymmetricMatcher in Vitest, so it keeps the name too
    expect(String(make())).toBe(text);
    expect(make().toAsymmetricMatcher()).toBe(text);
  });

  test("toBeOneOf's are Vitest's, which adds it as it adds an expect.extend matcher", () => {
    expect(String(expect.toBeOneOf([1, 2]))).toBe("toBeOneOf");
    expect(expect.toBeOneOf([1, 2]).toAsymmetricMatcher()).toBe("toBeOneOf<Array [\n  1,\n  2,\n]>");
  });

  test("expect.not.toBeOneOf's are Vitest's", () => {
    expect(String(expect.not.toBeOneOf([3]))).toBe("not.toBeOneOf");
    expect(expect.not.toBeOneOf([3]).toAsymmetricMatcher()).toBe("not.toBeOneOf<Array [\n  3,\n]>");
  });

  test("a snapshot names toBeOneOf ToBeOneOf, as before, where Vitest's prints toAsymmetricMatcher's text", () => {
    expect({ a: expect.toBeOneOf([1, 2]), b: expect.not.toBeOneOf([3]) }).toMatchInlineSnapshot(`
{
  "a": ToBeOneOf,
  "b": NotToBeOneOf,
}
`);
  });
});

describe("a sample's contents", () => {
  test.each([
    ["a typed array", new Uint8Array([1, 2]), "[1, 2]"],
    ["an ArrayBuffer", new Uint8Array([1, 2]).buffer, "[1, 2]"],
    ["a BigInt64Array", new BigInt64Array([1n]), '{"0": 1n}'],
  ])("%s prints without its name, as in Vitest", (_name, value, text) => {
    expect(expectedText(1, expect.arrayContaining([value]))).toBe(`ArrayContaining [${text}]`);
  });

  test("an expect.not matcher in another's sample prints with its own sample", () => {
    expect(expectedText([], expect.arrayContaining([expect.not.stringContaining("x"), expect.not.toBeOneOf([1])]))).toBe(
      'ArrayContaining [StringNotContaining "x", not.toBeOneOf<[1]>]',
    );
    expect(expectedText({ a: [1] }, expect.not.objectContaining({ a: expect.not.arrayContaining([2]) }))).toBe(
      'ObjectNotContaining {"a": ArrayNotContaining [2]}',
    );
  });

  test("a matcher in another's sample prints with its own sample", () => {
    const m = expect.arrayContaining([expect.objectContaining({ a: expect.stringContaining("x") })]);
    expect(expectedText([{ a: "y" }], m)).toBe('ArrayContaining [ObjectContaining {"a": StringContaining "x"}]');
  });

  test("an objectContaining whose sample holds it prints [Circular] there", () => {
    const sample = { a: 1 };
    const m = expect.objectContaining(sample);
    sample.m = m;
    expect(expectedText({ b: 1 }, m)).toBe('ObjectContaining {"a": 1, "m": [Circular]}');
  });

  // Vitest cuts this message to ObjectContaining{…}; a snapshot of the matcher prints the same nesting there
  test("a sample that holds itself prints once more inside itself, then [Circular]", () => {
    const sample = { a: 1 };
    sample.self = sample;
    expect(expectedText({}, expect.objectContaining(sample))).toBe(
      'ObjectContaining {"a": 1, "self": {"a": 1, "self": [Circular]}}'
    );
  });

  test("a long sample prints every item, as a plain array does", () => {
    const items = Array.from({ length: 120 }, (_, i) => i + 1);
    expect(expectedText([0], expect.arrayContaining(items))).toBe(`ArrayContaining [${items.join(", ")}]`);
  });

  test("a long string prints whole", () => {
    expect(expectedText("a", expect.stringContaining("y".repeat(200)))).toBe(`StringContaining "${"y".repeat(200)}"`);
  });
});

describe("the depth a sample prints to", () => {
  const deep = () => ({ a: { b: { c: { d: { e: { f: 1 } } } } } });

  test("a plain value stops at the fifth level", () => {
    expect(expectedText({}, deep())).toBe("{ a: { b: { c: { d: { e: [Object] } } } } }");
  });

  test("an objectContaining's sample stops where a plain value in its place would", () => {
    expect(expectedText({}, expect.objectContaining(deep()))).toBe(
      'ObjectContaining {"a": {"b": {"c": {"d": {"e": [Object]}}}}}',
    );
  });

  test("a sample one level down stops one level sooner, as a plain value there would", () => {
    expect(expectedText({ s: 1 }, { s: deep() })).toBe("{ s: { a: { b: { c: { d: [Object] } } } } }");
    expect(expectedText({ s: 1 }, { s: expect.objectContaining(deep()) })).toBe(
      '{ s: ObjectContaining {"a": {"b": {"c": {"d": [Object]}}}} }',
    );
  });

  test("an arrayContaining's sample stops where a plain array in its place would", () => {
    const nested = [[[[[[1]]]]]];
    expect(expectedText([0], nested)).toBe("[ [ [ [ [ [Array] ] ] ] ] ]");
    expect(expectedText([0], expect.arrayContaining(nested))).toBe("ArrayContaining [[[[[[Array]]]]]]");
  });

  test("an expect.extend matcher prints its arguments as the items of a list in its place", () => {
    expect(expectedText(1, expect.wraps(deep()))).toBe(
      'wraps<Object {\n  "a": Object {\n    "b": Object {\n      "c": Object {\n        "d": [Object],\n      },\n    },\n  },\n}>',
    );
  });

  // Vitest's reads of each layer print its sample afresh, so they grow tenfold a layer from here: 30 ms for 8 layers,
  // and 14 did not finish in 5 minutes (measured); the matcher makes the same reads, so the text is checked to 8
  test("expect.extend matchers nested in their own samples stop growing, as nested arrays do", () => {
    const texts = [];
    let m = { a: 1 };
    for (const layers of [1, 2, 3, 4, 5, 6, 7, 8]) {
      m = expect.wraps([m, m]);
      if (layers === 4 || layers === 6 || layers === 8) texts.push(messageOf(() => expect(1).toEqual(m)));
    }
    expect(texts[1]).toBe(texts[0]);
    expect(texts[2]).toBe(texts[0]);
    expect(texts[0].length).toBeLessThan(200);
  });

  // the reads themselves grow as Vitest's do, which pins their growth without timing anything
  test("expect.extend matchers nested in their own samples read a getter in the innermost sample as often as Vitest", () => {
    let reads = 0;
    let m = {
      get a() {
        reads++;
        return 1;
      },
    };
    const counts = [];
    for (const layers of [1, 2, 3, 4, 5, 6, 7, 8]) {
      m = expect.wraps([m, m]);
      if (layers >= 6) {
        reads = 0;
        messageOf(() => expect(1).toEqual(m));
        counts.push(reads);
      }
    }
    // (Vitest 4.1.10, measured)
    expect(counts).toEqual([64, 128, 2048]);
  });

  // a matcher nested in another's sample past the depth a plain value stops at prints its name in brackets, as
  // pretty-format prints an ArrayContaining there
  const nest = (layers, make, inner) => {
    let m = inner;
    for (const i of Array.from({ length: layers })) m = make(m);
    return m;
  };

  test("arrayContaining matchers nested in one another stop at that depth", () => {
    const text = (layers) => expectedText(1, nest(layers, (m) => expect.arrayContaining([m]), 1));
    expect(text(12)).toBe("ArrayContaining [ArrayContaining [ArrayContaining [ArrayContaining [ArrayContaining [[ArrayContaining]]]]]]");
    expect(text(20)).toBe(text(12));
  });

  test("toBeOneOf matchers nested in one another stop at that depth", () => {
    const text = (layers) => expectedText(1, nest(layers, (m) => expect.toBeOneOf([m]), 2));
    expect(text(12)).toBe("toBeOneOf<[toBeOneOf<[toBeOneOf<[toBeOneOf<[toBeOneOf<[[toBeOneOf]]>]>]>]>]>");
    expect(text(20)).toBe(text(12));
  });

  test("an expect.extend matcher nested in its own arguments stops at that depth", () => {
    const text = (layers) => expectedText(1, nest(layers, (m) => expect.wraps(m), 1));
    expect(text(12)).toBe("wraps<wraps<wraps<wraps<wraps<[wraps]>>>>>");
    expect(text(20)).toBe(text(12));
  });
});

// A sample prints without calling its getters (ADR 0331); the matcher reads it as often as Vitest 4.1.10's message
// does, and each count below is Vitest's, measured (ADR 0334)
describe("reading a sample", () => {
  test("a getter that runs a failing assertion of its own leaves the message whole", () => {
    // the getter's assertion makes an AssertionError, which starts a new message while this one is being read
    let reads = 0;
    const inner = {
      get g() {
        reads++;
        try {
          expect(1).toBe(2);
        } catch {}
        return 1;
      },
    };
    const m = expect.objectContaining({ inner });
    expect(messageOf(() => expect([m, m]).toEqual(5))).toBe(
      'Expected [ ObjectContaining {"inner": {"g": [Getter]}}, ObjectContaining {"inner": {"g": [Getter]}} ] to equal 5',
    );
    expect(reads).toBe(2);
  });

  // an arrayContaining sample whose second item is a getter: a failing comparison stops at the first item, so only
  // the message's reads read the second
  const withGetter = (get) => {
    const sample = [1];
    Object.defineProperty(sample, 1, { enumerable: true, get });
    return sample;
  };

  test("a getter in a sample runs once while the message is built", () => {
    let reads = 0;
    const m = expect.arrayContaining(withGetter(() => {
      reads++;
      return 7;
    }));
    expect(messageOf(() => expect({ s: [2] }).toEqual({ s: m }))).toBe(
      "Expected { s: [ 2 ] } to equal { s: ArrayContaining [1, [Getter]] }",
    );
    expect(reads).toBe(1);
  });

  test("a getter in a sample does not run while the assertion passes", () => {
    let reads = 0;
    const m = expect.arrayContaining(withGetter(() => {
      reads++;
      return 7;
    }));
    expect({ s: [2] }).not.toEqual({ s: m });
    expect(reads).toBe(0);
  });

  test("a getter that throws while the message is built ends the assertion with a PrettyFormatPluginError", () => {
    let reads = 0;
    const m = expect.arrayContaining(withGetter(() => {
      reads++;
      throw new RangeError("unreadable");
    }));
    let error;
    try {
      expect({ s: [2] }).toEqual({ s: m });
    } catch (e) {
      error = e;
    }
    // Vitest prints the matcher a second time without toJSON when the first printing throws
    expect([error.name, error.message]).toEqual(["PrettyFormatPluginError", "unreadable"]);
    expect(reads).toBe(2);
  });

  test("a getter in a sample runs twice when the message prints both sides a second time", () => {
    // two errors that print alike make the message print each side again in full; the matcher is on both sides
    class Named extends Error {}
    Named.prototype.name = "Named";
    const own = new Error("m");
    own.name = "Named";
    let reads = 0;
    const m = expect.arrayContaining(withGetter(() => {
      reads++;
      return 7;
    }));
    expect(messageOf(() => expect({ e: own, m }).toEqual({ e: new Named("m"), m }))).toBe(
      "Expected { e: Named: m { name: 'Named' }, m: ArrayContaining [1, [Getter]] } to equal " +
        "{ e: Named: m, m: ArrayContaining [1, [Getter]] }",
    );
    expect(reads).toBe(2);
  });

  // a matcher whose sample's getter counts its runs in reads.n
  const counted = (reads) =>
    expect.arrayContaining(withGetter(() => {
      reads.n++;
      return 7;
    }));

  test("a getter in a sample runs twice when the matcher is in two places, at two depths, of one side", () => {
    const reads = { n: 0 };
    const m = counted(reads);
    expect(messageOf(() => expect({ a: 1 }).toEqual({ a: m, b: { c: m } }))).toBe(
      "Expected { a: 1 } to equal { a: ArrayContaining [1, [Getter]], b: { c: ArrayContaining [1, [Getter]] } }",
    );
    expect(reads.n).toBe(2);
  });

  test("a getter in a sample runs twice when the matcher is on both sides of the message", () => {
    const reads = { n: 0 };
    const m = counted(reads);
    expect(messageOf(() => expect([m]).toEqual(m))).toBe(
      "Expected [ ArrayContaining [1, [Getter]] ] to equal ArrayContaining [1, [Getter]]",
    );
    expect(reads.n).toBe(2);
  });

  test("a getter in a sample runs twice in a toMatchObject message that holds the matcher twice", () => {
    const reads = { n: 0 };
    const m = counted(reads);
    expect(messageOf(() => expect({ a: [2], b: [3] }).toMatchObject({ a: m, b: m }))).toBe(
      "Expected { a: [ 2 ], b: [ 3 ] } to match object { a: ArrayContaining [1, [Getter]], b: ArrayContaining [1, [Getter]] }",
    );
    expect(reads.n).toBe(2);
  });

  test("a getter runs twice when its matcher is in another matcher's sample twice", () => {
    let reads = 0;
    const inner = expect.objectContaining({
      get k() {
        reads++;
        return 1;
      },
    });
    expect(expectedText(0, expect.arrayContaining([inner, inner]))).toBe(
      'ArrayContaining [ObjectContaining {"k": [Getter]}, ObjectContaining {"k": [Getter]}]',
    );
    expect(reads).toBe(2);
  });

  test("a getter that runs a failing assertion of its own runs twice when its matcher is in two places", () => {
    // the getter's assertion starts a message of its own; the one being printed goes on with what it printed
    let reads = 0;
    const m = expect.objectContaining({
      get k() {
        reads++;
        try {
          expect(1).toBe(2);
        } catch {}
        return 1;
      },
    });
    expect(messageOf(() => expect([m, 5]).toEqual([m, 6]))).toBe(
      'Expected [ ObjectContaining {"k": [Getter]}, 5 ] to equal [ ObjectContaining {"k": [Getter]}, 6 ]',
    );
    expect(reads).toBe(2);
  });

  test("a sample's getter runs again in the next message", () => {
    let reads = 0;
    const m = expect.arrayContaining(withGetter(() => {
      reads++;
      return reads;
    }));
    expect(messageOf(() => expect([2]).toEqual(m))).toBe("Expected [ 2 ] to equal ArrayContaining [1, [Getter]]");
    expect(reads).toBe(1);
    expect(messageOf(() => expect([2]).toEqual(m))).toBe("Expected [ 2 ] to equal ArrayContaining [1, [Getter]]");
    expect(reads).toBe(2);
  });

  test("a trap that throws while the message is built ends the assertion, and the next message prints the sample afresh", () => {
    const sample = [1];
    const m = expect.arrayContaining(sample);
    // Vitest's message reads the value and calls its getPrototypeOf trap, whose error fails the assertion
    const unprintable = new Proxy({}, {
      ownKeys() {
        throw new Error("keys");
      },
      getPrototypeOf() {
        throw new Error("prototype");
      },
    });
    expect(messageOf(() => expect({ a: m, b: unprintable }).toBe(1))).toBe("prototype");
    sample[0] = 2;
    expect(messageOf(() => expect(0).toEqual(m))).toBe("Expected 0 to equal ArrayContaining [2]");
  });
});

describe("a stringMatching sample", () => {
  test("prints the pattern it was made with when a script replaces RegExp.prototype's source and flags", () => {
    const m = expect.stringMatching(/ab+/i);
    const proto = RegExp.prototype;
    const saved = {
      source: Object.getOwnPropertyDescriptor(proto, "source"),
      flags: Object.getOwnPropertyDescriptor(proto, "flags"),
    };
    try {
      Object.defineProperty(proto, "source", { configurable: true, get: () => "FORGED" });
      Object.defineProperty(proto, "flags", { configurable: true, get: () => "z" });
      expect(/ab+/i.source).toBe("FORGED");
      expect(messageOf(() => expect("x").toEqual(m))).toBe("Expected x to equal StringMatching /ab+/i");
    } finally {
      Object.defineProperty(proto, "source", saved.source);
      Object.defineProperty(proto, "flags", saved.flags);
    }
  });
});

describe("a matcher printed as data, not in a message", () => {
  // toContain on a string looks for the text of the value it is given, and a test.each title prints its arguments:
  // a matcher there prints by its name, as a snapshot prints it, without reading its sample. Apart from the text,
  // toContain makes the reads Vitest's message makes, a pass included

  test("toContain on a string looks for a matcher's name", () => {
    expect("xStringContainingy").toContain(expect.stringContaining("q"));
    expect("xToBeOneOfy").toContain(expect.toBeOneOf([1]));
    expect(messageOf(() => expect("abc").toContain(expect.arrayContaining([1])))).toBe(
      "Expected abc to contain ArrayContaining [1]",
    );
  });

  test("toContain on a string reads the sample twice while it passes, as Vitest's message does", () => {
    let reads = 0;
    const sample = [1];
    Object.defineProperty(sample, 1, {
      enumerable: true,
      get() {
        reads++;
        return 7;
      },
    });
    expect("abc").not.toContain(expect.arrayContaining(sample));
    expect(reads).toBe(2);
  });
});

describe("other messages that print a matcher", () => {
  test("toThrow with a matcher", () => {
    expect(
      messageOf(() =>
        expect(() => {
          throw new Error("a");
        }).toThrow(expect.stringContaining("x")),
      ),
    ).toBe('Expected the function to throw StringContaining "x" but it threw: Error: a');
  });

  test("toMatchObject", () => {
    expect(messageOf(() => expect({ s: "a" }).toMatchObject({ s: expect.stringContaining("x") }))).toBe(
      'Expected { s: \'a\' } to match object { s: StringContaining "x" }',
    );
  });

  test("toStrictEqual", () => {
    expect(messageOf(() => expect({ s: "a" }).toStrictEqual({ s: expect.stringMatching(/x/) }))).toBe(
      "Expected { s: 'a' } to strictly equal { s: StringMatching /x/ }",
    );
  });
});
