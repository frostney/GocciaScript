/*---
description: An object whose asymmetricMatch is a function is an asymmetric matcher in every comparison, as in Vitest 4.1.10
features: [asymmetric-matchers]
---*/

// a matcher of the script's own, which logs each call: the value it is given, the testers' names and its this
const calls = [];
const matcher = (accept) => {
  const m = {
    asymmetricMatch(other, testers) {
      calls.push({ other, testers: Array.isArray(testers) ? testers.map((t) => t.name) : testers, self: this === m });
      return accept(other);
    },
  };
  return m;
};
const fails = (fn) => {
  try {
    fn();
  } catch (e) {
    return String(e.message);
  }
  return null;
};

describe("the four rows of the issue", () => {
  const f = () => {};
  test("expected side of toEqual", () => {
    expect(5).toEqual({ asymmetricMatch: (v) => v === 5 });
  });
  test("received side of toEqual", () => {
    expect({ asymmetricMatch: (v) => v === 5 }).toEqual(5);
  });
  test("nested in a toMatchObject shape", () => {
    expect({ a: 5 }).toMatchObject({ a: { asymmetricMatch: (v) => v === 5 } });
  });
  test("a matcher that refuses the value", () => {
    expect({ asymmetricMatch: () => false }).not.toMatchObject(f);
  });
  test("a matcher that accepts a function compared by toMatchObject", () => {
    expect({ asymmetricMatch: (v) => v === f }).toMatchObject(f);
  });
});

describe("each comparison calls the method with the value and its testers", () => {
  test("toEqual and the call matchers pass iterableEquality", () => {
    calls.length = 0;
    expect(5).toEqual(matcher((v) => v === 5));
    const spy = mock();
    spy(5);
    expect(spy).toHaveBeenCalledWith(matcher((v) => v === 5));
    expect(calls).toEqual([
      { other: 5, testers: ["iterableEquality"], self: true },
      { other: 5, testers: ["iterableEquality"], self: true },
    ]);
  });

  test("toMatchObject passes iterableEquality and subsetEquality, and its message's walk calls it again", () => {
    calls.length = 0;
    expect({ a: 5 }).toMatchObject({ a: matcher((v) => v === 5) });
    expect(calls.length).toBe(2);
    expect([calls[0].other, calls[0].testers[0], calls[0].self]).toEqual([5, "iterableEquality", true]);
  });

  test("toMatchObject calls a matcher at the top with the whole received value and both its testers", () => {
    calls.length = 0;
    expect({ a: 5 }).toMatchObject(matcher(() => true));
    expect([calls[0].other, calls[0].testers]).toEqual([{ a: 5 }, ["iterableEquality", "subsetEquality"]]);
  });

  test("toContainEqual, toHaveProperty and toHaveReturnedWith pass no tester", () => {
    calls.length = 0;
    expect([5]).toContainEqual(matcher((v) => v === 5));
    expect({ a: 5 }).toHaveProperty("a", matcher((v) => v === 5));
    const f = mock(() => 5);
    f();
    expect(f).toHaveReturnedWith(matcher((v) => v === 5));
    expect(calls.map((c) => c.testers)).toEqual([[], [], []]);
  });

  test("toThrow calls it with the thrown value alone", () => {
    calls.length = 0;
    expect(() => {
      throw 5;
    }).toThrow(matcher((v) => v === 5));
    expect(calls).toEqual([{ other: 5, testers: undefined, self: true }]);
  });

  test("toThrow does not call it with a falsy thrown value, which never matches", () => {
    calls.length = 0;
    expect(() => {
      throw 0;
    }).not.toThrow(matcher(() => true));
    expect(calls.length).toBe(0);
  });

  test("an expect.extend matcher's equals passes the testers it is given", () => {
    calls.length = 0;
    expect.extend({
      toEqualWithIterables(actual, expected) {
        return { pass: this.equals(actual, expected, [this.utils.iterableEquality]), message: () => "unequal" };
      },
    });
    expect(5).toEqualWithIterables(matcher((v) => v === 5));
    expect(calls[0].testers).toEqual(["iterableEquality"]);
  });

  test("toBe fails and still asks the matcher once for deep equality", () => {
    calls.length = 0;
    const message = fails(() => expect(5).toBe(matcher(() => true)));
    expect([message !== null, calls.length, calls.length > 0 ? calls[0].other : "not called"]).toEqual([true, 1, 5]);
  });

  test("toStrictEqual passes iterableEquality first", () => {
    calls.length = 0;
    expect(5).toStrictEqual(matcher((v) => v === 5));
    expect(calls[0].testers[0]).toBe("iterableEquality");
  });

  test("a snapshot's property shape passes iterableEquality first, and a refusal is the shape's mismatch", () => {
    calls.length = 0;
    const message = fails(() => expect({ id: 5 }).toMatchInlineSnapshot({ id: matcher((v) => v === 6) }, "ignored"));
    expect([message, calls[0].other, calls[0].testers[0]]).toEqual(["Snapshot properties mismatched", 5, "iterableEquality"]);
  });
});

describe("what counts as such a matcher", () => {
  test("a method inherited from a class", () => {
    class Five {
      asymmetricMatch(v) {
        return v === 5;
      }
    }
    expect(5).toEqual(new Five());
    expect([5]).toStrictEqual([new Five()]);
    expect(new Set([5])).toEqual(new Set([new Five()]));
  });

  test("a property that is not a function is compared as a value", () => {
    expect({ asymmetricMatch: 1 }).toEqual({ asymmetricMatch: 1 });
    expect(5).not.toEqual({ asymmetricMatch: 1 });
  });

  test("an async function is no matcher to toEqual, whose check reads the function's tag", () => {
    expect(5).not.toEqual({ asymmetricMatch: async () => true });
  });

  test("a method that throws fails the assertion with its error", () => {
    expect(fails(() => expect(5).toEqual({
      asymmetricMatch() {
        throw new Error("matcher threw");
      },
    }))).toBe("matcher threw");
  });

  test("a truthy answer passes and a falsy one fails", () => {
    expect(5).toEqual({ asymmetricMatch: () => "yes" });
    expect(5).not.toEqual({ asymmetricMatch: () => 0 });
  });

  test("an answer of undefined compares the two as objects", () => {
    const m = { asymmetricMatch: () => undefined };
    expect(5).not.toEqual(m);
    expect(m).toEqual(m);
  });

  test("two such matchers compare as objects", () => {
    const f = () => false;
    expect({ asymmetricMatch: f }).toEqual({ asymmetricMatch: f });
    expect({ asymmetricMatch: () => true }).not.toEqual({ asymmetricMatch: () => true });
  });

  test("one beside a matcher of the library's compares as an object", () => {
    expect({ asymmetricMatch: () => true }).not.toEqual(expect.anything());
  });

  test("one without keys of its own differs from a matcher of the library's, except as toMatchObject's shape", () => {
    class Five {
      asymmetricMatch(v) {
        return v === 5;
      }
    }
    expect(new Five()).not.toEqual(expect.any(Number));
    expect({ v: new Five() }).not.toEqual({ v: expect.objectContaining({ zzz: 1 }) });
    expect({ v: expect.stringContaining("q") }).not.toEqual({ v: new Five() });
    expect({ v: new Five() }).not.toMatchObject({ v: expect.any(Number) });
    expect({ v: expect.any(Number) }).toMatchObject({ v: new Five() });
    const spy = mock();
    spy(new Five());
    expect(spy).not.toHaveBeenCalledWith(expect.stringContaining("q"));
  });

  test("received null meets the matcher", () => {
    expect(null).toEqual({ asymmetricMatch: (v) => v === null });
  });

  test("inside objectContaining's sample", () => {
    expect({ a: 5, b: 1 }).toEqual(expect.objectContaining({ a: { asymmetricMatch: (v) => v === 5 } }));
  });
});

describe("a failure prints the matcher as the object it is and calls none of its code", () => {
  test("toString and toAsymmetricMatcher are not called", () => {
    let called = 0;
    const m = {
      asymmetricMatch: () => false,
      toString() {
        called++;
        return "TS";
      },
      toAsymmetricMatcher() {
        called++;
        return "TAM";
      },
    };
    const message = fails(() => expect(5).toEqual(m));
    // this library's text: Vitest 4.1.10 prints the object as { …(3) }
    expect(message).toBe(
      "Expected 5 to equal { asymmetricMatch: [Function asymmetricMatch], toString: [Function toString], toAsymmetricMatcher: [Function toAsymmetricMatcher] }",
    );
    expect(called).toBe(0);
  });
});
