/*---
description: >
  A non-callable callee and a nullish property base are reported with Node's
  message text, naming the callee as written.
  This file holds U+FFFF and U+FFFE as raw UTF-8 bytes, not as escapes.
esid: sec-function-calls-runtime-semantics-evaluation
---*/

// ES2026 §13.3.6.1 step 6 (throw a TypeError when the callee is not callable)
// and §6.2.5.5 GetValue step 3.a (ToObject on a nullish base) say only *that*
// a TypeError is thrown, not what it says. The message is therefore an engine
// choice. The VM names the callee from the descriptor the compiler records off
// the AST, so `obj.missingMethod()` reads "obj.missingMethod is not a
// function" rather than "undefined is not a function", and a nullish property
// read uses Node's "Cannot read properties of undefined (reading 'x')" rather
// than "Cannot read property 'x' of undefined".
//
// These strings are built by one shared formatter, so this file pins the text
// itself: it fails if the wording drifts.

const messageOf = (fn) => {
  try {
    fn();
  } catch (e) {
    return e.message;
  }
  return "<did not throw>";
};

describe("non-callable callee messages", () => {
  test("names a member callee as written", () => {
    const obj = {};
    expect(messageOf(() => obj.missingMethod())).toBe(
      "obj.missingMethod is not a function",
    );
  });

  test("names a computed member callee as written", () => {
    const obj = {};
    const key = "missing";
    expect(messageOf(() => obj[key]())).toBe("obj[key] is not a function");
  });

  test("names a member callee on a primitive receiver", () => {
    const num = 5;
    expect(messageOf(() => num.foo())).toBe("num.foo is not a function");
  });

  test("names a chained member callee in full", () => {
    const o = { a: {} };
    expect(messageOf(() => o.a.b())).toBe("o.a.b is not a function");
  });

  test("names an identifier callee without quoting it", () => {
    const notFn = 3;
    expect(messageOf(() => notFn())).toBe("notFn is not a function");
  });

  test("names an optional member callee including the ?. token", () => {
    const obj = {};
    expect(messageOf(() => obj?.missing())).toBe(
      "obj?.missing is not a function",
    );
  });

  test("names a spread call's callee", () => {
    const obj = {};
    const args = [1, 2];
    expect(messageOf(() => obj.missingMethod(...args))).toBe(
      "obj.missingMethod is not a function",
    );
  });

  test("names a parenthesised literal callee by its source text", () => {
    expect(messageOf(() => (3)())).toBe("3 is not a function");
  });

  test("names a member of a parenthesised object with the parentheses", () => {
    const o = { a: {} };
    expect(messageOf(() => ((o.a)).b())).toBe("((o.a)).b is not a function");
    expect(messageOf(() => ((0, o.a)["b"])())).toBe(
      '(0, o.a)["b"] is not a function',
    );
  });

  test("names a member of a parenthesised optional chain with the parentheses", () => {
    const o = { a: {} };
    expect(messageOf(() => (o?.a).b())).toBe("(o?.a).b is not a function");
    expect(messageOf(() => ((o?.a).b)())).toBe("(o?.a).b is not a function");
    expect(messageOf(() => ((o?.a)).b())).toBe("((o?.a)).b is not a function");
    expect(messageOf(() => (((o?.a)))["b"]())).toBe(
      '(((o?.a)))["b"] is not a function',
    );
  });

  test("names a parenthesised optional chain as the callee", () => {
    const o = { a: 1 };
    expect(messageOf(() => (o?.a)())).toBe("o?.a is not a function");
    expect(messageOf(() => ((o?.["a"]))())).toBe('o?.["a"] is not a function');
  });

  test("names a non-callable tag in a tagged template", () => {
    const t = 1;
    expect(messageOf(() => t`x`)).toBe("t is not a function");
  });

  test("reports a TypeError for a missing symbol-keyed tagged-template tag", () => {
    // A missing symbol-keyed computed member reads as `undefined` (§10.1.8.1
    // [[Get]] returns undefined for an absent property), so the tag callee here
    // is the undefined value, not callable. The engine must name the tag from
    // its source text and report "undefined is not a function"'s
    // shared wording — this pins the tagged-template computed-member path.
    const obj = {};
    const s = Symbol("missing");
    expect(messageOf(() => obj[s]`text`)).toBe("obj[s] is not a function");
  });

  test("preserves raw U+FFFF in a computed member callee message", () => {
    const o = {};
    expect(messageOf(() => o["￿"]())).toBe(
      `o["${String.fromCharCode(0xffff)}"] is not a function`,
    );
  });

  test("preserves raw U+FFFE in a computed member callee message", () => {
    const o = {};
    expect(messageOf(() => o["￾"]())).toBe(
      `o["${String.fromCharCode(0xfffe)}"] is not a function`,
    );
  });

  test("preserves raw U+FFFF in a non-constructor callee message", () => {
    const o = {};
    expect(messageOf(() => new o["￿"]())).toBe(
      `o["${String.fromCharCode(0xffff)}"] is not a constructor`,
    );
  });

  test("preserves accented and astral characters in a computed member callee message", () => {
    const o = {};
    expect(messageOf(() => o["é😀"]())).toBe(
      `o["é😀"] is not a function`,
    );
  });
});

describe("non-constructor callable messages", () => {
  test("an arrow used with new is reported by name, unquoted", () => {
    const f = () => {};
    expect(messageOf(() => new f())).toBe("f is not a constructor");
  });

  test("a method used with new is reported by name", () => {
    const o = {
      m() {},
    };
    expect(messageOf(() => new o.m())).toBe("o.m is not a constructor");
  });

  test("a non-constructable builtin used with new is reported by name", () => {
    expect(messageOf(() => new Symbol())).toBe("Symbol is not a constructor");
  });
});

describe("non-constructor callee messages", () => {
  test("names an identifier constructor as written", () => {
    const und = undefined;
    expect(messageOf(() => new und())).toBe("und is not a constructor");
  });

  test("names a member constructor as written", () => {
    const obj = {};
    expect(messageOf(() => new obj.Missing())).toBe(
      "obj.Missing is not a constructor",
    );
  });
});

describe("nullish property access messages", () => {
  test("uses the 'Cannot read properties of undefined' form", () => {
    const und = undefined;
    expect(messageOf(() => und.x)).toBe(
      "Cannot read properties of undefined (reading 'x')",
    );
  });

  test("uses the 'Cannot read properties of null' form", () => {
    const nul = null;
    expect(messageOf(() => nul.x)).toBe(
      "Cannot read properties of null (reading 'x')",
    );
  });

  test("reports the missing property of an intermediate undefined", () => {
    const obj = {};
    expect(messageOf(() => obj.missing.deeper)).toBe(
      "Cannot read properties of undefined (reading 'deeper')",
    );
  });

  test("reports a computed key on a nullish base", () => {
    const nul = null;
    const key = "missing";
    expect(messageOf(() => nul[key])).toBe(
      "Cannot read properties of null (reading 'missing')",
    );
  });
});

describe("unresolved identifier messages", () => {
  test("uses the 'is not defined' form", () => {
    expect(messageOf(() => missingGlobalBinding)).toBe(
      "missingGlobalBinding is not defined",
    );
  });
});
