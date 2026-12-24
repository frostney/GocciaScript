describe("ShadowRealm.prototype.evaluate", () => {
  test("is a function with name 'evaluate' and length 1", () => {
    expect(typeof ShadowRealm.prototype.evaluate).toBe("function");
    expect(ShadowRealm.prototype.evaluate.name).toBe("evaluate");
    expect(ShadowRealm.prototype.evaluate.length).toBe(1);
  });

  test("is not a constructor", () => {
    expect(() => new ShadowRealm.prototype.evaluate()).toThrow(TypeError);
  });

  test("returns primitive results unchanged", () => {
    const realm = new ShadowRealm();
    expect(realm.evaluate("1 + 1")).toBe(2);
    expect(realm.evaluate("'a' + 'b'")).toBe("ab");
    expect(realm.evaluate("true")).toBe(true);
    expect(realm.evaluate("null")).toBe(null);
    expect(realm.evaluate("undefined")).toBe(undefined);
    expect(realm.evaluate("10n")).toBe(10n);
    expect(typeof realm.evaluate("Symbol('x')")).toBe("symbol");
  });

  test("an empty body returns undefined", () => {
    expect(new ShadowRealm().evaluate("")).toBe(undefined);
  });

  test("has access to standard intrinsics inside the realm", () => {
    const realm = new ShadowRealm();
    expect(realm.evaluate("typeof Object")).toBe("function");
    expect(realm.evaluate("[1, 2, 3].map((x) => x * 2).join(',')")).toBe("2,4,6");
  });

  test("throws a TypeError when the source is not a string", () => {
    const realm = new ShadowRealm();
    expect(() => realm.evaluate(123)).toThrow(TypeError);
    expect(() => realm.evaluate({})).toThrow(TypeError);
    expect(() => realm.evaluate()).toThrow(TypeError);
  });

  test("throws a TypeError on an incompatible receiver", () => {
    expect(() => ShadowRealm.prototype.evaluate.call({}, "1")).toThrow(TypeError);
  });

  test("wraps an error thrown inside the realm as a caller-realm TypeError", () => {
    const realm = new ShadowRealm();
    expect(() => realm.evaluate("throw new RangeError('inner')")).toThrow(
      TypeError,
    );
  });

  test("throws a SyntaxError when the source does not parse", () => {
    const realm = new ShadowRealm();
    expect(() => realm.evaluate(")(")).toThrow(SyntaxError);
  });

  test("throws a SyntaxError when a top-level lexical binding is declared twice", () => {
    const realm = new ShadowRealm();
    expect(() => realm.evaluate("let x; let x;")).toThrow(SyntaxError);
    expect(() => realm.evaluate("const y = 1; const y = 2;")).toThrow(
      SyntaxError,
    );
    expect(() => realm.evaluate("let z; const z = 1;")).toThrow(SyntaxError);
    expect(() => realm.evaluate("class C {} class C {}")).toThrow(SyntaxError);
    // A declaration conflict is a pre-execution early error, so it stays a
    // SyntaxError rather than being wrapped as the TypeError used for runtime
    // abrupt completions; re-evaluating a fresh lexical name still succeeds.
    expect(realm.evaluate("const ok = 2; ok")).toBe(2);
  });

  // PerformShadowRealmEval step 2 (ShadowRealm proposal §3.1.3): a parse
  // failure, and a body containing new.target, a super property or a super
  // call, throw a SyntaxError in the caller realm. The message is the
  // implementation's; it should be the one the early error carries, not an
  // empty one.
  test.each([
    ["new.target", "new.target is not allowed in this eval context"],
    ["super()", "super() is not allowed in this eval context"],
    ["super.x", "super property access is not allowed in this eval context"],
    ['import x from "./y.js";', "Module declarations are not allowed in eval code"],
    ["export default 1;", "Module declarations are not allowed in eval code"],
    ['export * from "./y.js";', "Module declarations are not allowed in eval code"],
    ['export { a } from "./y.js";', "Module declarations are not allowed in eval code"],
    ["using x = null;", "Using declarations are not allowed at the top level of a script"],
    // ES2027 §14.3.1: await using needs [+Await], which Script code lacks,
    // in a block too
    ["await using x = null;", "'await using' is only valid in async functions and modules"],
    ["{ await using x = null; }", "'await using' is only valid in async functions and modules"],
    // §15.7.1: a class static block Contains no await
    ["class C { static { await using x = null; } }", "await is not allowed in a class static block"],
    ["let x; let x;", "Identifier 'x' has already been declared"],
  ])("an early error in %s keeps its message", (source, message) => {
    const realm = new ShadowRealm();
    let caught;
    try {
      realm.evaluate(source);
    } catch (error) {
      caught = error;
    }
    expect(caught).toBeInstanceOf(SyntaxError);
    expect(caught.message).toBe(message);
    expect(String(caught)).toBe(`SyntaxError: ${message}`);
  });

  test("throws a SyntaxError for illegal top-level control flow", () => {
    const realm = new ShadowRealm();
    expect(() => realm.evaluate("return 1;")).toThrow(SyntaxError);
    expect(() => realm.evaluate("break;")).toThrow(SyntaxError);
    expect(() => realm.evaluate("continue;")).toThrow(SyntaxError);
    expect(() => realm.evaluate("{ break; }")).toThrow(SyntaxError);
    expect(() => realm.evaluate("if (true) return 1;")).toThrow(SyntaxError);
    // A return/break inside a nested function, or a break inside a loop, is
    // valid and must not be flagged by the early-error check.
    expect(
      realm.evaluate("(() => { for (const i of [0]) break; return 7; })()"),
    ).toBe(7);
    expect(realm.evaluate("for (const i of [0]) break; 9")).toBe(9);
  });

  test("throws a TypeError when the result is a non-callable object", () => {
    const realm = new ShadowRealm();
    expect(() => realm.evaluate("({})")).toThrow(TypeError);
    expect(() => realm.evaluate("[1, 2, 3]")).toThrow(TypeError);
  });

  test("keeps mutations isolated from the caller realm", () => {
    const realm = new ShadowRealm();
    realm.evaluate("globalThis.shared = 42");
    expect(realm.evaluate("globalThis.shared")).toBe(42);
    expect(typeof globalThis.shared).toBe("undefined");
  });

  test("keeps separate ShadowRealms isolated from each other", () => {
    const a = new ShadowRealm();
    const b = new ShadowRealm();
    a.evaluate("globalThis.token = 1");
    expect(b.evaluate("typeof globalThis.token")).toBe("undefined");
  });

  test("retains realm state across evaluate calls", () => {
    const realm = new ShadowRealm();
    realm.evaluate("globalThis.count = 0");
    realm.evaluate("globalThis.count += 1");
    realm.evaluate("globalThis.count += 1");
    expect(realm.evaluate("globalThis.count")).toBe(2);
  });

  test("can create and use a nested ShadowRealm", () => {
    const outer = new ShadowRealm();
    expect(
      outer.evaluate(
        "const inner = new ShadowRealm(); inner.evaluate('2 + 3')",
      ),
    ).toBe(5);
  });

  test("persists var and function declarations across evaluate calls", () => {
    const realm = new ShadowRealm();
    realm.evaluate("var stored = 7; function makeNine() { return 9; }");
    expect(realm.evaluate("stored")).toBe(7);
    expect(realm.evaluate("makeNine()")).toBe(9);
  });

  test("surfaces top-level var and function declarations on the realm globalThis", () => {
    const realm = new ShadowRealm();
    realm.evaluate("var onGlobal = 11; function fnGlobal() {}");
    expect(realm.evaluate("globalThis.onGlobal")).toBe(11);
    expect(realm.evaluate("typeof globalThis.fnGlobal")).toBe("function");
  });

  test("does not persist top-level let or const across evaluate calls", () => {
    const realm = new ShadowRealm();
    realm.evaluate("const scoped = 1");
    expect(realm.evaluate("typeof scoped")).toBe("undefined");
    // Re-declaring the same top-level lexical name must not clash.
    expect(realm.evaluate("const scoped = 2; scoped")).toBe(2);
  });

  test("throws a SyntaxError when a top-level name is both lexically and var declared", () => {
    const realm = new ShadowRealm();
    expect(() => realm.evaluate("let y; var y;")).toThrow(SyntaxError);
    expect(() => realm.evaluate("var y; let y;")).toThrow(SyntaxError);
  });

  test("allows distinct top-level lexical and var names", () => {
    const realm = new ShadowRealm();
    expect(realm.evaluate("var a = 1; let b = 2; a + b")).toBe(3);
    expect(realm.evaluate("let c = 4; var d = 5; c + d")).toBe(9);
  });
});

describe("ShadowRealm wrapped functions", () => {
  test("returns a callable wrapped function for a callable result", () => {
    const realm = new ShadowRealm();
    const add = realm.evaluate("(a, b) => a + b");
    expect(typeof add).toBe("function");
    expect(add(2, 3)).toBe(5);
  });

  test("copies the target's name and length onto the wrapped function", () => {
    const realm = new ShadowRealm();
    const fn = realm.evaluate("const tagged = (a, b, c) => a; tagged");
    expect(fn.name).toBe("tagged");
    expect(fn.length).toBe(3);
  });

  test("marshals a callable argument into the realm and its result back out", () => {
    const realm = new ShadowRealm();
    const apply = realm.evaluate("(callback) => callback(20) + 1");
    expect(apply((n) => n * 2)).toBe(41);
  });

  test("wraps a function returned by a wrapped function", () => {
    const realm = new ShadowRealm();
    const makeAdder = realm.evaluate("(a) => (b) => a + b");
    const addFive = makeAdder(5);
    expect(typeof addFive).toBe("function");
    expect(addFive(3)).toBe(8);
  });

  test("wraps an error thrown by a wrapped function as a caller-realm TypeError", () => {
    const realm = new ShadowRealm();
    const boom = realm.evaluate("() => { throw new Error('boom'); }");
    expect(() => boom()).toThrow(TypeError);
  });

  test("throws a TypeError when a wrapped function returns a non-callable object", () => {
    const realm = new ShadowRealm();
    const makeObject = realm.evaluate("() => ({})");
    expect(() => makeObject()).toThrow(TypeError);
  });

  test("a wrapped function is not a constructor", () => {
    const realm = new ShadowRealm();
    const fn = realm.evaluate("(x) => x");
    expect(() => new fn()).toThrow(TypeError);
  });
});

describe("ShadowRealm evaluate conformance", () => {
  test("shares the global symbol registry with the caller realm", () => {
    const realm = new ShadowRealm();
    const shadowSym = realm.evaluate('Symbol.for("shadowrealm-shared-key")');
    expect(typeof shadowSym).toBe("symbol");
    expect(shadowSym).toBe(Symbol.for("shadowrealm-shared-key"));
    expect(Symbol.keyFor(shadowSym)).toBe("shadowrealm-shared-key");
  });

  test("a symbol created with Symbol() in the realm is not in the shared registry", () => {
    const realm = new ShadowRealm();
    const shadowSym = realm.evaluate('Symbol("not-registered")');
    expect(Symbol.keyFor(shadowSym)).toBe(undefined);
  });

  test("throws a SyntaxError for a strict-mode reserved word in the body", () => {
    const realm = new ShadowRealm();
    expect(() => realm.evaluate('"use strict"; var public = 1;')).toThrow(
      SyntaxError,
    );
  });

  test("wraps a runtime error thrown inside the realm as a caller-realm TypeError", () => {
    const realm = new ShadowRealm();
    expect(() => realm.evaluate("throw new SyntaxError('runtime')")).toThrow(
      TypeError,
    );
  });

  test("copies the target function length onto the wrapped function", () => {
    const realm = new ShadowRealm();
    expect(realm.evaluate("(a, b, c) => {}").length).toBe(3);
  });

  test("preserves an infinite target length on the wrapped function", () => {
    const realm = new ShadowRealm();
    const fn = realm.evaluate(
      "const f = () => {}; Object.defineProperty(f, 'length', { get: () => Infinity, configurable: true }); f;",
    );
    expect(fn.length).toBe(Infinity);
  });

  test("does not expose eval in the child realm when the host has none", () => {
    const realm = new ShadowRealm();
    expect(realm.evaluate("typeof eval")).toBe("undefined");
  });
});

// ES2027 §16.1.1: eval parses a Script and rejects ContainsUsing.
describe("using declarations in evaluated scripts", () => {
  test("rejects top-level using before any statement runs", () => {
    const realm = new ShadowRealm();
    realm.evaluate("globalThis.ran = false;");
    expect(() => realm.evaluate("globalThis.ran = true; using r = null;")).toThrow(SyntaxError);
    expect(realm.evaluate("globalThis.ran")).toBe(false);
  });

  test("rejects top-level await using before any statement runs", () => {
    const realm = new ShadowRealm();
    realm.evaluate("globalThis.ran = false;");
    expect(() => realm.evaluate("globalThis.ran = true; await using r = null;")).toThrow(SyntaxError);
    expect(realm.evaluate("globalThis.ran")).toBe(false);
  });

  test("allows using in a block and a function body", () => {
    const realm = new ShadowRealm();
    expect(realm.evaluate("{ using r = null; } 42;")).toBe(42);
    expect(realm.evaluate("(() => { using r = null; return 43; })()")).toBe(43);
  });
});

/* The code evaluate runs is eval code, whose var is a deletable property of the realm's global object. A var's
   name is resolved before its initializer runs (ES2026 §14.3.2.1), as an assignment's is before its value. */
describe("ShadowRealm.prototype.evaluate of code that assigns a global name", () => {
  const evaluateIn = (source) => {
    const realm = new ShadowRealm();
    return realm.evaluate(`
      globalThis.calls = [];
      globalThis.saved = Object.getPrototypeOf(globalThis);
      Object.setPrototypeOf(globalThis, new Proxy({}, {
        has(target, key) {
          if (key !== "gone") return false;
          calls.push("has");
          return true;
        },
        set(target, key, value) {
          if (key === "gone") calls.push("set " + value);
          return true;
        },
      }));
      ${source}
      Object.setPrototypeOf(globalThis, saved);
      calls.join(" ");
    `);
  };

  test.each([
    ["var name = value", "var gone = (delete globalThis.gone, calls.push('value'), 1);", "value has set 1"],
    [
      "var { name } = source",
      "var { gone } = { get gone() { delete globalThis.gone; calls.push('value'); return 2; } };",
      "value has set 2",
    ],
    ["name = value, not declared", "gone = (calls.push('value'), 3);", "has value has set 3"],
  ])("asks for the name in the standard's order: %s", (_text, source, expected) => {
    expect(evaluateIn(source)).toBe(expected);
  });
});
