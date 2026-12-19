/*---
description: Headers constructor
features: [fetch]
---*/

describe("Headers constructor", () => {
  test("creates empty Headers with no arguments", () => {
    const h = new Headers();
    expect(h).toBeInstanceOf(Headers);
    expect(h.has("x")).toBe(false);
  });

  test("creates Headers from a plain object", () => {
    const h = new Headers({ "Content-Type": "text/html", Accept: "application/json" });
    expect(h.get("content-type")).toBe("text/html");
    expect(h.get("accept")).toBe("application/json");
  });

  test("creates Headers from another Headers instance", () => {
    const original = new Headers({ "X-Custom": "value" });
    const copy = new Headers(original);
    expect(copy.get("x-custom")).toBe("value");
  });

  test("creates Headers from a sequence of name/value pairs", () => {
    const h = new Headers([["X-One", "1"], ["x-one", "2"], ["X-Two", " 3 "]]);
    expect(h.get("x-one")).toBe("1, 2");
    expect(h.get("x-two")).toBe("3");
  });

  test("reads a record's own enumerable keys only", () => {
    const init = { "X-Shown": "yes" };
    Object.defineProperty(init, "X-Hidden", { value: "no", enumerable: false });
    const h = new Headers(init);
    expect(h.get("x-shown")).toBe("yes");
    expect(h.has("x-hidden")).toBe(false);
  });

  test("converts each pair as the sequence yields it", () => {
    const pair = ["X-Key", "1"];
    let step = 0;
    // the second step changes the pair before it yields it again: the first must already be converted
    const pairs = {
      [Symbol.iterator]() {
        return {
          next() {
            step++;
            if (step === 2) pair[1] = "2";
            return step <= 2 ? { value: pair, done: false } : { value: undefined, done: true };
          },
        };
      },
    };
    expect(new Headers(pairs).get("x-key")).toBe("1, 2");
  });

  test("throws TypeError for null", () => {
    expect(() => new Headers(null)).toThrow(TypeError);
  });

  test("throws TypeError for a pair that is not two items", () => {
    expect(() => new Headers([["X-One"]])).toThrow(TypeError);
  });

  test("throws TypeError for a value that is not a ByteString", () => {
    expect(() => new Headers({ "X-One": "\u0100" })).toThrow(TypeError);
  });

  test("throws TypeError for an enumerable Symbol key", () => {
    expect(() => new Headers({ [Symbol("k")]: "v" })).toThrow(TypeError);
  });

  test("a Headers init with its own iterator converts through it", () => {
    const h = new Headers();
    h[Symbol.iterator] = () => [["x", "1"]][Symbol.iterator]();
    expect(new Headers(h).get("x")).toBe("1");
  });

  test("toString tag is Headers", () => {
    const h = new Headers();
    expect(Object.prototype.toString.call(h)).toBe("[object Headers]");
  });

  test("preserves a large header value without surrounding HTTP whitespace", () => {
    const value = "v".repeat(64 * 1024);
    const h = new Headers({ "X-Big": value });
    expect(h.get("x-big")).toBe(value);
  });

  test("trims leading and trailing HTTP whitespace on a large header value", () => {
    const core = "v".repeat(64 * 1024);
    const h = new Headers({ "X-Big": ` \t\r\n${core}\r\n\t ` });
    expect(h.get("x-big")).toBe(core);
  });

  test("trims a large header value that is one flat string", () => {
    // JSON.parse returns one flat string, whose slice shares its characters; a template literal is built by
    // concatenation, and its slice is a copy
    const core = "v".repeat(64 * 1024);
    const h = new Headers({ "X-Flat": JSON.parse(`"  ${core}  "`) });
    expect(h.get("x-flat")).toBe(core);
  });

  test("normalizes an all-HTTP-whitespace header value to the empty string", () => {
    const h = new Headers({ "X-Empty": " \t\r\n \t " });
    expect(h.get("x-empty")).toBe("");
  });

  test("preserves non-HTTP whitespace characters around a header value", () => {
    const value = `\f${"v".repeat(1024)}\xa0`;
    const h = new Headers({ "X-Keep": ` \t${value}\t ` });
    expect(h.get("x-keep")).toBe(value);
  });

  test("rejects a large header value with an embedded newline or NUL", () => {
    const prefix = "v".repeat(32 * 1024);
    expect(() => new Headers({ "X-Bad-LF": `${prefix}\n${prefix}` })).toThrow(TypeError);
    expect(() => new Headers({ "X-Bad-CR": `${prefix}\r${prefix}` })).toThrow(TypeError);
    expect(() => new Headers({ "X-Bad-NUL": `${prefix}\0${prefix}` })).toThrow(TypeError);
  });

  test("rejects an invalid header name in a record init", () => {
    expect(() => new Headers({ "bad name": "ok" })).toThrow(TypeError);
  });

  test("preserves a large header value without surrounding HTTP whitespace in a sequence init", () => {
    const value = "v".repeat(64 * 1024);
    const h = new Headers([["X-Big", value]]);
    expect(h.get("x-big")).toBe(value);
  });

  test("trims leading and trailing HTTP whitespace on a large header value in a sequence init", () => {
    const core = "v".repeat(64 * 1024);
    const h = new Headers([["X-Pad", ` \t${core}\r\n`]]);
    expect(h.get("x-pad")).toBe(core);
  });

  test("throws TypeError for a value that is not a ByteString in a sequence init", () => {
    expect(() => new Headers([["X-One", "\u0100"]])).toThrow(TypeError);
  });

  test("throws the ByteString TypeError for a name that is not a ByteString in a sequence init", () => {
    // the name check that follows refuses this name with a TypeError too, so only the message tells the two apart
    let caught;
    try {
      new Headers([["X-\u0100", "1"]]);
    } catch (e) {
      caught = e;
    }
    expect(caught instanceof TypeError).toBe(true);
    expect(caught.message).toContain("a character greater than 255");
  });

  test("rejects an invalid header name in a sequence init", () => {
    expect(() => new Headers([["bad name", "ok"]])).toThrow(TypeError);
  });

  // #2649: the name, value and ByteString checks match no RegExp a script can see, whether they accept or refuse
  test("leaves the script's RegExp match state alone, accepted or refused", () => {
    /(keep)/.exec("xkeepx");
    new Headers({ "X-Name": "a value", Accept: "*/*" });
    let refused = 0;
    for (const init of [{ "bad name": "v" }, { a: "a\nb" }, { a: "\u0100" }]) {
      try { new Headers(init); } catch (e) { refused = refused + 1; }
    }
    const seen = [RegExp.$1, RegExp.lastMatch, RegExp.input, refused];
    expect(seen).toEqual(["keep", "keep", "xkeepx", 3]);
  });
});
