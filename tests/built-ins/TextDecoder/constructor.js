describe("TextDecoder constructor", () => {
  test("creates an instance with no arguments", () => {
    const dec = new TextDecoder();
    expect(dec instanceof TextDecoder).toBe(true);
  });

  test("defaults to utf-8 encoding", () => {
    const dec = new TextDecoder();
    expect(dec.encoding).toBe("utf-8");
  });

  test("accepts 'utf-8' label explicitly", () => {
    const dec = new TextDecoder("utf-8");
    expect(dec.encoding).toBe("utf-8");
  });

  test("accepts 'utf8' alias", () => {
    const dec = new TextDecoder("utf8");
    expect(dec.encoding).toBe("utf-8");
  });

  test("accepts 'UTF-8' (case-insensitive)", () => {
    const dec = new TextDecoder("UTF-8");
    expect(dec.encoding).toBe("utf-8");
  });

  test("accepts unicode-1-1-utf-8 alias", () => {
    const dec = new TextDecoder("unicode-1-1-utf-8");
    expect(dec.encoding).toBe("utf-8");
  });

  test("fatal defaults to false", () => {
    const dec = new TextDecoder();
    expect(dec.fatal).toBe(false);
  });

  test("ignoreBOM defaults to false", () => {
    const dec = new TextDecoder();
    expect(dec.ignoreBOM).toBe(false);
  });

  test("accepts fatal option", () => {
    const dec = new TextDecoder("utf-8", { fatal: true });
    expect(dec.fatal).toBe(true);
  });

  test("accepts ignoreBOM option", () => {
    const dec = new TextDecoder("utf-8", { ignoreBOM: true });
    expect(dec.ignoreBOM).toBe(true);
  });

  test("accepts 'latin1', a label of windows-1252", () => {
    expect(new TextDecoder("latin1").encoding).toBe("windows-1252");
  });

  test("accepts 'x-user-defined', the label of x-user-defined", () => {
    expect(new TextDecoder("x-user-defined").encoding).toBe("x-user-defined");
    expect(new TextDecoder(" X-User-Defined\n").encoding).toBe("x-user-defined");
  });

  test("accepts the labels of UTF-16LE and UTF-16BE", () => {
    for (const label of ["utf-16", "utf-16le", "unicode", "ucs-2", "csunicode", "iso-10646-ucs-2", "unicodefeff"]) {
      expect(new TextDecoder(label).encoding).toBe("utf-16le");
    }
    for (const label of ["utf-16be", "unicodefffe"]) {
      expect(new TextDecoder(label).encoding).toBe("utf-16be");
    }
  });

  test("strips ASCII whitespace from the label's ends", () => {
    expect(new TextDecoder(" \t\n\f\rlatin1 \t\n\f\r").encoding).toBe("windows-1252");
    expect(new TextDecoder("\n utf-8\t").encoding).toBe("utf-8");
  });

  test("lowercases ASCII letters in the label", () => {
    expect(new TextDecoder("LaTiN1").encoding).toBe("windows-1252");
    expect(new TextDecoder("KOI8-R").encoding).toBe("koi8-r");
  });

  test("throws RangeError for a label only a non-ASCII lowercasing would match", () => {
    // the Kelvin sign lowercases to "k", which an ASCII lowercasing does not do
    expect(() => new TextDecoder("\u212Aoi8-r")).toThrow(RangeError);
  });

  test("throws RangeError for whitespace other than ASCII's around a label", () => {
    expect(() => new TextDecoder("\u00A0latin1")).toThrow(RangeError);
    expect(() => new TextDecoder("latin1\v")).toThrow(RangeError);
  });

  test("throws RangeError for whitespace inside a label", () => {
    expect(() => new TextDecoder("latin 1")).toThrow(RangeError);
  });

  test("throws RangeError for the replacement encoding's labels", () => {
    for (const label of ["replacement", "csiso2022kr", "hz-gb-2312", "iso-2022-cn", "iso-2022-cn-ext", "iso-2022-kr"]) {
      expect(() => new TextDecoder(label)).toThrow(RangeError);
    }
  });

  test("a legacy multi-byte encoding's labels name it, lowercased", () => {
    const names = {
      gbk: "gbk", "x-gbk": "gbk", gb2312: "gbk", chinese: "gbk",
      gb18030: "gb18030",
      big5: "big5", "big5-hkscs": "big5", "x-x-big5": "big5",
      "euc-jp": "euc-jp", cseucpkdfmtjapanese: "euc-jp",
      "iso-2022-jp": "iso-2022-jp", csiso2022jp: "iso-2022-jp",
      shift_jis: "shift_jis", sjis: "shift_jis", "windows-31j": "shift_jis", ms932: "shift_jis",
      "euc-kr": "euc-kr", korean: "euc-kr", "windows-949": "euc-kr",
    };
    for (const [label, name] of Object.entries(names)) {
      expect(new TextDecoder(label).encoding).toBe(name);
      expect(new TextDecoder(` ${label.toUpperCase()}\n`).encoding).toBe(name);
    }
  });

  test("converts the label before the options", () => {
    const log = [];
    const label = { toString() { log.push("label"); throw new SyntaxError("label"); } };
    const options = { get fatal() { log.push("fatal"); return false; } };
    expect(() => new TextDecoder(label, options)).toThrow(SyntaxError);
    expect(log).toEqual(["label"]);
  });

  test("throws TypeError for a Symbol label", () => {
    expect(() => new TextDecoder(Symbol("latin1"))).toThrow(TypeError);
  });

  test("throws TypeError for non-object options before it rejects the label", () => {
    expect(() => new TextDecoder("not-an-encoding", 5)).toThrow(TypeError);
  });

  test("reads the options before it looks the label up", () => {
    const reads = [];
    const options = {
      get fatal() { reads.push("fatal"); return false; },
      get ignoreBOM() { reads.push("ignoreBOM"); return false; },
    };
    expect(() => new TextDecoder("not-an-encoding", options)).toThrow(RangeError);
    expect(reads).toEqual(["fatal", "ignoreBOM"]);
  });

  test("throws RangeError for an empty label", () => {
    expect(() => new TextDecoder("")).toThrow(RangeError);
    expect(() => new TextDecoder(" ")).toThrow(RangeError);
  });

  test("converts the label to a string", () => {
    expect(new TextDecoder({ toString: () => "latin1" }).encoding).toBe("windows-1252");
  });

  test("throws RangeError for completely invalid label", () => {
    expect(() => new TextDecoder("not-an-encoding")).toThrow(RangeError);
  });

  test("has decode method", () => {
    const dec = new TextDecoder();
    expect(typeof dec.decode).toBe("function");
  });

  test("prototype has correct toStringTag", () => {
    const dec = new TextDecoder();
    expect(Object.prototype.toString.call(dec)).toBe("[object TextDecoder]");
  });
});

describe("TextDecoder's operations, as Web IDL defines them", () => {
  test.each([
    ["decode", 0],
  ])("TextDecoder.prototype.%s is an enumerable, writable, configurable method", (key, length) => {
    const desc = Object.getOwnPropertyDescriptor(TextDecoder.prototype, key);
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe(key);
    expect(desc.value.length).toBe(length);
  });

  test.each([
    ["decode"],
  ])("an instance has no own %s", (key) => {
    expect(Object.hasOwn(new TextDecoder(), key)).toBe(false);
  });

  test("Object.keys lists the prototype's members in the order they are defined", () => {
    expect(Object.keys(TextDecoder.prototype)).toEqual(["encoding", "fatal", "ignoreBOM", "decode"]);
  });

  test("Object.keys lists the static operations in the order they are defined", () => {
    expect(Object.keys(TextDecoder)).toEqual([]);
  });

  test("constructor and its symbol-keyed members stay not enumerable", () => {
    expect(TextDecoder.prototype.propertyIsEnumerable("constructor")).toBe(false);
    expect(TextDecoder.prototype.propertyIsEnumerable(Symbol.toStringTag)).toBe(false);
  });
});
