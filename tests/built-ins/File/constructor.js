/*---
description: File constructor (File API, the File interface)
features: [File, Blob]
---*/

describe("File constructor", () => {
  test("makes a Blob with a name and a last-modified time", async () => {
    const f = new File(["ab", new Uint8Array([99])], "a.txt", { type: "Text/Plain", lastModified: 42 });
    expect(f instanceof File).toBe(true);
    expect(f instanceof Blob).toBe(true);
    expect(f.name).toBe("a.txt");
    expect(f.lastModified).toBe(42);
    expect(f.size).toBe(3);
    expect(f.type).toBe("text/plain");
    expect(await f.text()).toBe("abc");
  });

  test("File inherits from Blob, File.prototype from Blob.prototype", () => {
    expect(Object.getPrototypeOf(File)).toBe(Blob);
    expect(Object.getPrototypeOf(File.prototype)).toBe(Blob.prototype);
    expect(File.prototype.constructor).toBe(File);
  });

  test("File.length is 2 and File.name is File", () => {
    expect(File.length).toBe(2);
    expect(File.name).toBe("File");
  });

  test("is listed among the runtime globals", () => {
    expect(Goccia.runtimeGlobals.includes("File")).toBe(true);
  });

  test("cannot be called without new", () => {
    expect(() => File([], "a")).toThrow(TypeError);
  });

  test("fileBits and fileName are required", () => {
    expect(() => new File()).toThrow(TypeError);
    expect(() => new File([])).toThrow(TypeError);
    expect(() => new File(undefined, "a")).toThrow(TypeError);
    expect(() => new File("abc", "a")).toThrow(TypeError);
    expect(() => new File(null, "a")).toThrow(TypeError);
  });

  test("fileName converts as a USVString and is kept as given", () => {
    expect(new File([], "dummy/foo").name).toBe("dummy/foo");
    expect(new File([], null).name).toBe("null");
    expect(new File([], 1).name).toBe("1");
    expect(new File([], undefined).name).toBe("undefined");
    expect(new File([], "a\uD800b").name).toBe("a�b");
    expect(() => new File([], Symbol("s"))).toThrow(TypeError);
  });

  test("lastModified defaults to the current time", () => {
    const before = Date.now();
    const f = new File([], "a");
    const after = Date.now();
    expect(f.lastModified >= before && f.lastModified <= after).toBe(true);
  });

  test("lastModified converts as a long long", () => {
    expect(new File([], "a", { lastModified: 42.9 }).lastModified).toBe(42);
    expect(new File([], "a", { lastModified: -42.9 }).lastModified).toBe(-42);
    expect(new File([], "a", { lastModified: NaN }).lastModified).toBe(0);
    expect(new File([], "a", { lastModified: Infinity }).lastModified).toBe(0);
    expect(new File([], "a", { lastModified: "7" }).lastModified).toBe(7);
    expect(new File([], "a", { lastModified: 2 ** 64 + 2 ** 12 }).lastModified).toBe(2 ** 12);
    expect(new File([], "a", { lastModified: 2 ** 63 }).lastModified).toBe(-(2 ** 63));
    expect(() => new File([], "a", { lastModified: 1n })).toThrow(TypeError);
  });

  test("the options convert in Web IDL's order: endings, type, then lastModified", () => {
    const order = [];
    const options = {
      get lastModified() { order.push("lastModified"); return 1; },
      get type() { order.push("type"); return ""; },
      get endings() { order.push("endings"); return undefined; },
    };
    new File([], { toString() { order.push("name"); return "n"; } }, options);
    expect(order).toEqual(["name", "endings", "type", "lastModified"]);
  });

  test("options that are not an object are a TypeError", () => {
    for (const bad of [123, true, "abc"]) expect(() => new File([], "a", bad)).toThrow(TypeError);
    for (const ok of [null, undefined, [1], /r/, function () {}]) expect(new File(["x"], "a", ok).size).toBe(1);
  });

  test("a File is a Blob part, and slice returns a Blob", async () => {
    const f = new File(["abc"], "a");
    const b = new Blob([f, f]);
    expect(await b.text()).toBe("abcabc");
    const s = f.slice(1);
    expect(s instanceof File).toBe(false);
    expect(await s.text()).toBe("bc");
  });

  test("a subclass constructs through File", () => {
    class MyFile extends File {}
    const f = new MyFile(["x"], "m");
    expect(f instanceof MyFile).toBe(true);
    expect(f.name).toBe("m");
  });

  test("name and lastModified are getters on File.prototype that check their receiver", () => {
    for (const k of ["name", "lastModified"]) {
      const d = Object.getOwnPropertyDescriptor(File.prototype, k);
      expect(typeof d.get).toBe("function");
      expect(d.set).toBe(undefined);
      expect(d.enumerable).toBe(true);
      expect(() => d.get.call(new Blob())).toThrow(TypeError);
      expect(() => d.get.call({})).toThrow(TypeError);
    }
  });

  test("its Symbol.toStringTag is File", () => {
    expect(Object.prototype.toString.call(new File([], "a"))).toBe("[object File]");
  });
});
