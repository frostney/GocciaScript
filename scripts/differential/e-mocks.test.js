import { vi } from "vitest";

describe("mock semantics (vitest-documented behavior)", () => {
  test("mockResolvedValueOnce ordering with mockResolvedValue", async () => {
    const m = vi.fn();
    m.mockResolvedValue("base").mockResolvedValueOnce("first").mockResolvedValueOnce("second");
    expect(await m()).toBe("first");
    expect(await m()).toBe("second");
    expect(await m()).toBe("base");
  });
  test("mockRejectedValue produces rejection", async () => {
    const m = vi.fn();
    m.mockRejectedValue(new Error("nope"));
    await expect(m()).rejects.toThrow(/nope/);
  });
  test("mixing sync Once with resolved base", async () => {
    const m = vi.fn();
    m.mockResolvedValue("async").mockReturnValueOnce("sync");
    expect(m()).toBe("sync");
    expect(await m()).toBe("async");
  });
  test("spy restore chain", () => {
    const o = { f: () => "orig" };
    const s = vi.spyOn(o, "f").mockImplementation(() => "fake");
    expect(o.f()).toBe("fake");
    s.mockRestore();
    expect(o.f()).toBe("orig");
  });
  test("a spied method spied on again keeps its spy, and restoreAllMocks its original", () => {
    const f = () => "orig";
    const o = { f };
    const s = vi.spyOn(o, "f").mockReturnValue("one");
    expect(vi.spyOn(o, "f").mockReturnValue("two")).toBe(s);
    expect(o.f()).toBe("two");
    vi.restoreAllMocks();
    expect(o.f).toBe(f);
    expect(s).toHaveBeenCalledTimes(1);
  });
  test("restoreAllMocks restores a spy once", () => {
    const o = { f: () => "orig" };
    vi.spyOn(o, "f").mockReturnValue("fake");
    vi.restoreAllMocks();
    o.f = () => "replaced since";
    vi.restoreAllMocks();
    expect(o.f()).toBe("replaced since");
  });
  test("clearAllMocks still reaches a restored spy", () => {
    const o = { f: () => "orig" };
    const s = vi.spyOn(o, "f").mockReturnValue("fake");
    o.f();
    vi.restoreAllMocks();
    expect(s).toHaveBeenCalledTimes(1);
    vi.clearAllMocks();
    expect(s).toHaveBeenCalledTimes(0);
    expect(s()).toBe("fake");
  });
  test("resetAllMocks still reaches a restored spy", () => {
    const o = { f: () => "orig" };
    const s = vi.spyOn(o, "f").mockReturnValue("fake");
    vi.restoreAllMocks();
    expect(s()).toBe("fake");
    vi.resetAllMocks();
    expect(s).toHaveBeenCalledTimes(0);
    expect(s()).toBe("orig");
  });
  test("restoreAllMocks restores spies in the order they were made", () => {
    const o = { f: () => "orig" };
    vi.spyOn(o, "f").mockRestore();
    const replaced = () => "replaced";
    o.f = replaced;
    vi.spyOn(o, "f");
    vi.restoreAllMocks();
    expect(o.f).toBe(replaced);
  });
  test("an accessor spied on again keeps its spy", () => {
    const o = { get size() { return 1; } };
    const size = vi.spyOn(o, "size", "get");
    expect(vi.spyOn(o, "size", "get")).toBe(size);
    vi.restoreAllMocks();
  });
  test("an inherited method that is a spy keeps it", () => {
    const parent = { f: () => "orig" };
    const o = Object.create(parent);
    const s = vi.spyOn(parent, "f");
    expect(vi.spyOn(o, "f")).toBe(s);
    expect(Object.keys(o)).toEqual([]);
    vi.restoreAllMocks();
  });
  test("an accessor inherited from further up that is a spy keeps it", () => {
    const top = { get size() { return 1; } };
    const o = Object.create(Object.create(top));
    const size = vi.spyOn(top, "size", "get").mockReturnValue(2);
    expect(vi.spyOn(o, "size", "get")).toBe(size);
    expect(o.size).toBe(2);
    vi.restoreAllMocks();
    expect(o.size).toBe(1);
  });
  test("a getter spy lies over a data property, its own or inherited", () => {
    const base = { size: 1 };
    for (const o of [base, Object.create(base), Object.create(Object.create(base))]) {
      vi.spyOn(o, "size", "get").mockReturnValue(2);
      expect(o.size).toBe(2);
      vi.restoreAllMocks();
      expect(o.size).toBe(1);
    }
  });
  test("a setter spy lies over a data property from further up", () => {
    const o = Object.create(Object.create({ size: 1 }));
    const s = vi.spyOn(o, "size", "set");
    o.size = 3;
    expect(s).toHaveBeenCalledWith(3);
    vi.restoreAllMocks();
    expect(o.size).toBe(1);
  });
  // A method behind a getter: the object's own getter answers the spy, and no setter is called.
  const sets = [];
  const pair = () => {
    let f = () => "orig";
    return { get f() { return f; }, set f(v) { sets.push(v); f = v; } };
  };
  const getter = () => {
    const f = () => "orig";
    return { get f() { return f; } };
  };
  test.each([
    ["a getter and setter", pair],
    ["an inherited getter and setter", () => Object.create(pair())],
    ["a getter", getter],
    ["an inherited getter", () => Object.create(getter())],
    ["a getter from further up", () => Object.create(Object.create(getter()))],
    ["a read-only property", () => Object.defineProperty({}, "f", { value: () => "orig", configurable: true })],
  ])("a method behind %s is spied on and restored", (_, make) => {
    for (const restore of [(s) => s.mockRestore(), () => vi.restoreAllMocks()]) {
      sets.length = 0;
      const o = make();
      const before = o.f;
      const s = vi.spyOn(o, "f");
      expect(o.f).toBe(s);
      expect(o.f()).toBe("orig");
      s.mockReturnValue("fake");
      expect(o.f()).toBe("fake");
      expect(vi.spyOn(o, "f")).toBe(s);
      restore(s);
      expect(o.f).toBe(before);
      expect(sets).toEqual([]);
    }
  });
  test("a spied method keeps its attributes, and its setter", () => {
    class Reader { read() { return "orig"; } }
    const reader = new Reader();
    vi.spyOn(reader, "read");
    expect(Object.keys(reader)).toEqual([]);
    const o = Object.defineProperty(pair(), "f", { enumerable: false });
    const { set } = Object.getOwnPropertyDescriptor(o, "f");
    vi.spyOn(o, "f");
    expect(Object.getOwnPropertyDescriptor(o, "f")).toMatchObject({ set, enumerable: false, configurable: true });
    vi.restoreAllMocks();
    expect(Object.hasOwn(reader, "read")).toBe(false);
  });
  test("a getter and setter that are not configurable cannot be spied on", () => {
    const o = Object.defineProperty(pair(), "f", { configurable: false });
    expect(() => vi.spyOn(o, "f")).toThrow(TypeError);
    expect(o.f()).toBe("orig");
  });
  test("a vi.fn that is spied on stays the mock it is", () => {
    const bare = vi.fn();
    expect(vi.spyOn({ bare }, "bare")).toBe(bare);
  });
  test("asymmetric matcher inside toHaveBeenCalledWith", () => {
    const m = vi.fn();
    m({ id: "abc", n: 7 });
    expect(m).toHaveBeenCalledWith(expect.objectContaining({ id: expect.any(String) }));
  });
  test("call and return-value matchers read a cycle as toEqual does", () => {
    const one = () => {
      const a = { v: 1 };
      a.self = a;
      return a;
    };
    const two = () => {
      const b = { v: 1 };
      b.self = { v: 1, self: b };
      return b;
    };
    const m = vi.fn(one);
    m(one());
    expect(m).toHaveBeenCalledWith(one());
    expect(m).not.toHaveBeenCalledWith(two());
    expect(m).toHaveReturnedWith(one());
    expect(m).not.toHaveReturnedWith(two());
  });
  test("toMatchObject does not match a mock function by its own key", () => {
    const m = vi.fn();
    m.x = 1;
    expect(m).not.toMatchObject({ x: 1 });
  });
  test("toMatchObject matches a mock function with a shape without keys", () => {
    const m = vi.fn();
    m.x = 1;
    expect(m).toMatchObject({});
  });
  test("toMatchObject does not match a spy by its own key", () => {
    const o = { f: () => "orig" };
    const s = vi.spyOn(o, "f");
    s.x = 1;
    expect(s).not.toMatchObject({ x: 1 });
  });
  test("toMatchObject matches an expected mock function with itself", () => {
    const m = vi.fn();
    expect(m).toMatchObject(m);
  });
  test("toHaveReturnedWith compares from the expected value's last key", () => {
    class Boom extends Error {}
    const boom = Object.defineProperty({}, "v", {
      get() {
        throw new Boom("read");
      },
      enumerable: true,
    });
    const fn = vi.fn(() => ({ a: 1, o: { v: 1 } }));
    fn();
    expect(fn).not.toHaveReturnedWith({ o: boom, a: 2 });
  });
  test("toHaveReturnedWith counts the returned error's cause, as it compares the expected value first", () => {
    const fn = vi.fn(() => new Error("m", { cause: "c" }));
    fn();
    expect(fn).not.toHaveReturnedWith(new Error("m"));
  });
  test("toMatchObject matches a mock function in an object by identity", () => {
    const m = vi.fn();
    expect({ m, other: 1 }).toMatchObject({ m });
  });
  test("toMatchObject does not match a mock function in an object with another mock", () => {
    const m = vi.fn();
    expect({ m }).not.toMatchObject({ m: vi.fn() });
  });
});

// The return-value matchers compare without iterableEquality, as toContainEqual
// does, so a String object's own key beside its value is not compared there.
describe("return-value matchers compare without iterableEquality", () => {
  const str = (x) => Object.assign(new String("a"), x);
  test("toHaveReturnedWith String objects", () => {
    const f = vi.fn(() => str({ x: 1 }));
    f();
    expect(f).toHaveReturnedWith(str({ x: 2 }));
    expect(f).toHaveLastReturnedWith(str({ x: 2 }));
    expect(f).toHaveNthReturnedWith(1, str({ x: 2 }));
  });
});
