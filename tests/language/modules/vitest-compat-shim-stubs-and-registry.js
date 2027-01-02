/*---
description: >
  vi.stubGlobal / vi.unstubAllGlobals and the vi.clearAllMocks /
  vi.resetAllMocks / vi.restoreAllMocks registry, matching Vitest's semantics
  for what each one drops and what it keeps.
features: [modules, runtime-modules]
---*/

import { describe, expect, mock, spyOn, test, vi } from "vitest";

describe("vi global stubs", () => {
  test("stubs a global that did not exist and removes it again", () => {
    expect("stubbedAbsent" in globalThis).toBe(false);

    vi.stubGlobal("stubbedAbsent", 7);
    expect(globalThis.stubbedAbsent).toBe(7);

    vi.unstubAllGlobals();
    // Deleted, not left behind as an undefined global: Vitest restores the
    // absence, and `"name" in globalThis` is how feature detection reads it.
    expect("stubbedAbsent" in globalThis).toBe(false);
  });

  test("restores the original value, not the previous stub", () => {
    globalThis.stubbedPresent = "original";

    vi.stubGlobal("stubbedPresent", "first");
    vi.stubGlobal("stubbedPresent", "second");
    expect(globalThis.stubbedPresent).toBe("second");

    vi.unstubAllGlobals();
    expect(globalThis.stubbedPresent).toBe("original");

    delete globalThis.stubbedPresent;
  });

  test("unwinds several stubs at once", () => {
    globalThis.stubbedPair = "kept";

    vi.stubGlobal("stubbedPair", "changed");
    vi.stubGlobal("stubbedSolo", "added");

    vi.unstubAllGlobals();

    expect(globalThis.stubbedPair).toBe("kept");
    expect("stubbedSolo" in globalThis).toBe(false);

    delete globalThis.stubbedPair;
  });

  test("a second unstub after everything is unwound is a no-op", () => {
    vi.stubGlobal("stubbedTwice", 1);
    vi.unstubAllGlobals();
    vi.unstubAllGlobals();

    expect("stubbedTwice" in globalThis).toBe(false);
  });
});

describe("vi mock registry", () => {
  test("clearAllMocks drops recorded calls and keeps the implementation", () => {
    const fn = vi.fn(() => "implementation");
    fn("first");

    expect(fn).toHaveBeenCalledTimes(1);

    vi.clearAllMocks();

    expect(fn).toHaveBeenCalledTimes(0);
    expect(fn()).toBe("implementation");
  });

  test("resetAllMocks drops calls and later implementations", () => {
    const fn = vi.fn(() => "created with");
    fn.mockReturnValue("overridden");
    fn("first");

    expect(fn()).toBe("overridden");

    vi.resetAllMocks();

    expect(fn).toHaveBeenCalledTimes(0);
    // Vitest reinstates the implementation the mock was created with rather
    // than leaving it returning undefined.
    expect(fn()).toBe("created with");
  });

  test("resetAllMocks leaves a mock created without an implementation empty", () => {
    const fn = vi.fn();
    fn.mockReturnValue("overridden");

    vi.resetAllMocks();

    expect(fn()).toBe(undefined);
  });

  test("restoreAllMocks reverts spies to the method they replaced", () => {
    const target = { read: () => "real" };
    const spy = vi.spyOn(target, "read").mockReturnValue("spied");

    expect(target.read()).toBe("spied");

    vi.restoreAllMocks();

    expect(target.read()).toBe("real");
    // The call made while the spy was installed still counts: the bulk member
    // puts the original descriptor back and does not erase what was recorded.
    expect(spy).toHaveBeenCalledTimes(1);
  });

  test("restoreAllMocks puts the original back after two spies on one method", () => {
    const read = () => "real";
    const target = { read };
    const first = vi.spyOn(target, "read").mockReturnValue("one");
    const second = vi.spyOn(target, "read").mockReturnValue("two");

    // As in Vitest, a method that is a mock already stays the mock it is.
    expect(second).toBe(first);
    expect(target.read()).toBe("two");
    expect(first).toHaveBeenCalledTimes(1);

    vi.restoreAllMocks();

    expect(target.read).toBe(read);
  });

  test("an accessor spied on again keeps its spy", () => {
    const target = { get size() { return 1; } };
    const size = vi.spyOn(target, "size", "get").mockReturnValue(2);

    expect(vi.spyOn(target, "size", "get")).toBe(size);

    vi.restoreAllMocks();

    expect(target.size).toBe(1);
  });

  test("an inherited method that is a spy keeps it", () => {
    class Reader {
      read() { return "real"; }
    }
    const reader = new Reader();
    const read = vi.spyOn(Reader.prototype, "read").mockReturnValue("spied");

    expect(vi.spyOn(reader, "read")).toBe(read);
    expect(Object.hasOwn(reader, "read")).toBe(false);

    vi.restoreAllMocks();

    expect(reader.read()).toBe("real");
  });

  test("an accessor inherited from further up that is a spy keeps it", () => {
    class Reader {
      get size() { return 1; }
    }
    class Buffered extends Reader {}
    const reader = new Buffered();
    const size = vi.spyOn(Reader.prototype, "size", "get").mockReturnValue(2);

    expect(vi.spyOn(reader, "size", "get")).toBe(size);
    expect(reader.size).toBe(2);

    vi.restoreAllMocks();

    expect(reader.size).toBe(1);
  });

  test.each([
    ["its own", (base) => base],
    ["inherited", (base) => Object.create(base)],
    ["from further up", (base) => Object.create(Object.create(base))],
  ])("a getter spy lies over a data property that is %s", (_, make) => {
    const target = make({ size: 1 });
    vi.spyOn(target, "size", "get").mockReturnValue(2);

    expect(target.size).toBe(2);

    vi.restoreAllMocks();

    expect(target.size).toBe(1);
  });

  test("a setter spy lies over a data property from further up", () => {
    const target = Object.create(Object.create({ size: 1 }));
    const size = vi.spyOn(target, "size", "set");

    target.size = 3;

    expect(size).toHaveBeenCalledWith(3);
    vi.restoreAllMocks();
    expect(target.size).toBe(1);
  });

  test("restoreAllMocks restores a method behind a getter and setter, without calling the setter", () => {
    let read = () => "real";
    const sets = [];
    const base = { get read() { return read; }, set read(value) { sets.push(value); read = value; } };

    for (const target of [base, Object.create(base)]) {
      const own = Object.getOwnPropertyDescriptor(target, "read");
      const before = target.read;
      const spy = vi.spyOn(target, "read").mockReturnValue("spied");
      expect(target.read()).toBe("spied");
      expect(vi.spyOn(target, "read")).toBe(spy);

      vi.restoreAllMocks();

      expect(target.read).toBe(before);
      expect(Object.getOwnPropertyDescriptor(target, "read")).toEqual(own);
      expect(spy).toHaveBeenCalledTimes(1);
    }
    expect(sets).toEqual([]);
  });

  test("a vi.fn that is spied on stays the mock it is", () => {
    const bare = vi.fn(() => "bare");
    const holder = { bare };

    expect(vi.spyOn(holder, "bare")).toBe(bare);

    vi.restoreAllMocks();

    expect(holder.bare).toBe(bare);
  });

  // The bulk members do not reach what the engine's own mock and spyOn make, so
  // vi.spyOn puts a spy around it that they do reach.
  test.each([
    ["spyOn", (target) => spyOn(target, "read")],
    ["mock", (target) => { target.read = mock(target.read); return target.read; }],
  ])("the engine's %s that is spied on gets a spy", (_, replace) => {
    const target = { read: () => "real" };
    const own = replace(target);
    const spy = vi.spyOn(target, "read").mockReturnValue("spied");
    expect(spy).not.toBe(own);
    target.read();

    vi.clearAllMocks();
    expect(spy).toHaveBeenCalledTimes(0);

    vi.resetAllMocks();
    expect(target.read()).toBe("real");

    vi.restoreAllMocks();
    expect(target.read).toBe(own);
  });

  test("vi.spyOn reads the method once", () => {
    let reads = 0;
    const target = {
      get read() { reads++; return () => "real"; },
      set read(value) { Object.defineProperty(target, "read", { value, configurable: true, writable: true }); },
    };

    vi.spyOn(target, "read");

    expect(reads).toBe(1);
    vi.restoreAllMocks();
  });

  test("restoreAllMocks restores a spy once", () => {
    let restores = 0;
    const target = new Proxy({ read: () => "real" }, {
      defineProperty(object, key, descriptor) {
        restores++;
        return Reflect.defineProperty(object, key, descriptor);
      },
    });
    const spy = vi.spyOn(target, "read").mockReturnValue("spied");
    restores = 0;
    vi.restoreAllMocks();
    expect(restores).toBe(1);

    target.read = () => "replaced since";
    restores = 0;
    vi.restoreAllMocks();
    expect(restores).toBe(0);
    expect(target.read()).toBe("replaced since");

    // A method spied on again is one more spy to restore.
    expect(vi.spyOn(target, "read")).not.toBe(spy);
    vi.restoreAllMocks();
    expect(vi.isMockFunction(target.read)).toBe(false);
    expect(target.read()).toBe("replaced since");
  });

  test("restoreAllMocks restores spies in the order they were made", () => {
    const target = { read: () => "real" };
    vi.spyOn(target, "read").mockRestore();
    const replacement = () => "replaced";
    target.read = replacement;
    vi.spyOn(target, "read");

    vi.restoreAllMocks();

    expect(target.read).toBe(replacement);
  });

  test("clearAllMocks still reaches a restored spy", () => {
    const target = { read: () => "real" };
    const spy = vi.spyOn(target, "read").mockReturnValue("spied");
    target.read();
    vi.restoreAllMocks();
    expect(spy).toHaveBeenCalledTimes(1);

    vi.clearAllMocks();

    expect(spy).toHaveBeenCalledTimes(0);
    expect(spy()).toBe("spied");
  });

  test("resetAllMocks still reaches a restored spy", () => {
    const target = { read: () => "real" };
    const spy = vi.spyOn(target, "read").mockReturnValue("spied");
    vi.restoreAllMocks();
    expect(spy()).toBe("spied");

    vi.resetAllMocks();

    expect(spy).toHaveBeenCalledTimes(0);
    expect(spy()).toBe("real");
    expect(target.read()).toBe("real");
  });

  test("a direct mockRestore also clears the recorded calls", () => {
    const target = { read: () => "real" };
    const spy = vi.spyOn(target, "read").mockReturnValue("spied");

    target.read();
    expect(spy).toHaveBeenCalledTimes(1);

    // Unlike vi.restoreAllMocks, the per-spy member resets the mock as well.
    spy.mockRestore();

    expect(target.read()).toBe("real");
    expect(spy).toHaveBeenCalledTimes(0);
  });

  test("a direct mockRestore on a bare mock keeps its implementation", () => {
    const fn = vi.fn(() => "impl");
    fn();

    fn.mockRestore();

    expect(fn).toHaveBeenCalledTimes(0);
    expect(fn()).toBe("impl");
  });

  test("restoreAllMocks leaves bare mocks alone", () => {
    const fn = vi.fn(() => "still here");
    fn("recorded");

    vi.restoreAllMocks();

    expect(fn()).toBe("still here");
    // Only spies are restored; a vi.fn mock keeps its calls too.
    expect(fn).toHaveBeenCalledWith("recorded");
  });

  test("the registry spans every mock created through vi", () => {
    const first = vi.fn();
    const second = vi.fn();
    first("a");
    second("b");

    vi.clearAllMocks();

    expect(first).toHaveBeenCalledTimes(0);
    expect(second).toHaveBeenCalledTimes(0);
  });
});
