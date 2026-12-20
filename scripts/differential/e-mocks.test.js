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
  test("asymmetric matcher inside toHaveBeenCalledWith", () => {
    const m = vi.fn();
    m({ id: "abc", n: 7 });
    expect(m).toHaveBeenCalledWith(expect.objectContaining({ id: expect.any(String) }));
  });
  test("toMatchObject does not match a mock function by its own key", () => {
    const m = vi.fn();
    m.x = 1;
    expect(m).not.toMatchObject({ x: 1 });
    expect(m).toMatchObject({});
  });
  test("toMatchObject does not match a spy by its own key", () => {
    const o = { f: () => "orig" };
    const s = vi.spyOn(o, "f");
    s.x = 1;
    expect(s).not.toMatchObject({ x: 1 });
  });
  test("toMatchObject matches an expected mock function only with itself", () => {
    const m = vi.fn();
    expect(m).toMatchObject(m);
    expect({ m, other: 1 }).toMatchObject({ m });
    expect({ m }).not.toMatchObject({ m: vi.fn() });
  });
});
