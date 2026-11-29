/*---
description: Headers.prototype.append
features: [fetch]
---*/

describe("Headers.prototype.append", () => {
  test("combines a repeated name's values", () => {
    const h = new Headers({ "X-One": "1" });
    h.append("x-one", " 2 ");
    expect(h.get("x-one")).toBe("1, 2");
  });

  test("converts its value before it checks the name", () => {
    const h = new Headers();
    expect(() => h.append("bad name", { toString() { throw new RangeError("value"); } })).toThrow(RangeError);
  });

  test("throws TypeError for a value that is not a ByteString", () => {
    const h = new Headers();
    expect(() => h.append("x-one", "\u0100")).toThrow(TypeError);
  });
});
