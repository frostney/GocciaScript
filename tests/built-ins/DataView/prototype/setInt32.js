/*---
description: DataView.prototype.setInt32
features: [DataView]
---*/

describe("DataView.prototype.setInt32", () => {
  test("writes signed 32-bit bytes in both byte orders and returns undefined", () => {
    const buffer = new ArrayBuffer(8);
    const view = new DataView(buffer);
    const bytes = new Uint8Array(buffer);

    expect(view.setInt32(0, -2147483647)).toBeUndefined();
    expect(view.setInt32(4, -2147483647, true)).toBeUndefined();
    expect(bytes[0]).toBe(0x80);
    expect(bytes[1]).toBe(0x00);
    expect(bytes[2]).toBe(0x00);
    expect(bytes[3]).toBe(0x01);
    expect(bytes[4]).toBe(0x01);
    expect(bytes[5]).toBe(0x00);
    expect(bytes[6]).toBe(0x00);
    expect(bytes[7]).toBe(0x80);
  });

  test("converts powers of two at and beyond 2^32 modulo 2^32", () => {
    const view = new DataView(new ArrayBuffer(4));
    const cases = [
      [2 ** 32, 0],
      [-(2 ** 32), 0],
      [2 ** 53, 0],
      [-(2 ** 53), 0],
      [2 ** 53 + 2, 2],
      [-(2 ** 53) - 2, -2],
      [2 ** 63, 0],
      [-(2 ** 63), 0],
      [2 ** 63 + 2048, 2048],
      [-(2 ** 63) - 4096, -4096],
      [2 ** 64, 0],
      [-(2 ** 64), 0],
      [Infinity, 0],
      [-Infinity, 0],
      [NaN, 0],
    ];
    for (const [input, expected] of cases) {
      view.setInt32(0, input);
      expect(view.getInt32(0)).toBe(expected);
    }
  });
});
