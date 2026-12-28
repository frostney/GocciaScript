/*---
description: BigInt.prototype.toString
features: [bigint]
---*/

test("converts primitive and boxed BigInts to decimal strings", () => {
  expect((42n).toString()).toBe("42");
  expect((-42n).toString()).toBe("-42");
  expect((0n).toString()).toBe("0");
  expect(Object(42n).toString()).toBe("42");
});

test("converts using the requested radix", () => {
  expect((255n).toString(16)).toBe("ff");
  expect((10n).toString(2)).toBe("1010");
  expect((8n).toString(8)).toBe("10");
});

test("rejects non-finite radices", () => {
  expect(() => (5n).toString(Infinity)).toThrow(RangeError);
  expect(() => (5n).toString(NaN)).toThrow(RangeError);
});

describe("long numbers", () => {
  const DIGITS = "0123456789abcdefghijklmnopqrstuvwxyz";
  const radixes = Array.from({ length: 35 }, (_, i) => i + 2);
  // limbs of 32 bits, their borders on both sides and rows of zeros between
  const values = [1n, 31n, 32n, 33n, 63n, 64n, 65n, 512n, 1000n].flatMap((bits) =>
    [1n << bits, (1n << bits) - 1n, (1n << bits) + 1n, (0x9e3779b97f4a7c15f39cc0605cedc835n << bits) / 3n]);
  const digitByDigit = (value, radix) => {
    let text = "";
    let rest = value;
    const step = () => {
      text = DIGITS[Number(rest % BigInt(radix))] + text;
      rest /= BigInt(radix);
    };
    for (const _ of Array(value.toString(2).length)) if (rest > 0n) step();
    return text;
  };

  test("have the digits a division for each one gives, in every radix", () => {
    for (const radix of radixes)
      for (const value of values) {
        const text = digitByDigit(value, radix);
        expect(value.toString(radix)).toBe(text);
        expect((-value).toString(radix)).toBe("-" + text);
      }
  });

  test("are read back from their text", () => {
    for (const value of values) {
      expect(BigInt(value.toString())).toBe(value);
      expect(BigInt((-value).toString())).toBe(-value);
      expect(BigInt("0x" + value.toString(16).toUpperCase())).toBe(value);
      expect(BigInt("0o" + value.toString(8))).toBe(value);
      expect(BigInt("0b" + value.toString(2))).toBe(value);
    }
  });

  test("keep every digit past the length where the conversion splits them", () => {
    const text = "9".repeat(4000) + "0".repeat(5000) + "1234567890".repeat(200);
    expect(BigInt(text).toString()).toBe(text);
    expect(BigInt("000" + text)).toBe(BigInt(text));
    expect(10n ** 11000n).toBe(BigInt("1" + "0".repeat(11000)));
  });
});
