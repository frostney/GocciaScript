/*---
description: ToNumber conversion via unary + operator
features: [type-coercion, unary-plus]
---*/

describe('String to Number Conversion', () => {
  test('empty string converts to 0', () => {
    expect(+"").toBe(0);
  });

  test('whitespace-only string converts to 0', () => {
    expect(+"  ").toBe(0);
  });

  test('leading/trailing whitespace is trimmed', () => {
    expect(+"  42  ").toBe(42);
  });

  test('Infinity string converts to Infinity', () => {
    expect(+"Infinity").toBe(Infinity);
  });

  test('-Infinity string converts to -Infinity', () => {
    expect(+"-Infinity").toBe(-Infinity);
  });

  test('hex string converts to number', () => {
    expect(+"0xFF").toBe(255);
    expect(+"0x10").toBe(16);
  });

  test('non-numeric string converts to NaN', () => {
    expect(Number.isNaN(+"abc")).toBe(true);
  });

  test('a decimal string whose exponent past 1,000,000 is cancelled by its digits keeps its value', () => {
    const zeros = "0".repeat(1000001);
    expect(+("0." + zeros + "1e1000001")).toBe(0.1);
    expect(+("1" + zeros + "e-1000001")).toBe(1);
  });

  test('empty array converts to 0', () => {
    const arr = [];
    expect(+arr).toBe(0);
  });

  test('single element array converts to that element', () => {
    const arr = [42];
    expect(+arr).toBe(42);
  });
});
