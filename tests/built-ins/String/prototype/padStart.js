import { pattern } from "./helpers/built-strings.js";

describe('String.prototype.padStart', () => {
  test('pads string to target length with spaces by default', () => {
    expect('abc'.padStart(6)).toBe('   abc');
  });

  test('pads string with custom pad string', () => {
    expect('abc'.padStart(6, '0')).toBe('000abc');
  });

  test('returns original string if already at target length', () => {
    expect('abc'.padStart(3)).toBe('abc');
  });

  test('returns original string if longer than target length', () => {
    expect('abcdef'.padStart(3)).toBe('abcdef');
  });

  test('truncates pad string to fit exactly', () => {
    expect('abc'.padStart(8, '12')).toBe('12121abc');
  });

  test('handles empty pad string', () => {
    expect('abc'.padStart(6, '')).toBe('abc');
  });
});

test("padStart does not coerce the filler when there is nothing to pad (22.1.3.17.1)", () => {
  let calls = 0;
  const fill = { toString() { calls++; return "x"; } };
  expect("abc".padStart(2, fill)).toBe("abc");
  expect("abc".padEnd(3, fill)).toBe("abc");
  expect(calls).toBe(0);
  expect("abc".padStart(5, fill)).toBe("xxabc");
  expect(calls).toBe(1);
});

// built in pieces: lengths around the 65,536 code units of one, and the copies of what is written already
test.each([
  [1, 3, 200000],
  [3, 1, 65539],
  [100000, 7, 300001],
  [2, 70000, 200000],
  [70000, 70001, 200000],
  [5, 200000, 100000],
])("pads a string of %i code units with one of %i to %i", (length, fillLength, target) => {
  const text = pattern(length);
  const fill = pattern(fillLength).toLowerCase();
  const filler = Array.from({ length: target - length }, (_, i) => fill[i % fillLength]).join("");
  expect(text.padStart(target, fill) === filler + text).toBe(true);
});

test("padStart takes a filler that is not a string, and the string itself", () => {
  expect("a".padStart(4, 12)).toBe("121a");
  const text = "abc";
  expect(text.padStart(7, text)).toBe("abcaabc");
});
