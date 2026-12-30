import { pattern } from "./helpers/built-strings.js";

describe('String.prototype.padEnd', () => {
  test('pads string to target length with spaces by default', () => {
    expect('abc'.padEnd(6)).toBe('abc   ');
  });

  test('pads string with custom pad string', () => {
    expect('abc'.padEnd(6, '0')).toBe('abc000');
  });

  test('returns original string if already at target length', () => {
    expect('abc'.padEnd(3)).toBe('abc');
  });

  test('returns original string if longer than target length', () => {
    expect('abcdef'.padEnd(3)).toBe('abcdef');
  });

  test('truncates pad string to fit exactly', () => {
    expect('abc'.padEnd(8, '12')).toBe('abc12121');
  });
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
  expect(text.padEnd(target, fill) === text + filler).toBe(true);
});

test("padEnd takes a filler that is not a string, and the string itself", () => {
  expect("a".padEnd(4, 12)).toBe("a121");
  const text = "abc";
  expect(text.padEnd(7, text)).toBe("abcabca");
});
