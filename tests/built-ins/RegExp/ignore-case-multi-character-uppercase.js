/*---
description: >
  With i and without u or v, a character whose uppercase is more than one
  character stands for itself (ES2026 §22.2.2.7.3 Canonicalize)
features: [RegExp]
---*/

const codeUnits = Array.from({ length: 0x10000 }, (_, codeUnit) => codeUnit);

const multiCharacterUppercase = codeUnits.filter(
  (codeUnit) => String.fromCharCode(codeUnit).toUpperCase().length > 1,
);

const escapeOf = (codeUnit) => `\\u${codeUnit.toString(16).padStart(4, "0")}`;

// The small letters with iota subscript and their capitals: each pair's simple
// case mappings point at each other, and both uppercase to two characters.
const iotaSubscriptPairs = [
  ...[0x1f80, 0x1f90, 0x1fa0].flatMap((first) =>
    Array.from({ length: 8 }, (_, index) => [first + index, first + index + 8]),
  ),
  [0x1fb3, 0x1fbc],
  [0x1fc3, 0x1fcc],
  [0x1ff3, 0x1ffc],
];

test("a letter with iota subscript does not match its capital", () => {
  expect(/\u1f80/i.test("\u1f88")).toBe(false);
  expect(/[\u1f80]/i.test("\u1f88")).toBe(false);
  expect(/\u1f88/i.test("\u1f80")).toBe(false);
  expect(/[\u1f88]/i.test("\u1f80")).toBe(false);
  expect(/[^\u1f80]/i.test("\u1f88")).toBe(true);
  expect(/[\u1f80-\u1f87]/i.test("\u1f88")).toBe(false);
  expect(/(\u1f80)\1/i.test("\u1f80\u1f88")).toBe(false);
  expect(/a\u1f80b/i.test("A\u1f88B")).toBe(false);
  expect(/a\u1f80b/i.test("A\u1f80B")).toBe(true);
});

test("each character whose uppercase is more than one character matches only itself", () => {
  expect(multiCharacterUppercase.length).toBe(102);
  const everyCodeUnit = codeUnits.map((codeUnit) => String.fromCharCode(codeUnit)).join("");
  const matchesOf = (source) =>
    [...everyCodeUnit.matchAll(new RegExp(source, "gi"))].map((match) => match.index);

  multiCharacterUppercase.forEach((codeUnit) => {
    expect(matchesOf(escapeOf(codeUnit))).toEqual([codeUnit]);
    expect(matchesOf(`[${escapeOf(codeUnit)}]`)).toEqual([codeUnit]);
  });
  expect(matchesOf(`[${multiCharacterUppercase.map(escapeOf).join("")}]`)).toEqual(
    multiCharacterUppercase,
  );
});

test("with u or v, a letter with iota subscript matches its capital", () => {
  expect(iotaSubscriptPairs.length).toBe(27);
  iotaSubscriptPairs.forEach(([small, capital]) => {
    ["iu", "iv"].forEach((flags) => {
      [[small, capital], [capital, small]].forEach(([pattern, input]) => {
        const text = String.fromCharCode(input);
        expect(new RegExp(escapeOf(pattern), flags).test(text)).toBe(true);
        expect(new RegExp(`[${escapeOf(pattern)}]`, flags).test(text)).toBe(true);
      });
    });
  });
});
