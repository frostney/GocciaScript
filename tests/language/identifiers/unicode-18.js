/*---
description: Characters Unicode 18.0.0 adds are identifiers, written raw or as escapes
features: [unicode-identifiers]
---*/

// U+A7DD LATIN CAPITAL LETTER CLOSED OMEGA (ID_Start), U+18E00 JURCHEN CHARACTER (ID_Start),
// U+1ADE COMBINING GRAVE-DOT (ID_Continue, not ID_Start): all new in 18.0.0

test("an escaped and a raw spelling of a new letter name one binding", () => {
  const \u{A7DD} = 1;
  const \u{18E00} = 2;
  expect(꟝).toBe(1);
  expect(𘸀).toBe(2);
});

test("a new combining mark continues an identifier, raw and escaped", () => {
  const a\u{1ADE} = 3;
  expect(a᫞).toBe(3);
});
