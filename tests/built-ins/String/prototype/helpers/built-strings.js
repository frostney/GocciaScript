// One text spelled two ways, for the tests of substrings. A string built by
// concatenation keeps its characters in a growable buffer once it reaches 256
// code units, and a substring of it at least 32 code units long is a copy of
// those characters; the same text read back from its code units is a flat
// string, whose long substrings share its characters instead.

// Nine code units: ASCII, a character outside the Basic Multilingual Plane
// (a surrogate pair) and an unpaired high and low surrogate.
const UNIT = "ab\u{1F600}c\uD800d\uDC00e";
const UNITS = 40;

export const TEXT_LENGTH = UNIT.length * UNITS;

// the text by concatenation, one unit at a time, after an optional prefix
export const builtText = (prefix = "") => {
  let text = prefix;
  for (const _ of Array.from({ length: UNITS })) text += UNIT;
  return text;
};

// the same text as a flat string, joined from its code units
export const flatText = (prefix = "") => builtText(prefix).split("").join("");
