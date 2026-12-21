/*---
description: String.prototype.substring works correctly
features: [String.prototype.substring]
---*/

import { builtText, flatText, TEXT_LENGTH } from "./helpers/built-strings.js";

describe("String.prototype.substring", () => {
  test("extracts with start and end", () => {
    expect("hello world".substring(0, 5)).toBe("hello");
    expect("hello world".substring(6)).toBe("world");
    expect("hello world".substring(0)).toBe("hello world");
  });

  test("swaps start and end when start > end", () => {
    expect("hello".substring(3, 1)).toBe("el");
  });

  test("negative values treated as 0", () => {
    expect("hello".substring(-3)).toBe("hello");
    expect("hello".substring(-3, 3)).toBe("hel");
  });

  test("NaN and infinities are normalized before clamping", () => {
    expect("hello".substring(NaN, 2)).toBe("he");
    expect("hello".substring(1, NaN)).toBe("h");
    expect("hello".substring(Infinity)).toBe("");
    expect("hello".substring(-Infinity, 2)).toBe("he");
  });

  test("values beyond length clamped", () => {
    expect("hello".substring(0, 100)).toBe("hello");
    expect("hello".substring(100)).toBe("");
  });

  test("empty string", () => {
    expect("".substring(0)).toBe("");
    expect("".substring(0, 0)).toBe("");
  });
});

describe("String.prototype.substring of a string built by concatenation", () => {
  const built = builtText();
  const flat = flatText();

  test("a substring of 31 code units equals the flat string's", () => {
    expect(built.substring(33, 2)).toBe(flat.substring(2, 33));
  });

  test("a substring of 32 code units equals the flat string's", () => {
    const part = built.substring(34, 2);
    expect(part.length).toBe(32);
    expect(part).toBe(flat.substring(2, 34));
  });

  test("a long substring equals the flat string's", () => {
    expect(built.substring(1)).toBe(flat.substring(1));
    expect(built.substring(1).length).toBe(TEXT_LENGTH - 1);
  });
});
