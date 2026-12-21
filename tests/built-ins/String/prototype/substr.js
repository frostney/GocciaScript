/*---
description: String.prototype.substr works correctly
features: [String.prototype.substr]
---*/

import { builtText, flatText, TEXT_LENGTH } from "./helpers/built-strings.js";

describe("String.prototype.substr", () => {
  test("extracts a length from a start", () => {
    expect("hello world".substr(6, 5)).toBe("world");
    expect("hello world".substr(6)).toBe("world");
  });

  test("a negative start counts from the end", () => {
    expect("hello world".substr(-5, 3)).toBe("wor");
  });

  test("a length past the end stops at the end", () => {
    expect("hello".substr(3, 100)).toBe("lo");
  });

  test("a length of zero or less is the empty string", () => {
    expect("hello".substr(1, 0)).toBe("");
    expect("hello".substr(1, -2)).toBe("");
  });
});

describe("String.prototype.substr of a string built by concatenation", () => {
  const built = builtText();
  const flat = flatText();

  test("31 code units equal the flat string's", () => {
    expect(built.substr(2, 31)).toBe(flat.substr(2, 31));
  });

  test("32 code units equal the flat string's", () => {
    const part = built.substr(2, 32);
    expect(part.length).toBe(32);
    expect(part).toBe(flat.substr(2, 32));
  });

  test("the rest of the string equals the flat string's", () => {
    expect(built.substr(-(TEXT_LENGTH - 1))).toBe(flat.slice(1));
  });
});
