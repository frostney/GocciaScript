/*---
description: String.prototype.slice works correctly
features: [String.prototype.slice]
---*/

import { builtText, flatText, TEXT_LENGTH } from "./helpers/built-strings.js";

describe("String.prototype.slice", () => {
  test("extracts with start and end", () => {
    expect("hello world".slice(0, 5)).toBe("hello");
    expect("hello world".slice(6)).toBe("world");
  });

  test("negative start counts from end", () => {
    expect("hello world".slice(-5)).toBe("world");
  });

  test("negative start and end", () => {
    expect("hello world".slice(-5, -1)).toBe("worl");
  });

  test("start >= end returns empty string", () => {
    expect("hello".slice(3, 1)).toBe("");
    expect("hello".slice(5, 5)).toBe("");
  });

  test("no arguments returns full string", () => {
    expect("hello".slice()).toBe("hello");
  });

  test("start beyond length returns empty string", () => {
    expect("hello".slice(100)).toBe("");
  });

  test("negative start beyond length starts from 0", () => {
    expect("hello".slice(-100)).toBe("hello");
  });

  test("end beyond length clamps to length", () => {
    expect("hello".slice(0, 100)).toBe("hello");
  });

  test("empty string", () => {
    expect("".slice(0)).toBe("");
    expect("".slice(0, 5)).toBe("");
  });

  test("has correct name and length", () => {
    expect(String.prototype.slice.name).toBe("slice");
    expect(String.prototype.slice.length).toBe(2);
    expect(Object.getOwnPropertyDescriptor(String.prototype.slice, "name")).not.toBe(undefined);
    expect(Object.getOwnPropertyDescriptor(String.prototype.slice, "length")).not.toBe(undefined);
  });
});

describe("String.prototype.slice of a string built by concatenation", () => {
  const built = builtText();
  const flat = flatText();

  test("an empty slice is the empty string", () => {
    expect(built.slice(7, 7)).toBe("");
  });

  test("a slice of one code unit is that code unit", () => {
    expect(built.slice(4, 5)).toBe("c");
  });

  test("a slice of 31 code units equals the flat string's", () => {
    const part = built.slice(1, 32);
    expect(part.length).toBe(31);
    expect(part).toBe(flat.slice(1, 32));
  });

  test("a slice of 32 code units equals the flat string's", () => {
    const part = built.slice(1, 33);
    expect(part.length).toBe(32);
    expect(part).toBe(flat.slice(1, 33));
  });

  test("a long slice equals the flat string's", () => {
    const part = built.slice(9, TEXT_LENGTH - 9);
    expect(part.length).toBe(TEXT_LENGTH - 18);
    expect(part).toBe(flat.slice(9, TEXT_LENGTH - 9));
  });

  test("the whole string is the same text", () => {
    expect(built.slice(0)).toBe(flat);
  });

  test("a slice keeps a surrogate pair and the unpaired surrogates", () => {
    const part = built.slice(2, 34);
    expect(part.codePointAt(0)).toBe(0x1f600);
    expect(part.charCodeAt(3)).toBe(0xd800);
    expect(part.charCodeAt(5)).toBe(0xdc00);
  });

  test("a slice that starts inside a surrogate pair begins with its low surrogate", () => {
    const part = built.slice(3, 35);
    expect(part.charCodeAt(0)).toBe(0xde00);
    expect(part).toBe(flat.slice(3, 35));
  });

  test("the string is unchanged after its slices", () => {
    built.slice(1, 33);
    built.slice(9, TEXT_LENGTH - 9);
    expect(built).toBe(flat);
  });
});
