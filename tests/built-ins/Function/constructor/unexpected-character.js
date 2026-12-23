/*---
description: Function constructor - a lexer error names the whole character it refuses
features: [Function, unsafe-function-constructor]
---*/

// The message of the SyntaxError new Function(body) throws
const messageOf = (body) => {
  let caught = null;
  try {
    new Function(body);
  } catch (error) {
    caught = error;
  }
  expect(caught instanceof SyntaxError).toBe(true);
  return caught.message;
};

describe("Function constructor names the character its lexer refuses", () => {
  test("names U+00A9, a Latin-1 character", () => {
    expect(messageOf("const a = 1 \u00A9")).toBe("Unexpected character: \u00A9");
  });

  test("names U+2603, a character of the Basic Multilingual Plane above Latin-1", () => {
    expect(messageOf("const a = 1 \u2603")).toBe("Unexpected character: \u2603");
  });

  test("names U+1F600, a surrogate pair outside the Basic Multilingual Plane", () => {
    expect(messageOf("const a = 1 \u{1F600}")).toBe("Unexpected character: \u{1F600}");
  });

  test("names a character outside the Basic Multilingual Plane that starts a statement", () => {
    expect(messageOf("\u{1F600} = 1")).toBe("Unexpected character: \u{1F600}");
  });

  test("names a character outside the Basic Multilingual Plane that ends an identifier", () => {
    expect(messageOf("const a\u{1F600}b = 1")).toBe("Unexpected character: \u{1F600}");
  });

  test("names a character outside the Basic Multilingual Plane right after a number", () => {
    expect(messageOf("const a = 1\u{1F600}")).toBe("Unexpected character: \u{1F600}");
  });

  test("names a character outside the Basic Multilingual Plane in a template substitution", () => {
    expect(messageOf("`x${\u{1F600}}`")).toBe("Unexpected character: \u{1F600}");
  });

  test("names a character outside the Basic Multilingual Plane after regular expression flags", () => {
    expect(messageOf("/a/g\u{1F600}")).toBe("Unexpected character: \u{1F600}");
  });

  test("names an unpaired high surrogate by its code point", () => {
    expect(messageOf("const a = 1 \uD83D")).toBe("Unexpected character: U+D83D");
  });

  test("names an unpaired low surrogate by its code point", () => {
    expect(messageOf("const a = 1 \uDE00")).toBe("Unexpected character: U+DE00");
  });

  test("names U+FFFD in the source as itself", () => {
    expect(messageOf("const a = 1 \uFFFD")).toBe("Unexpected character: \uFFFD");
  });

  test("names a combining mark that starts a token as itself", () => {
    expect(messageOf("const a = 1 \u0301")).toBe("Unexpected character: \u0301");
  });

  test("names the # of a private name that a character outside the Basic Multilingual Plane cannot start", () => {
    expect(messageOf("class A { #\u{1F600} = 1 }")).toBe("Unexpected character: #");
  });

  test("reads a character outside the Basic Multilingual Plane that can start an identifier as one", () => {
    expect(new Function("const \u{20BB7} = 1; return \u{20BB7};")()).toBe(1);
  });
});
