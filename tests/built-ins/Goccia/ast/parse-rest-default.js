/*---
description: goccia:ast's parse refuses a rest element or rest property written with an initializer, at the rest element
features: [Goccia, experimental-ast]
---*/

// ES2026 13.15.5: neither AssignmentRestElement nor AssignmentRestProperty has
// an Initializer, whatever its target is (#2710).

import { parse } from "goccia:ast";

const messageOf = (source) => {
  try {
    parse(source, { fileName: "t.js" });
  } catch (error) {
    expect(error instanceof SyntaxError).toBe(true);
    return error.message;
  }
  return "parsed";
};

const restDefault = (line, column) =>
  `Rest element may not have a default initializer (${line}:${column})`;

describe("ast.parse rest elements with an initializer", () => {
  test("an array rest element whose target is a member, a name or a pattern", () => {
    expect(messageOf("let o = {};\n[...o.x = 1] = [];\n")).toBe(restDefault(2, 2));
    expect(messageOf('let o = {};\n[...o["x"] = 1] = [];\n')).toBe(restDefault(2, 2));
    expect(messageOf("let r;\n[...r = 1] = [];\n")).toBe(restDefault(2, 2));
    expect(messageOf("let r;\n[...[r] = []] = [];\n")).toBe(restDefault(2, 2));
    expect(messageOf("let o = {};\n[[...o.x = 1]] = [[]];\n")).toBe(restDefault(2, 3));
  });

  test("an array rest element in a for-of head", () => {
    expect(messageOf("let o = {};\nfor ([...o.x = 1] of [[]]) {}\n")).toBe(restDefault(2, 7));
  });

  test("an object rest property whose target is a member or a name", () => {
    expect(messageOf("let o = {};\n({ ...o.x = 1 } = {});\n")).toBe(restDefault(2, 4));
    expect(messageOf("let r;\n({ ...r = 1 } = {});\n")).toBe(restDefault(2, 4));
    expect(messageOf("let o = {};\n({ a: { ...o.x = 1 } } = { a: {} });\n")).toBe(restDefault(2, 9));
  });

  test("a private member target", () => {
    expect(messageOf("class C {\n  #x;\n  m() {\n    [...this.#x = 1] = [];\n  }\n}\n")).toBe(restDefault(4, 6));
    expect(messageOf("class C {\n  #x;\n  m() {\n    ({ ...this.#x = 1 } = {});\n  }\n}\n")).toBe(restDefault(4, 8));
  });

  test("a rest element without an initializer still parses", () => {
    expect(messageOf("let o = {};\n[...o.x] = [];\n")).toBe("parsed");
    expect(messageOf("let r;\n({ ...r } = { a: 1 });\n")).toBe("parsed");
    expect(messageOf("let a;\n[...[a = 1]] = [];\n")).toBe("parsed");
    expect(messageOf("class C {\n  #x;\n  m() {\n    [...this.#x] = [];\n  }\n}\n")).toBe("parsed");
  });
});
