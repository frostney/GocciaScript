/*---
description: >
  ASI next to a token that spans lines. A template literal with a line break
  or a string with a line continuation starts on one line and ends on a later
  one; a line terminator separates it from the next token only when one comes
  after the line it ends on.
features: [automatic-semicolon-insertion]
---*/

// ES2026 §12.10.1: rule 1 inserts a semicolon before an offending token that a
// LineTerminator separates from the token before it, and the restricted
// productions forbid one at their [no LineTerminator here]. The line breaks
// inside the tokens below are part of the tokens, not between them.
describe("ASI next to a token that spans lines", () => {
  test("a template ending a line, then ++ on the next line, ends the statement", () => {
    let x = 1
    const a = `A
B`
    ++x
    expect(a).toBe("A\nB");
    expect(x).toBe(2);
  });

  test("a string with a line continuation ending a line, then ++ on the next line, ends the statement", () => {
    let x = 1
    const a = "A\
B"
    ++x
    expect(a).toBe("AB");
    expect(x).toBe(2);
  });

  test("a template ending a line, then ( on the next line, is called", () => {
    expect(() => {
      const a = `A
B`
      (1)
      return a
    }).toThrow(TypeError);
  });

  test("a template ending a line, then [ on the next line, is indexed", () => {
    const a = `A
B`
    [0]
    expect(a).toBe("A");
  });

  test("a template ending a line, then a template on the next line, is a tagged template", () => {
    expect(() => {
      const a = `A
B`
      `C`
      return a
    }).toThrow(TypeError);
  });

  test("a template ending a line, then / on the next line, is a division", () => {
    const g = 2, i = 1
    const a = `8
`
    /g/i
    expect(a).toBe(4);
  });

  test("a template ending a line, then in on the next line, continues the expression", () => {
    const a = `x
`
    in { "x\n": 1 }
    expect(a).toBe(true);
  });

  test("a string with a line continuation ending a line, then instanceof on the next line, continues the expression", () => {
    const a = "A\
B"
    instanceof String
    expect(a).toBe(false);
  });

  test("an identifier ending a line, then a template that spans lines, is a tagged template", () => {
    const tag = (strings) => strings.raw.join("|")
    const v = tag
`A
B`
    expect(v).toBe("A\nB");
  });

  test("a class field named by a string with a line continuation is ended by a line break before a method", () => {
    class C {
      "A\
B"
      m() { return 2 }
    }
    expect(Object.keys(new C())).toEqual(["AB"]);
    expect(new C().m()).toBe(2);
  });

  test("a class field initialized with a template that spans lines is ended by a line break before a method", () => {
    class C {
      a = `A
B`
      m() { return 2 }
    }
    expect(new C().a).toBe("A\nB");
    expect(new C().m()).toBe(2);
  });

  test("a static modifier followed by a line break applies to a method named by a string with a line continuation", () => {
    class C {
      static
      "A\
B"() { return 1 }
    }
    expect(C.AB()).toBe(1);
  });

  test("async followed by a line break before a method named by a string with a line continuation is a field", () => {
    class C {
      async
      "A\
B"() { return 1 }
    }
    expect(Object.keys(new C())).toEqual(["async"]);
    expect(typeof C.prototype.AB).toBe("function");
  });
});
