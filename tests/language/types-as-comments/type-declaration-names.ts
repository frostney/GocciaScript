/*---
description: A type alias or an interface may be named as or from, on the keyword's line only
features: [types-as-comments]
---*/

// `export` is only valid at module scope, so the exported forms are declared
// here rather than inside their tests.
export interface from { a: number }

const afterExportedInterfaceNamedFrom = 1;

export interface as { a: number }

const afterExportedInterfaceNamedAs = 2;

describe("declarations named as or from", () => {
  test("a type alias may be named from", () => {
    const from = 1;
    type from = string;
    expect(from).toBe(1);
  });

  test("a type alias may be named as", () => {
    const as = 2;
    type as = string;
    expect(as).toBe(2);
  });

  test("an interface may be named from", () => {
    const from = 3;
    interface from { a: number }
    expect(from).toBe(3);
  });

  test("an interface may be named as", () => {
    const as = 4;
    interface as { a: number }
    expect(as).toBe(4);
  });

  test("an exported interface may be named from", () => {
    expect(afterExportedInterfaceNamedFrom).toBe(1);
  });

  test("an exported interface may be named as", () => {
    expect(afterExportedInterfaceNamedAs).toBe(2);
  });
});

describe("type before a line break, then a word that can name a declaration", () => {
  test("from on the next line is assigned, not taken as an alias's name", () => {
    const type = 1;
    let from = 3;
    type
    from = 4;
    expect(from).toBe(4);
  });

  test("as on the next line is assigned, not taken as an alias's name", () => {
    const type = 1;
    let as = 3;
    type
    as = 4;
    expect(as).toBe(4);
  });

  test("with a ; after it, type is read and the next line is a statement of its own", () => {
    const type = 1;
    let seen = 0;
    type;
    seen = type;
    expect(seen).toBe(1);
  });

  test("let on the next line starts a declaration of its own", () => {
    const type = 1;
    type
    let after = 2;
    expect(after).toBe(2);
  });
});

describe("as or from before type parameters", () => {
  test("a generic type alias may be named as", () => {
    const as = 5;
    type as<T> = T[];
    expect(as).toBe(5);
  });

  test("a generic interface may be named from", () => {
    const from = 6;
    interface from<T> extends Array<T> { a: T }
    expect(from).toBe(6);
  });

  test("an alias's type parameters may close in the token that holds its =", () => {
    const as = 7;
    type as<T extends Array<string>>= T;
    expect(as).toBe(7);
  });

  test("type as, then a generic function type, asserts a variable named type", () => {
    const type = 1;
    let calls = 0;
    const count = () => { calls += 1; };
    type as <T>(a: T) => T, count();
    expect(calls).toBe(1);
  });
});
