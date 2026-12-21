/*---
description: A type alias is erased whole when its = follows its name or its type parameter list and a type follows the =
features: [types-as-comments]
---*/

// `export` is only valid at module scope, so the exported forms are declared
// here rather than inside their tests.
export type ExportedRows<T extends Array<number>>= T;

const afterExportedAliasClosedWithItsEquals = 1;

export type type = 1;

const afterExportedAliasNamedType = 2;

// `declare` modifies a declaration at module scope too.
declare type DeclaredId = number;

const afterDeclaredAlias = 3;

declare type DeclaredOnTwoLines
  = number;

const afterDeclaredAliasOnTwoLines = 4;

export declare type ExportedDeclaredBox<T>= T[];

const afterExportedDeclaredAlias = 5;

describe("a type alias whose = follows its name", () => {
  test("the = may touch the name and the type", () => {
    let ran = 0;
    type Id=number;
    ran = 1;

    expect(ran).toBe(1);
  });

  test("a comment may stand between the name and the =", () => {
    let ran = 0;
    type Id /* the name, then the = */ = number;
    ran = 1;

    expect(ran).toBe(1);
  });

  test("an alias may be named type", () => {
    let ran = 0;
    type type = 1;
    ran = 1;

    expect(ran).toBe(1);
  });

  test("an exported alias may be named type", () => {
    expect(afterExportedAliasNamedType).toBe(2);
  });

  test("the type may be on the line after the =", () => {
    let ran = 0;
    type Id =
      number;
    ran = 1;

    expect(ran).toBe(1);
  });

  test("an alias in a nested block is erased where it stands", () => {
    let ran = 0;
    {
      type Inner = string;
      ran = 1;
    }

    expect(ran).toBe(1);
  });
});

describe("a declared type alias", () => {
  test("it takes its = and its type", () => {
    expect(afterDeclaredAlias).toBe(3);
  });

  test("its = may start the next line", () => {
    expect(afterDeclaredAliasOnTwoLines).toBe(4);
  });

  test("an exported one's list may close in the token that holds its =", () => {
    expect(afterExportedDeclaredAlias).toBe(5);
  });
});

describe("a type alias whose = follows its type parameter list", () => {
  test("a >= closes the list and holds the alias's =", () => {
    let ran = 0;
    type Box<T>= T[];
    ran = 1;

    expect(ran).toBe(1);
  });

  test("a >>= closes two lists and holds the alias's =", () => {
    let ran = 0;
    type Rows<T extends Array<number>>= T;
    ran = 1;

    expect(ran).toBe(1);
  });

  test("a >>>= closes three lists and holds the alias's =", () => {
    let ran = 0;
    type Grid<T extends Array<Array<number>>>= T;
    ran = 1;

    expect(ran).toBe(1);
  });

  test("an exported alias's list may close in the token that holds its =", () => {
    expect(afterExportedAliasClosedWithItsEquals).toBe(1);
  });

  test("a >= inside the list closes a type argument list before a default's =", () => {
    let ran = 0;
    type WithDefault<T extends Array<number>= number[]> = T;
    ran = 1;

    expect(ran).toBe(1);
  });

  test("a << opens a type argument list and a generic function type's list", () => {
    let ran = 0;
    type Mapper<T extends Array<<V>(value: V) => V>> = T;
    ran = 1;

    expect(ran).toBe(1);
  });

  test("a default may be a generic function type", () => {
    let ran = 0;
    type Fn<F = <X>(x: X) => X> = F;
    ran = 1;

    expect(ran).toBe(1);
  });

  test("a > in a computed key compares and closes no list", () => {
    let ran = 0;
    type Keyed<T extends { [1 > 2]: string }> = T;
    ran = 1;

    expect(ran).toBe(1);
  });

  test("a >> in a computed key shifts and closes no list", () => {
    let ran = 0;
    type Shifted<T extends { [8 >> 2]: string }> = T;
    ran = 1;

    expect(ran).toBe(1);
  });

  test("a > in a parameter's default compares and closes no list", () => {
    let ran = 0;
    type Callback<F extends (x?: number, y = 1 > 2) => void> = F;
    ran = 1;

    expect(ran).toBe(1);
  });

  test("a < in a parameter's default compares and opens no list", () => {
    let ran = 0;
    type Guard<F extends (x = 1 < 2) => void> = F;
    ran = 1;

    expect(ran).toBe(1);
  });

  test("a constraint may be a template literal type with substitutions", () => {
    let ran = 0;
    type Tagged<T extends `id-${string}-${number}`> = T;
    ran = 1;

    expect(ran).toBe(1);
  });

  test("a constraint may be an object type with a generic method", () => {
    let ran = 0;
    type Holder<T extends { map<V>(value: V): Array<V> }> = T;
    ran = 1;

    expect(ran).toBe(1);
  });
});
