/*---
description: Guards that a generic function type as the first type argument in a declaration that is erased whole, a type alias, an interface body or a declare declaration, is still skipped; these forms already parsed before generic function types could be the first type argument, so this file is no coverage of that change
features: [types-as-comments]
---*/

// A `declare` declaration is only valid at module scope, so these stand here
// rather than inside their tests.
declare let declaredLet: Array<<T>(x: T) => T>;

declare const declaredConst: Map<string, Array<<T>(x: T) => T>>;

declare function declaredFunction(fns: Array<<T>(x: T) => T>): Array<<T>(x: T) => T>;

declare class DeclaredClass {
  fns: Array<<T>(x: T) => T>;
  same(fns: Array<<T>(x: T) => T>): Array<<T>(x: T) => T>;
}

declare namespace DeclaredNamespace {
  let fns: Array<<T>(x: T) => T>;
}

describe("a generic function type as the first type argument in an erased declaration", () => {
  test("a type alias", () => {
    type Fns = Array<<T>(x: T) => T>;
    const fns: Fns = [(x) => x];

    expect(fns[0](3)).toBe(3);
  });

  test("a type alias whose type goes on after the list", () => {
    type Fns = null | Array<<T>(x: T) => T> | undefined;
    const fns: Fns = null;

    expect(fns).toBe(null);
  });

  test("a type alias with nested lists", () => {
    type ByName = Map<string, Array<<T>(x: T) => T>>;
    const byName: ByName = new Map();

    expect(byName.size).toBe(0);
  });

  test("a type alias's type parameter", () => {
    type Fns<F extends Array<<T>(x: T) => T>> = F;
    const fns: Fns<[]> = [];

    expect(fns.length).toBe(0);
  });

  test("an interface's property", () => {
    interface Holder {
      fns: Array<<T>(x: T) => T>;
    }
    const holder: Holder = { fns: [(x) => x] };

    expect(holder.fns.length).toBe(1);
  });

  test("an interface's method and index signatures", () => {
    interface Holder {
      same(fns: Array<<T>(x: T) => T>): Array<<T>(x: T) => T>;
      [name: string]: Array<<T>(x: T) => T> | unknown;
    }
    const holder: Holder = { same: (fns) => fns };

    expect(holder.same([]).length).toBe(0);
  });

  test("declared variables", () => {
    expect(typeof declaredLet).toBe("undefined");
    expect(typeof declaredConst).toBe("undefined");
  });

  test("a declared function", () => {
    expect(typeof declaredFunction).toBe("undefined");
  });

  test("a declared class's members", () => {
    expect(typeof DeclaredClass).toBe("undefined");
  });

  test("a declared namespace's member", () => {
    expect(typeof DeclaredNamespace).toBe("undefined");
  });
});
