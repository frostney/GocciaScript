/*---
description: A class field's definite assignment assertion is erased with its type, and the field is defined as TypeScript's output defines it
features: [types-as-comments, class, class-fields-public, class-fields-private]
---*/

// TypeScript 5.9.3 parsePropertyDeclaration reads a `!` directly after a
// field's name, before its type, and emits the field without both.

describe("definite assignment assertion on a class field", () => {
  test("a field with an identifier name", () => {
    class C {
      x!: number;
    }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["x"]);
    expect(instance.x).toBeUndefined();
  });

  test("after the access modifiers and readonly", () => {
    class C {
      private a!: number;
      protected b!: number;
      public c!: number;
      readonly d!: number;
      public readonly e!: number;
      // TypeScript's checker reports `override` in a class with no base
      // (TS4112); its output is the same.
      override f!: number;
    }
    expect(Object.keys(new C())).toEqual(["a", "b", "c", "d", "e", "f"]);
  });

  test("a private name", () => {
    class C {
      #x!: number;
      has(): boolean {
        return #x in this;
      }
      read(): number | undefined {
        return this.#x;
      }
    }
    const instance = new C();
    expect(instance.has()).toBe(true);
    expect(instance.read()).toBeUndefined();
  });

  test("string, number and computed names", () => {
    const key = "computed";
    class C {
      "s"!: number;
      1!: number;
      [key]!: string;
      [Symbol.iterator]!: () => void;
    }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["1", "s", "computed"]);
    expect(Object.prototype.hasOwnProperty.call(instance, Symbol.iterator)).toBe(true);
  });

  test("directly before the closing brace", () => {
    class C { x!: number }
    expect(Object.keys(new C())).toEqual(["x"]);
  });

  test("a type that holds braces", () => {
    class C {
      x!: { a: number; b: () => { c: string } };
      y!: Array<{ a: number }>
    }
    expect(Object.keys(new C())).toEqual(["x", "y"]);
  });

  test("in a class expression", () => {
    const C = class {
      x!: number;
      y = 1;
    };
    expect(Object.keys(new C())).toEqual(["x", "y"]);
  });

  test("an accessor field", () => {
    class C {
      accessor x!: number;
    }
    const instance = new C();
    expect(instance.x).toBeUndefined();
    instance.x = 2;
    expect(instance.x).toBe(2);
    expect(Object.keys(instance)).toEqual([]);
  });

  test("the constructor assigns the field", () => {
    class C {
      x!: number;
      constructor() {
        this.init();
      }
      init(): void {
        this.x = 5;
      }
    }
    expect(new C().x).toBe(5);
  });

  test("fields named after modifiers take it", () => {
    class C {
      static!: number;
      readonly!: number;
      declare!: number;
      accessor!: number;
      async!: number;
      get!: number;
      set!: number;
    }
    expect(Object.keys(new C())).toEqual([
      "static", "readonly", "declare", "accessor", "async", "get", "set",
    ]);
  });
});
