/*---
description: Auto-accessor class members with TypeScript annotations and contextual keyword names
features: [types-as-comments, decorators, class]
---*/

describe("auto-accessor class members with type annotations", () => {
  test("public typed auto-accessor named get", () => {
    class C {
      public accessor get: number = 51;
    }
    expect(new C().get).toBe(51);
  });

  test("typed auto-accessor named async", () => {
    class C {
      accessor async: number = 52;
    }
    expect(new C().async).toBe(52);
  });

  test("static typed auto-accessor named set", () => {
    class C {
      static accessor set: number = 53;
    }
    expect(C.set).toBe(53);
  });

  test("private typed auto-accessor named get", () => {
    class C {
      accessor #get: number = 54;
      read(): number {
        return this.#get;
      }
    }
    expect(new C().read()).toBe(54);
  });
});
