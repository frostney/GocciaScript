/*---
description: Decorated and auto-accessor class members with TypeScript annotations and contextual keyword names
features: [types-as-comments, decorators, class, async-await, generators]
---*/

describe("decorated and auto-accessor class members with type annotations", () => {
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

  test("decorated typed async method named get", async () => {
    const seen: string[] = [];
    const dec = (value: unknown, context: { name: string | symbol }) => {
      seen.push(String(context.name));
      return value;
    };
    class C {
      @dec
      async get(): Promise<number> {
        return 61;
      }
    }
    expect(await new C().get()).toBe(61);
    expect(seen).toEqual(["get"]);
  });

  test("decorated typed generator method named set", () => {
    const seen: string[] = [];
    const dec = (value: unknown, context: { name: string | symbol }) => {
      seen.push(String(context.name));
      return value;
    };
    class C {
      @dec
      *set(v: number): Generator<number> {
        yield v;
      }
    }
    expect(new C().set(64).next().value).toBe(64);
    expect(seen).toEqual(["set"]);
  });

  test("decorated typed getter named async", () => {
    const seen: string[] = [];
    const dec = (value: unknown, context: { name: string | symbol }) => {
      seen.push(String(context.name));
      return value;
    };
    class C {
      @dec
      get async(): number {
        return 62;
      }
    }
    expect(new C().async).toBe(62);
    expect(seen).toEqual(["async"]);
  });

  test("decorated typed auto-accessor named get", () => {
    const seen: string[] = [];
    const dec = (value: unknown, context: { name: string | symbol }) => {
      seen.push(String(context.name));
      return value;
    };
    class C {
      @dec
      accessor get: number = 63;
    }
    expect(new C().get).toBe(63);
    expect(seen).toEqual(["get"]);
  });
});
