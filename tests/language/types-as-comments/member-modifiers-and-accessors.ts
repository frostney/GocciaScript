/*---
description: TypeScript member syntax combined with async, generator, get, and set names
features: [types-as-comments, class, async-await, generators, async-generators]
---*/

describe("TypeScript class and object member syntax with async, star, get, and set", () => {
  test("generic async method named get", async () => {
    class C {
      async get<T>(x: T): Promise<T> {
        return x;
      }
    }
    expect(await new C().get<number>(1)).toBe(1);
  });

  test("generic generator method named get", () => {
    class C {
      *get<T>(x: T): Generator<T> {
        yield x;
      }
    }
    expect(new C().get<number>(2).next().value).toBe(2);
  });

  test("generic async generator method named set", async () => {
    class C {
      async *set<T>(x: T): AsyncGenerator<T> {
        yield x;
      }
    }
    const next = await new C().set<number>(3).next();
    expect(next.value).toBe(3);
  });

  test("static generic async method named get", async () => {
    class C {
      static async get<T>(x: T): Promise<T> {
        return x;
      }
    }
    expect(await C.get<number>(4)).toBe(4);
  });

  test("private generic async method named get", async () => {
    class C {
      async #get<T>(x: T): Promise<T> {
        return x;
      }
      read(n: number): Promise<number> {
        return this.#get<number>(n);
      }
    }
    expect(await new C().read(5)).toBe(5);
  });

  test("optional async method named get", async () => {
    class C {
      async get?(): Promise<number> {
        return 6;
      }
    }
    const instance = new C();
    expect(await instance.get!()).toBe(6);
  });

  test("optional generator method named get", () => {
    class C {
      *get?(): Generator<number> {
        yield 7;
      }
    }
    const instance = new C();
    expect(instance.get!().next().value).toBe(7);
  });

  test("optional async generator method named set", async () => {
    class C {
      async *set?(): AsyncGenerator<number> {
        yield 8;
      }
    }
    const instance = new C();
    const next = await instance.set!().next();
    expect(next.value).toBe(8);
  });

  test("optional generic async method named get", async () => {
    class C {
      async get?<T>(x: T): Promise<T> {
        return x;
      }
    }
    const instance = new C();
    expect(await instance.get!<number>(9)).toBe(9);
  });

  test("static optional async method named get", async () => {
    class C {
      static async get?(): Promise<number> {
        return 10;
      }
    }
    expect(await C.get!()).toBe(10);
  });

  test("typed class getter and setter named async", () => {
    class C {
      #value: number = 11;
      get async(): number {
        return this.#value;
      }
      set async(v: number) {
        this.#value = v;
      }
    }
    const instance = new C();
    expect(instance.async).toBe(11);
    instance.async = 20;
    expect(instance.async).toBe(20);
  });

  test("typed class getter named get", () => {
    class C {
      get get(): number {
        return 12;
      }
    }
    expect(new C().get).toBe(12);
  });

  test("typed class getter named static", () => {
    class C {
      get static(): number {
        return 13;
      }
    }
    expect(new C().static).toBe(13);
  });

  test("typed object literal getter named async", () => {
    const obj = {
      get async(): number {
        return 14;
      },
    };
    expect(obj.async).toBe(14);
  });

  test("typed object literal async method named get", async () => {
    const obj = {
      async get(): Promise<number> {
        return 15;
      },
    };
    expect(await obj.get()).toBe(15);
  });

  test("public override async method named get", async () => {
    class Base {
      public async get(): Promise<number> {
        return 0;
      }
    }
    class Derived extends Base {
      public override async get(): Promise<number> {
        return 16;
      }
    }
    expect(await new Derived().get()).toBe(16);
  });

  test("private generator method named set", () => {
    class C {
      private *set(v: number): Generator<number> {
        yield v;
      }
      public read(): number {
        return this.set(22).next().value as number;
      }
    }
    expect(new C().read()).toBe(22);
  });

  test("protected async generator method named get", async () => {
    class C {
      protected async *get(v: number): AsyncGenerator<number> {
        yield v + 1;
      }
      public read(): Promise<IteratorResult<number>> {
        return this.get(22).next();
      }
    }
    expect((await new C().read()).value).toBe(23);
  });

  test("public getter named async", () => {
    class C {
      public get async(): number {
        return 17;
      }
    }
    expect(new C().async).toBe(17);
  });

  test("public static async method named get", async () => {
    class C {
      public static async get(): Promise<number> {
        return 18;
      }
    }
    expect(await C.get()).toBe(18);
  });

  test("public static getter named async", () => {
    class C {
      public static get async(): number {
        return 19;
      }
    }
    expect(C.async).toBe(19);
  });

  test("readonly field named get", () => {
    class C {
      public readonly get: number = 20;
    }
    expect(new C().get).toBe(20);
  });

  test("readonly field named async", () => {
    class C {
      public readonly async: number = 21;
    }
    expect(new C().async).toBe(21);
  });

  test("typed fields named async, get, and set", () => {
    class C {
      async: number = 31;
      get: number = 32;
      set: number = 33;
    }
    const instance = new C();
    expect(instance.async).toBe(31);
    expect(instance.get).toBe(32);
    expect(instance.set).toBe(33);
  });

  test("typed optional fields named async, get, and set", () => {
    class C {
      async?: number;
      get?: number;
      set?: number;
    }
    const instance = new C();
    expect(instance.async).toBeUndefined();
    expect(instance.get).toBeUndefined();
    expect(instance.set).toBeUndefined();
  });

  test("abstract getter named async", () => {
    abstract class Base {
      abstract get async(): number;
      read(): number {
        return this.async;
      }
    }
    class Impl extends Base {
      get async(): number {
        return 41;
      }
    }
    expect(new Impl().read()).toBe(41);
  });
});
