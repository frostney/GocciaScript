/*---
description: Methods named get or set with modifiers, accessors named after contextual keywords, and decorators/auto-accessors in classes
features: [class, async-await, generators, async-generators, class-getters, class-setters, private-methods, decorators]
---*/

describe("class methods and accessors with contextual keyword names", () => {
  test("instance async method named get", async () => {
    class C {
      async get() {
        return 1;
      }
    }
    expect(await new C().get()).toBe(1);
  });

  test("instance async method named set", async () => {
    class C {
      async set(v) {
        return v + 1;
      }
    }
    expect(await new C().set(2)).toBe(3);
  });

  test("instance generator method named get", () => {
    class C {
      *get() {
        yield 4;
      }
    }
    expect(new C().get().next().value).toBe(4);
  });

  test("instance generator method named set", () => {
    class C {
      *set(v) {
        yield v * 2;
      }
    }
    expect(new C().set(5).next().value).toBe(10);
  });

  test("instance async generator method named get", async () => {
    class C {
      async *get() {
        yield 6;
      }
    }
    const next = await new C().get().next();
    expect(next.value).toBe(6);
  });

  test("instance async generator method named set", async () => {
    class C {
      async *set(v) {
        yield v + 3;
      }
    }
    const next = await new C().set(4).next();
    expect(next.value).toBe(7);
  });

  test("class expression async method named get", async () => {
    const C = class {
      async get() {
        return 8;
      }
    };
    expect(await new C().get()).toBe(8);
  });

  test("class expression generator method named set", () => {
    const C = class {
      *set(v) {
        yield v;
      }
    };
    expect(new C().set(9).next().value).toBe(9);
  });

  test("static async method named get", async () => {
    class C {
      static async get() {
        return 10;
      }
    }
    expect(await C.get()).toBe(10);
  });

  test("static generator method named get", () => {
    class C {
      static *get() {
        yield 11;
      }
    }
    expect(C.get().next().value).toBe(11);
  });

  test("static async generator method named set", async () => {
    class C {
      static async *set(v) {
        yield v + 1;
      }
    }
    const next = await C.set(11).next();
    expect(next.value).toBe(12);
  });

  test("private instance async method named get", async () => {
    class C {
      async #get() {
        return 13;
      }
      read() {
        return this.#get();
      }
    }
    expect(await new C().read()).toBe(13);
  });

  test("private instance generator method named get", () => {
    class C {
      *#get() {
        yield 14;
      }
      read() {
        return this.#get().next().value;
      }
    }
    expect(new C().read()).toBe(14);
  });

  test("private instance async generator method named set", async () => {
    class C {
      async *#set(v) {
        yield v + 1;
      }
      read(v) {
        return this.#set(v).next();
      }
    }
    const next = await new C().read(14);
    expect(next.value).toBe(15);
  });

  test("static private async method named get", async () => {
    class C {
      static async #get() {
        return 16;
      }
      static read() {
        return C.#get();
      }
    }
    expect(await C.read()).toBe(16);
  });

  test("static private generator method named set", () => {
    class C {
      static *#set(v) {
        yield v;
      }
      static read(v) {
        return C.#set(v).next().value;
      }
    }
    expect(C.read(17)).toBe(17);
  });

  test("static private async generator method named get", async () => {
    class C {
      static async *#get(v) {
        yield v + 1;
      }
      static read(v) {
        return C.#get(v).next();
      }
    }
    expect((await C.read(17)).value).toBe(18);
  });

  test("instance generator method named get with line break after star", () => {
    class C {
      *
      get() {
        yield 19;
      }
    }
    expect(new C().get().next().value).toBe(19);
  });

  test("static generator method named set with line break after star", () => {
    class C {
      static *
      set(v) {
        yield v;
      }
    }
    expect(C.set(20).next().value).toBe(20);
  });

  test("instance async method named get with line break before parameters", async () => {
    class C {
      async get
      () {
        return 21;
      }
    }
    expect(await new C().get()).toBe(21);
  });

  test("static async method named set with line break before parameters", async () => {
    class C {
      static async set
      (v) {
        return v;
      }
    }
    expect(await C.set(22)).toBe(22);
  });

  test("instance getter named async", () => {
    class C {
      get async() {
        return 23;
      }
    }
    expect(new C().async).toBe(23);
  });

  test("instance setter named async", () => {
    class C {
      saved = 0;
      set async(v) {
        this.saved = v;
      }
    }
    const instance = new C();
    instance.async = 24;
    expect(instance.saved).toBe(24);
  });

  test("instance getter named get", () => {
    class C {
      get get() {
        return 25;
      }
    }
    expect(new C().get).toBe(25);
  });

  test("instance setter named get", () => {
    class C {
      saved = 0;
      set get(v) {
        this.saved = v;
      }
    }
    const instance = new C();
    instance.get = 26;
    expect(instance.saved).toBe(26);
  });

  test("instance getter named set", () => {
    class C {
      get set() {
        return 27;
      }
    }
    expect(new C().set).toBe(27);
  });

  test("instance setter named set", () => {
    class C {
      saved = 0;
      set set(v) {
        this.saved = v;
      }
    }
    const instance = new C();
    instance.set = 28;
    expect(instance.saved).toBe(28);
  });

  test("instance getter named static", () => {
    class C {
      get static() {
        return 29;
      }
    }
    expect(new C().static).toBe(29);
  });

  test("instance setter named static", () => {
    class C {
      saved = 0;
      set static(v) {
        this.saved = v;
      }
    }
    const instance = new C();
    instance.static = 30;
    expect(instance.saved).toBe(30);
  });

  test("static getter named async", () => {
    class C {
      static get async() {
        return 31;
      }
    }
    expect(C.async).toBe(31);
  });

  test("static setter named async", () => {
    class C {
      static saved = 0;
      static set async(v) {
        C.saved = v;
      }
    }
    C.async = 41;
    expect(C.saved).toBe(41);
  });

  test("static getter named get", () => {
    class C {
      static get get() {
        return 32;
      }
    }
    expect(C.get).toBe(32);
  });

  test("static setter named get", () => {
    class C {
      static saved = 0;
      static set get(v) {
        C.saved = v;
      }
    }
    C.get = 42;
    expect(C.saved).toBe(42);
  });

  test("static getter named set", () => {
    class C {
      static get set() {
        return 33;
      }
    }
    expect(C.set).toBe(33);
  });

  test("static setter named set", () => {
    class C {
      static saved = 0;
      static set set(v) {
        C.saved = v;
      }
    }
    C.set = 43;
    expect(C.saved).toBe(43);
  });

  test("static getter named static", () => {
    class C {
      static get static() {
        return 34;
      }
    }
    expect(C.static).toBe(34);
  });

  test("static setter named static", () => {
    class C {
      static saved = 0;
      static set static(v) {
        C.saved = v;
      }
    }
    C.static = 44;
    expect(C.saved).toBe(44);
  });

  test("private getter and setter named async", () => {
    class C {
      #value = 51;
      get #async() {
        return this.#value;
      }
      set #async(v) {
        this.#value = v;
      }
      roundTrip(v) {
        const before = this.#async;
        this.#async = v;
        return [before, this.#async];
      }
    }
    expect(new C().roundTrip(61)).toEqual([51, 61]);
  });

  test("private getter and setter named get", () => {
    class C {
      #value = 52;
      get #get() {
        return this.#value;
      }
      set #get(v) {
        this.#value = v;
      }
      roundTrip(v) {
        const before = this.#get;
        this.#get = v;
        return [before, this.#get];
      }
    }
    expect(new C().roundTrip(62)).toEqual([52, 62]);
  });

  test("private getter and setter named set", () => {
    class C {
      #value = 53;
      get #set() {
        return this.#value;
      }
      set #set(v) {
        this.#value = v;
      }
      roundTrip(v) {
        const before = this.#set;
        this.#set = v;
        return [before, this.#set];
      }
    }
    expect(new C().roundTrip(63)).toEqual([53, 63]);
  });

  test("semicolon-terminated field named async followed by getter", () => {
    class C {
      async;
      get x() {
        return 71;
      }
    }
    const instance = new C();
    expect(Object.prototype.hasOwnProperty.call(instance, "async")).toBe(true);
    expect(instance.async).toBeUndefined();
    expect(instance.x).toBe(71);
  });

  test("semicolon-terminated field named get followed by setter", () => {
    class C {
      get;
      set x(v) {
        this.saved = v;
      }
    }
    const instance = new C();
    expect(Object.prototype.hasOwnProperty.call(instance, "get")).toBe(true);
    expect(instance.get).toBeUndefined();
    instance.x = 72;
    expect(instance.saved).toBe(72);
  });

  test("semicolon-terminated field named set followed by getter", () => {
    class C {
      set;
      get x() {
        return 73;
      }
    }
    const instance = new C();
    expect(Object.prototype.hasOwnProperty.call(instance, "set")).toBe(true);
    expect(instance.set).toBeUndefined();
    expect(instance.x).toBe(73);
  });

  test("semicolon-terminated static field named async followed by static getter", () => {
    class C {
      static async;
      static get y() {
        return 74;
      }
    }
    expect(Object.prototype.hasOwnProperty.call(C, "async")).toBe(true);
    expect(C.async).toBeUndefined();
    expect(C.y).toBe(74);
  });

  test("auto-accessor field named async", () => {
    class C {
      accessor async = 81;
    }
    expect(new C().async).toBe(81);
  });

  test("auto-accessor field named get", () => {
    class C {
      accessor get = 82;
    }
    expect(new C().get).toBe(82);
  });

  test("auto-accessor field named set", () => {
    class C {
      accessor set = 83;
    }
    expect(new C().set).toBe(83);
  });

  test("auto-accessor field named static", () => {
    class C {
      accessor static = 84;
    }
    expect(new C().static).toBe(84);
  });

  test("static auto-accessor field named get", () => {
    class C {
      static accessor get = 85;
    }
    expect(C.get).toBe(85);
  });

  test("private auto-accessor field named get", () => {
    class C {
      accessor #get = 86;
      read() {
        return this.#get;
      }
    }
    expect(new C().read()).toBe(86);
  });

  test("decorated async method named get", async () => {
    const seen = [];
    const dec = (value, context) => {
      seen.push(`${context.kind}:${String(context.name)}`);
      return value;
    };
    class C {
      @dec
      async get() {
        return 91;
      }
    }
    expect(await new C().get()).toBe(91);
    expect(seen).toEqual(["method:get"]);
  });

  test("decorated generator method named set", () => {
    const seen = [];
    const dec = (value, context) => {
      seen.push(`${context.kind}:${String(context.name)}`);
      return value;
    };
    class C {
      @dec
      *set(v) {
        yield v;
      }
    }
    expect(new C().set(95).next().value).toBe(95);
    expect(seen).toEqual(["method:set"]);
  });

  test("decorated async generator method named get", async () => {
    const seen = [];
    const dec = (value, context) => {
      seen.push(`${context.kind}:${String(context.name)}`);
      return value;
    };
    class C {
      @dec
      async *get(v) {
        yield v + 1;
      }
    }
    expect((await new C().get(95).next()).value).toBe(96);
    expect(seen).toEqual(["method:get"]);
  });

  test("decorated getter named async", () => {
    const seen = [];
    const dec = (value, context) => {
      seen.push(`${context.kind}:${String(context.name)}`);
      return value;
    };
    class C {
      @dec
      get async() {
        return 92;
      }
    }
    expect(new C().async).toBe(92);
    expect(seen).toEqual(["getter:async"]);
  });

  test("decorated static async method named get", async () => {
    const seen = [];
    const dec = (value, context) => {
      seen.push(`${context.kind}:${String(context.name)}`);
      return value;
    };
    class C {
      @dec
      static async get() {
        return 93;
      }
    }
    expect(await C.get()).toBe(93);
    expect(seen).toEqual(["method:get"]);
  });

  test("decorated auto-accessor field named get", () => {
    const seen = [];
    const dec = (value, context) => {
      seen.push(`${context.kind}:${String(context.name)}`);
      return value;
    };
    class C {
      @dec
      accessor get = 94;
    }
    expect(new C().get).toBe(94);
    expect(seen).toEqual(["accessor:get"]);
  });
});
