/*---
description: Methods named get or set with modifiers and accessors named after contextual keywords in object literals
features: [async-await, generators, async-generators, getter-setter]
---*/

describe("object literal methods and accessors with contextual keyword names", () => {
  test("async method named get", async () => {
    const obj = {
      async get() {
        return 1;
      },
    };
    expect(await obj.get()).toBe(1);
  });

  test("async method named set", async () => {
    const obj = {
      async set(v) {
        return v + 1;
      },
    };
    expect(await obj.set(2)).toBe(3);
  });

  test("generator method named get", () => {
    const obj = {
      *get() {
        yield 4;
      },
    };
    expect(obj.get().next().value).toBe(4);
  });

  test("generator method named set", () => {
    const obj = {
      *set(v) {
        yield v * 2;
      },
    };
    expect(obj.set(5).next().value).toBe(10);
  });

  test("async generator method named get", async () => {
    const obj = {
      async *get() {
        yield 6;
      },
    };
    const next = await obj.get().next();
    expect(next.value).toBe(6);
  });

  test("async generator method named set", async () => {
    const obj = {
      async *set(v) {
        yield v + 3;
      },
    };
    const next = await obj.set(4).next();
    expect(next.value).toBe(7);
  });

  test("generator method named get with line break after star", () => {
    const obj = {
      *
      get() {
        yield 8;
      },
    };
    expect(obj.get().next().value).toBe(8);
  });

  test("async method named get with line break before parameters", async () => {
    const obj = {
      async get
      () {
        return 9;
      },
    };
    expect(await obj.get()).toBe(9);
  });

  test("getter named async", () => {
    const obj = {
      get async() {
        return 10;
      },
    };
    expect(obj.async).toBe(10);
  });

  test("setter named async", () => {
    let saved = 0;
    const obj = {
      set async(v) {
        saved = v;
      },
    };
    obj.async = 11;
    expect(saved).toBe(11);
  });

  test("getter named get", () => {
    const obj = {
      get get() {
        return 12;
      },
    };
    expect(obj.get).toBe(12);
  });

  test("setter named get", () => {
    let saved = 0;
    const obj = {
      set get(v) {
        saved = v;
      },
    };
    obj.get = 13;
    expect(saved).toBe(13);
  });

  test("getter named set", () => {
    const obj = {
      get set() {
        return 14;
      },
    };
    expect(obj.set).toBe(14);
  });

  test("setter named set", () => {
    let saved = 0;
    const obj = {
      set set(v) {
        saved = v;
      },
    };
    obj.set = 15;
    expect(saved).toBe(15);
  });

  test("getter named static", () => {
    const obj = {
      get static() {
        return 16;
      },
    };
    expect(obj.static).toBe(16);
  });

  test("setter named static", () => {
    let saved = 0;
    const obj = {
      set static(v) {
        saved = v;
      },
    };
    obj.static = 17;
    expect(saved).toBe(17);
  });

  test("getter with line break between get and property name", () => {
    const obj = {
      get
      x() {
        return 18;
      },
    };
    expect(obj.x).toBe(18);
  });
});
