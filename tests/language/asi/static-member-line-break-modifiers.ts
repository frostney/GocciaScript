/*---
description: Static class members across a line break with TypeScript modifiers under ASI
features: [automatic-semicolon-insertion, types-as-comments]
---*/

describe("static before TypeScript member syntax across a line break under ASI", () => {
  test("static across a line break before readonly field", () => {
    class C {
      static
      readonly x = 1
    }
    const instance = new C();
    expect(C.x).toBe(1);
    expect(Object.keys(instance)).toEqual([]);
  });

  test("static across a line break before public field", () => {
    class C {
      static
      public x = 2
    }
    const instance = new C();
    expect(C.x).toBe(2);
    expect(Object.keys(instance)).toEqual([]);
  });

  test("static across a line break before readonly on its own line", () => {
    class C {
      static
      readonly
      x = 3
    }
    const instance = new C();
    expect(Object.prototype.hasOwnProperty.call(C, "readonly")).toBe(true);
    expect(C.readonly).toBeUndefined();
    expect(instance.x).toBe(3);
    expect(Object.keys(instance)).toEqual(["x"]);
  });

  test("public on its own line before static across a line break", () => {
    class C {
      public
      static
      x = 4
    }
    const instance = new C();
    expect(C.x).toBe(4);
    expect(Object.keys(instance)).toEqual(["public"]);
    expect(instance.public).toBeUndefined();
  });

  test("typed instance field named static across a line break", () => {
    class C {
      static
      : number = 5
    }
    const instance = new C();
    expect(instance.static).toBe(5);
    expect(Object.keys(instance)).toEqual(["static"]);
  });

  test("optional instance field named static across a line break", () => {
    class C {
      static
      ? = 6
    }
    const instance = new C();
    expect(instance.static).toBe(6);
    expect(Object.keys(instance)).toEqual(["static"]);
  });
});
