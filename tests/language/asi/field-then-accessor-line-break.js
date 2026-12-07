/*---
description: Fields named async, get, or set followed by a member on the next line under ASI
features: [automatic-semicolon-insertion, class, class-getters, class-setters]
---*/

describe("field named async, get, or set before another member under ASI", () => {
  test("instance field named async followed by getter on next line", () => {
    class C {
      async
      get x() {
        return 1;
      }
    }
    const instance = new C();
    expect(Object.prototype.hasOwnProperty.call(instance, "async")).toBe(true);
    expect(instance.async).toBeUndefined();
    expect(instance.x).toBe(1);
  });

  test("instance field named async followed by setter on next line", () => {
    class C {
      async
      set x(v) {
        this.value = v;
      }
    }
    const instance = new C();
    expect(Object.prototype.hasOwnProperty.call(instance, "async")).toBe(true);
    instance.x = 2;
    expect(instance.value).toBe(2);
  });

  test("static field named async followed by static getter on next line", () => {
    class C {
      static async
      static get x() {
        return 3;
      }
    }
    expect(Object.prototype.hasOwnProperty.call(C, "async")).toBe(true);
    expect(C.async).toBeUndefined();
    expect(C.x).toBe(3);
  });

  test("class expression field named async followed by getter on next line", () => {
    const C = class {
      async
      get x() {
        return 4;
      }
    };
    const instance = new C();
    expect(Object.prototype.hasOwnProperty.call(instance, "async")).toBe(true);
    expect(instance.x).toBe(4);
  });

  test("instance field named async followed by generator method on next line", () => {
    class C {
      async
      *x() {
        yield 5;
      }
    }
    const instance = new C();
    expect(Object.prototype.hasOwnProperty.call(instance, "async")).toBe(true);
    expect(instance.x().next().value).toBe(5);
  });

  test("instance field named get followed by generator method on next line", () => {
    class C {
      get
      *x() {
        yield 6;
      }
    }
    const instance = new C();
    expect(Object.prototype.hasOwnProperty.call(instance, "get")).toBe(true);
    expect(instance.x().next().value).toBe(6);
  });

  test("instance field named set followed by generator method on next line", () => {
    class C {
      set
      *x() {
        yield 7;
      }
    }
    const instance = new C();
    expect(Object.prototype.hasOwnProperty.call(instance, "set")).toBe(true);
    expect(instance.x().next().value).toBe(7);
  });

  test("get followed by line break and property name stays a getter", () => {
    class C {
      get
      y() {
        return 8;
      }
    }
    const instance = new C();
    expect(Object.prototype.hasOwnProperty.call(instance, "get")).toBe(false);
    expect(instance.y).toBe(8);
  });
});
