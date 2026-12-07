/*---
description: Throwing operations after super() returns in a derived class constructor throw normal JavaScript errors without faulting
features: [classes, class-fields-public, Symbol, Object.freeze]
---*/

// The fault these tests are for (#2715) needs a process in which no second realm was created, so the whole
// suite does not reach it; scripts/test-cli-apps.ts runs the same programs in processes of their own.

describe("throws after super() returns", () => {
  test("computed symbol field on a frozen object returned by super throws TypeError", () => {
    const target = Object.freeze({});
    class Base {
      constructor() {
        return target;
      }
    }
    class Derived extends Base {
      [Symbol()] = 10;
    }

    expect(() => new Derived()).toThrow(TypeError);
    expect(Object.getOwnPropertySymbols(target)).toEqual([]);
  });

  test("strict property write to a frozen object inside a derived constructor after super throws TypeError", () => {
    const target = Object.freeze({});
    class Base {
      constructor() {
        return {};
      }
    }
    class Derived extends Base {
      constructor() {
        super();
        target.x = 1;
      }
    }

    expect(() => new Derived()).toThrow(TypeError);
    expect("x" in target).toBe(false);
  });

  test("strict property write to a getter-only accessor on a newly constructed derived instance throws TypeError", () => {
    class Base {
      get value() {
        return 1;
      }
    }
    class Derived extends Base {}

    let instance;
    // The write has to throw in the same call as the `new`: constructed outside the callback, the test passes
    // on a build with the fault too.
    expect(() => {
      instance = new Derived();
      instance.value = 2;
    }).toThrow(TypeError);
    expect(instance.value).toBe(1);
  });

  test("throwing getter read after super inside a derived constructor is caught", () => {
    const trap = {
      get fail() {
        throw new RangeError("getter failed");
      },
    };
    class Base {
      constructor() {
        return {};
      }
    }
    class Derived extends Base {
      constructor() {
        super();
        return trap.fail;
      }
    }

    expect(() => new Derived()).toThrow(RangeError);
  });

  test("throwing native call after super inside a derived constructor is caught", () => {
    const defineProperty = Object.defineProperty;
    const descriptor = { value: 1 };
    class Base {
      constructor() {
        return {};
      }
    }
    class Derived extends Base {
      constructor() {
        super();
        defineProperty(null, "k", descriptor);
      }
    }

    expect(() => new Derived()).toThrow(TypeError);
  });

  test("calling super twice throws ReferenceError", () => {
    class Base {
      constructor() {
        return {};
      }
    }
    class Derived extends Base {
      constructor() {
        super();
        super();
      }
    }

    expect(() => new Derived()).toThrow(ReferenceError);
  });

  test("valid computed symbol field and property write after super succeed", () => {
    const key = Symbol("field");
    class Base {
      constructor() {
        return { base: true };
      }
    }
    class Derived extends Base {
      [key] = 42;
      constructor() {
        super();
        this.extra = "ok";
      }
    }

    const instance = new Derived();
    expect(instance.base).toBe(true);
    expect(instance[key]).toBe(42);
    expect(instance.extra).toBe("ok");
  });
});
