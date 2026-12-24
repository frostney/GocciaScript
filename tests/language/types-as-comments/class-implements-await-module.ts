/*---
description: >
  In module code, an interface named `await` is accepted in a class's
  `implements` clause inside non-async functions, arrows, methods, and class
  field initializers, matching TypeScript.
features: [modules, classes, types-as-comments]
---*/

const topLevelThis = this;

export {};

interface await {
  ready: boolean;
}

declare namespace await {
  interface Tagged<T> {
    tag: T;
  }
}

const topLevel = {
  ready: false,
  set x(a = class implements await { ready = true; }) { this.ready = new a().ready; },
};

describe("implements await in module non-await contexts", () => {
  test("runs as a module with undefined top-level this", () => {
    expect(topLevelThis).toBeUndefined();
  });

  test("inside an arrow function in a module", () => {
    const make = () => {
      class C implements await {
        ready = true;
      }
      return new C().ready;
    };
    expect(make()).toBe(true);
  });

  test("inside a class method in a module", () => {
    class Outer {
      build() {
        class C implements await {
          ready = true;
        }
        return new C().ready;
      }
    }
    expect(new Outer().build()).toBe(true);
  });

  test("inside a class field initializer in a module", () => {
    class Outer {
      Ctor = class implements await {
        ready = true;
      };
    }
    const instance = new (new Outer().Ctor)();
    expect(instance.ready).toBe(true);
  });

  test("inside a non-async arrow nested in a class static block", () => {
    let result = false;
    class Outer {
      static {
        const run = () => {
          class C implements await {
            ready = true;
          }
          return new C().ready;
        };
        result = run();
      }
    }
    expect(Outer.name).toBe("Outer");
    expect(result).toBe(true);
  });

  test("inside a field initializer of a class nested in a static block", () => {
    let result = false;
    class Outer {
      static {
        class Inner {
          Ctor = class implements await {
            ready = true;
          };
        }
        result = new (new Inner().Ctor)().ready;
      }
    }
    expect(Outer.name).toBe("Outer");
    expect(result).toBe(true);
  });

  test("qualified interface starting with await inside an arrow in a module", () => {
    const make = () => {
      class C implements await.Tagged<string> {
        tag = "ok";
      }
      return new C().tag;
    };
    expect(make()).toBe("ok");
  });

  test("inside a setter's parameter default at the top level of a module", () => {
    topLevel.x = undefined;
    expect(topLevel.ready).toBe(true);
  });
});
