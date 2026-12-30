/*---
description: Class decorators receive the class and can wrap or replace it
features: [decorators]
---*/

describe("class decorators", () => {
  test("decorator receives class and context", () => {
    let receivedClass;
    let receivedContext;

    const log = (cls, context) => {
      receivedClass = cls;
      receivedContext = context;
    };

    @log
    class MyClass {
      value = 42;
    }

    expect(receivedContext.kind).toBe("class");
    expect(receivedContext.name).toBe("MyClass");
  });

  test("an anonymous class's context name is the name it takes from its position", () => {
    const names = [];
    const record = (cls, context) => {
      names.push(context.name);
    };
    const key = "K";
    const Bound = @record class {};
    const object = { [key]: @record class {} };
    expect(names).toEqual(["Bound", "K"]);
    expect(Bound.name).toBe("Bound");
    expect(object.K.name).toBe("K");
  });

  test("an anonymous class at a computed number key has the key's string as its context name", () => {
    const names = [];
    const record = (cls, context) => {
      names.push(context.name);
    };
    ({ [1 + 1]: @record class {}, [1.5]: @record class {} });
    class Holder {
      static [4] = @record class {};
    }
    expect(names).toEqual(["2", "1.5", "4"]);
  });

  test("an anonymous class at a symbol key has the symbol as its context name, and its description as its own name", () => {
    const names = [];
    const record = (cls, context) => {
      names.push(context.name);
    };
    const tag = Symbol("tag");
    const object = { [tag]: @record class {} };
    expect(names).toEqual([tag]);
    expect(object[tag].name).toBe("[tag]");
  });

  test("decorator returning undefined keeps original class", () => {
    const noop = (cls, context) => {
      return undefined;
    };

    @noop
    class C {
      greet() {
        return "hello";
      }
    }

    const c = new C();
    expect(c.greet()).toBe("hello");
  });

  test("multiple class decorators applied bottom-up", () => {
    const calls = [];

    const first = (cls, context) => {
      calls.push("first");
    };

    const second = (cls, context) => {
      calls.push("second");
    };

    @first
    @second
    class C {}

    expect(calls[0]).toBe("second");
    expect(calls[1]).toBe("first");
  });

  test("class decorator can wrap with subclass constructor calling super()", () => {
    const wrap = (cls, context) => {
      return class extends cls {
        constructor(...args) {
          super(...args);
          this.wrapped = true;
        }
      };
    };

    @wrap
    class C {
      constructor() {
        this.x = 1;
      }
    }

    const c = new C();
    expect(c.x).toBe(1);
    expect(c.wrapped).toBe(true);
  });

  test("static field decorator initializer runs before class replacement", () => {
    let observedOriginalValue;
    const field = (value, context) => {
      return (initialValue) => initialValue + 1;
    };
    const replace = (cls, context) => {
      observedOriginalValue = cls.value;
      return class Replacement {
        static value = 100;
      };
    };

    @replace
    class C {
      @field
      static value = 41;
    }

    expect(observedOriginalValue).toBe(42);
    expect(C.value).toBe(100);
  });
});
