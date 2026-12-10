/*---
description: A public class field named prototype cannot be defined on a function made by the function keyword, whether or not its prototype was read
features: [compat-function, classes, class-fields-public, generators, async-iteration, Object.defineProperty, Reflect.defineProperty]
---*/

// ES2026 §7.3.32 DefineField step 6.b defines a public field with
// CreateDataPropertyOrThrow (§7.3.6), which throws a TypeError when the
// receiver's [[DefineOwnProperty]] returns false: §10.1.6.3
// ValidateAndApplyPropertyDescriptor refuses to make a non-configurable
// property configurable. §10.2.5 MakeConstructor gives a function made by a
// function declaration or expression an own prototype that is writable, not
// enumerable and not configurable from the start; a generator function and an
// async generator function get one with the same attributes (§15.5.4,
// §15.6.4). Whether a script has read the property cannot change the result.
// A base constructor that returns its argument gives the derived class's
// fields that argument.

class Base {
  constructor(target) {
    return target;
  }
}

class WithPrototype extends Base {
  prototype = 5;
}

const key = "prototype";

class WithComputedPrototype extends Base {
  [key] = 5;
}

const receivers = {
  "a function expression": () => function () {},
  "a function declaration": () => {
    function declared() {}
    return declared;
  },
  "a generator function": () => function* () {},
  "an async generator function": () => async function* () {},
};

const message = (call) => {
  try {
    call();
  } catch (error) {
    return `${error.name}: ${error.message}`;
  }
  return "no error";
};

for (const [label, make] of Object.entries(receivers)) {
  describe(label, () => {
    test("a field named prototype throws when prototype was never read", () => {
      const target = make();
      expect(message(() => new WithPrototype(target))).toBe(
        "TypeError: Cannot redefine property: prototype",
      );
    });

    test("a field named prototype throws when prototype was read first", () => {
      const target = make();
      const proto = target.prototype;
      expect(message(() => new WithPrototype(target))).toBe(
        "TypeError: Cannot redefine property: prototype",
      );
      expect(target.prototype).toBe(proto);
    });

    test("a computed field named prototype throws when prototype was never read", () => {
      const target = make();
      expect(message(() => new WithComputedPrototype(target))).toBe(
        "TypeError: Cannot redefine property: prototype",
      );
    });

    test("the refused field leaves prototype as it was", () => {
      const target = make();
      expect(() => new WithPrototype(target)).toThrow(TypeError);
      const desc = Object.getOwnPropertyDescriptor(target, "prototype");
      expect(typeof desc.value).toBe("object");
      expect(desc.writable).toBe(true);
      expect(desc.enumerable).toBe(false);
      expect(desc.configurable).toBe(false);
      expect(() => delete target.prototype).toThrow(TypeError);
    });

    test("the refused field throws on a non-extensible function too", () => {
      const target = make();
      Object.preventExtensions(target);
      expect(message(() => new WithPrototype(target))).toBe(
        "TypeError: Cannot redefine property: prototype",
      );
    });

    test("Object.defineProperty with the field's descriptor throws when prototype was never read", () => {
      const target = make();
      expect(() =>
        Object.defineProperty(target, "prototype", {
          value: 5,
          writable: true,
          enumerable: true,
          configurable: true,
        }),
      ).toThrow(TypeError);
    });

    test("Reflect.defineProperty with the field's descriptor returns false when prototype was never read", () => {
      const target = make();
      expect(
        Reflect.defineProperty(target, "prototype", {
          value: 5,
          writable: true,
          enumerable: true,
          configurable: true,
        }),
      ).toBe(false);
    });

    test("Reflect.defineProperty may still change prototype's value", () => {
      const target = make();
      expect(Reflect.defineProperty(target, "prototype", { value: 7 })).toBe(true);
      expect(target.prototype).toBe(7);
    });
  });
}

test("an arrow function, which has no prototype, takes the field", () => {
  const target = () => 1;
  new WithPrototype(target);
  expect(Object.getOwnPropertyDescriptor(target, "prototype")).toEqual({
    value: 5,
    writable: true,
    enumerable: true,
    configurable: true,
  });
});

test("an async function, which has no prototype, takes the field", () => {
  const target = async function () {};
  new WithPrototype(target);
  expect(Object.getOwnPropertyDescriptor(target, "prototype")).toEqual({
    value: 5,
    writable: true,
    enumerable: true,
    configurable: true,
  });
});

test("fields before the refused one are defined and later initializers do not run", () => {
  const log = [];
  class Fields extends Base {
    first = log.push("first");
    prototype = log.push("prototype");
    last = log.push("last");
  }
  const target = function () {};
  expect(() => new Fields(target)).toThrow(TypeError);
  expect(log).toEqual(["first", "prototype"]);
  expect(Object.hasOwn(target, "first")).toBe(true);
  expect(Object.hasOwn(target, "last")).toBe(false);
});

test("a field named name or length replaces the function's own value", () => {
  class Named extends Base {
    name = "field";
    length = 9;
  }
  const target = function original(a, b) {};
  new Named(target);
  expect(target.name).toBe("field");
  expect(target.length).toBe(9);
  expect(Object.getOwnPropertyDescriptor(target, "name")).toEqual({
    value: "field",
    writable: true,
    enumerable: true,
    configurable: true,
  });
  expect(delete target.name).toBe(true);
  expect(Object.hasOwn(target, "name")).toBe(false);
});

test("a field with another name is defined on a function whose prototype was never read", () => {
  class Other extends Base {
    other = 1;
  }
  const target = function () {};
  new Other(target);
  expect(target.other).toBe(1);
  const desc = Object.getOwnPropertyDescriptor(target, "prototype");
  expect(desc.configurable).toBe(false);
  expect(desc.value.constructor).toBe(target);
});

test("a private field named #prototype is added to a function beside its prototype", () => {
  class Private extends Base {
    #prototype = 1;
    static read(o) {
      return o.#prototype;
    }
  }
  const target = function () {};
  new Private(target);
  expect(Private.read(target)).toBe(1);
  expect(Object.getOwnPropertyDescriptor(target, "prototype").enumerable).toBe(false);
});
