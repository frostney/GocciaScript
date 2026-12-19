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
// §15.6.4). Whether a script has read the property cannot change the result,
// nor can an ordinary object that took the same field before, however many
// times and however alike its own properties are.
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

// A constructor of its own: the derived class's code is then a plain function
// an engine can compile once it is hot.
class WithPrototypeAndConstructor extends Base {
  prototype = 5;
  constructor(target) {
    super(target);
  }
}

// A value that takes number work: an engine that compiles hot code may then
// compile the whole field initializer, the field's definition included.
class WithNumberWorkPrototype extends Base {
  prototype =
    ((((1.5 * 3.25 + 7) * 1.5 - 2.5) * 0.5 - 1.5 * 1.25) * 2.75 + 3.25 * 7 - 2.5 * 0.5) * 1.25;
}

// An ordinary object with the function's prototype and its own length and
// name, in that order and with the same attributes: an engine that caches a
// field's definition by the receiver's own properties may see the two alike.
const lookalike = (target) => {
  const object = Object.create(Object.getPrototypeOf(target));
  Object.defineProperty(object, "length", { value: target.length, configurable: true });
  Object.defineProperty(object, "name", { value: target.name, configurable: true });
  return object;
};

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

// The many-lookalikes case also runs once here, at the top level and outside
// any test callback, where an engine may compile hot code; the tests below
// check what each receiver got.
const afterLookalikesAtTopLevel = {};
for (const [label, make] of Object.entries(receivers)) {
  const outcomes = {};
  for (const [name, FieldClass] of [
    ["own constructor", WithPrototypeAndConstructor],
    ["number work", WithNumberWorkPrototype],
  ]) {
    for (const _ of Array.from({ length: 2000 })) {
      new FieldClass(lookalike(make()));
    }
    outcomes[name] = message(() => new FieldClass(make()));
  }
  afterLookalikesAtTopLevel[label] = outcomes;
}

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

    test("a field named prototype throws right after an ordinary object with the function's own properties took it", () => {
      const target = make();
      new WithPrototype(lookalike(target));
      expect(message(() => new WithPrototype(target))).toBe(
        "TypeError: Cannot redefine property: prototype",
      );
      expect(Object.getOwnPropertyDescriptor(target, "prototype").enumerable).toBe(false);
    });

    test("a field named prototype throws again when an ordinary object took it after the first refusal", () => {
      const first = make();
      const second = make();
      expect(() => new WithPrototype(first)).toThrow(TypeError);
      new WithPrototype(lookalike(second));
      expect(message(() => new WithPrototype(second))).toBe(
        "TypeError: Cannot redefine property: prototype",
      );
    });

    test("a field named prototype throws after many ordinary objects with the function's own properties took it", () => {
      const target = make();
      for (const _ of Array.from({ length: 2000 })) {
        new WithPrototypeAndConstructor(lookalike(target));
      }
      expect(message(() => new WithPrototypeAndConstructor(target))).toBe(
        "TypeError: Cannot redefine property: prototype",
      );
      expect(Object.getOwnPropertyDescriptor(target, "prototype").configurable).toBe(false);
    });

    test("a field named prototype threw at the top level after many ordinary objects with the function's own properties took it", () => {
      expect(afterLookalikesAtTopLevel[label]["own constructor"]).toBe(
        "TypeError: Cannot redefine property: prototype",
      );
    });

    test("a field named prototype whose value takes number work threw at the top level after many ordinary objects took it", () => {
      expect(afterLookalikesAtTopLevel[label]["number work"]).toBe(
        "TypeError: Cannot redefine property: prototype",
      );
    });

    test("a field named prototype whose value takes number work throws right after an ordinary object took it", () => {
      const target = make();
      new WithNumberWorkPrototype(lookalike(target));
      expect(message(() => new WithNumberWorkPrototype(target))).toBe(
        "TypeError: Cannot redefine property: prototype",
      );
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
