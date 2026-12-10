/*---
description: A public class field on a function is defined by the function's own properties, its prototype included whether or not it was read
features: [classes, class-fields-public, generators, async-iteration, Proxy, Object.defineProperty, Reflect.defineProperty]
---*/

// ES2026 §7.3.32 DefineField step 6.b defines a public field with
// CreateDataPropertyOrThrow (§7.3.6), which throws a TypeError when the
// receiver's [[DefineOwnProperty]] returns false (§10.1.6.3
// ValidateAndApplyPropertyDescriptor: a non-configurable property cannot be
// replaced by the field's configurable one). A class's prototype is not
// writable and not configurable (§10.2.6 MakeClassConstructor via §15.7.14
// ClassDefinitionEvaluation), and a generator method's and an async generator
// method's is not configurable (§15.5.4, §15.6.4), whether or not a script has
// read it. An arrow function, an async function, a method, a bound function
// and a built-in function without [[Construct]] have no prototype, so the
// field is defined. A function's name and length are configurable: the field
// replaces them. A base constructor that returns its argument gives the
// derived class's fields that argument.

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

const fieldDescriptor = {
  value: 5,
  writable: true,
  enumerable: true,
  configurable: true,
};

const message = (call) => {
  try {
    call();
  } catch (error) {
    return `${error.name}: ${error.message}`;
  }
  return "no error";
};

const withPrototype = {
  "a class": () => class {},
  "a generator method": () => ({ *method() {} }).method,
  "an async generator method": () => ({ async *method() {} }).method,
  "a built-in constructor": () => Map,
};

for (const [label, make] of Object.entries(withPrototype)) {
  describe(`${label}, which has a prototype`, () => {
    test("a field named prototype throws when prototype was never read", () => {
      const target = make();
      expect(message(() => new WithPrototype(target))).toBe(
        "TypeError: Cannot redefine property: prototype",
      );
      const desc = Object.getOwnPropertyDescriptor(target, "prototype");
      expect(typeof desc.value).toBe("object");
      expect(desc.enumerable).toBe(false);
      expect(desc.configurable).toBe(false);
    });

    test("a field named prototype throws when prototype was read first", () => {
      const target = make();
      const proto = target.prototype;
      expect(message(() => new WithPrototype(target))).toBe(
        "TypeError: Cannot redefine property: prototype",
      );
      expect(target.prototype).toBe(proto);
    });

    test("a computed field named prototype throws", () => {
      expect(message(() => new WithComputedPrototype(make()))).toBe(
        "TypeError: Cannot redefine property: prototype",
      );
    });
  });
}

test("a generator method's prototype keeps its attributes after the refused field", () => {
  const target = ({ *method() {} }).method;
  expect(() => new WithPrototype(target)).toThrow(TypeError);
  const desc = Object.getOwnPropertyDescriptor(target, "prototype");
  expect(Object.getPrototypeOf(desc.value)).toBe(
    Object.getPrototypeOf(({ *other() {} }).other.prototype),
  );
  expect(desc.writable).toBe(true);
  expect(desc.enumerable).toBe(false);
  expect(desc.configurable).toBe(false);
});

const withoutPrototype = {
  "an arrow function": () => () => 1,
  "an async arrow function": () => async () => 1,
  "a method": () => ({ method() {} }).method,
  "a bound function": () => (() => 1).bind(null),
  "a built-in function": () => Math.max,
};

for (const [label, make] of Object.entries(withoutPrototype)) {
  test(`${label}, which has no prototype, takes a field named prototype`, () => {
    const target = make();
    expect(Object.hasOwn(target, "prototype")).toBe(false);
    new WithPrototype(target);
    expect(Object.getOwnPropertyDescriptor(target, "prototype")).toEqual(
      fieldDescriptor,
    );
  });
}

test("a computed field named prototype is defined on an arrow function", () => {
  const target = () => 1;
  new WithComputedPrototype(target);
  expect(Object.getOwnPropertyDescriptor(target, "prototype")).toEqual(
    fieldDescriptor,
  );
});

test("a field named prototype on a non-extensible arrow function throws", () => {
  const target = Object.preventExtensions(() => 1);
  expect(message(() => new WithPrototype(target))).toBe(
    "TypeError: Cannot define property prototype, object is not extensible",
  );
});

test("a field named prototype is defined on an ordinary object", () => {
  const target = {};
  new WithPrototype(target);
  expect(Object.getOwnPropertyDescriptor(target, "prototype")).toEqual(
    fieldDescriptor,
  );
});

test("a field on a frozen object throws", () => {
  const target = Object.freeze({});
  expect(() => new WithPrototype(target)).toThrow(TypeError);
  expect(Object.hasOwn(target, "prototype")).toBe(false);
});

test("a field named name or length replaces a class's own value", () => {
  class Fields extends Base {
    name = "field";
    length = 9;
  }
  class Target {
    constructor(a, b) {}
  }
  new Fields(Target);
  expect(Target.name).toBe("field");
  expect(Target.length).toBe(9);
  expect(Object.getOwnPropertyDescriptor(Target, "length")).toEqual({
    value: 9,
    writable: true,
    enumerable: true,
    configurable: true,
  });
  expect(delete Target.length).toBe(true);
  expect(Object.hasOwn(Target, "length")).toBe(false);
});

test("a field named name replaces an arrow function's own name", () => {
  class Named extends Base {
    name = "field";
  }
  const target = (a) => a;
  new Named(target);
  expect(target.name).toBe("field");
  expect(Object.getOwnPropertyDescriptor(target, "name").enumerable).toBe(true);
  expect(delete target.name).toBe(true);
});

test("a field on a proxy calls its defineProperty trap once with the field's descriptor", () => {
  const calls = [];
  const target = new Proxy(
    {},
    {
      defineProperty(object, property, desc) {
        calls.push([property, desc]);
        return Reflect.defineProperty(object, property, desc);
      },
    },
  );
  new WithPrototype(target);
  expect(calls).toEqual([["prototype", fieldDescriptor]]);
});

test("a field on a proxy of a function calls the trap once and its refusal throws", () => {
  const calls = [];
  const target = new Proxy(class {}, {
    defineProperty(object, property, desc) {
      calls.push(property);
      return Reflect.defineProperty(object, property, desc);
    },
  });
  expect(() => new WithPrototype(target)).toThrow(TypeError);
  expect(calls).toEqual(["prototype"]);
});

test("a generator method's prototype descriptor reads the same before and after its first read", () => {
  const target = ({ *method() {} }).method;
  const first = Object.getOwnPropertyDescriptor(target, "prototype");
  const proto = target.prototype;
  const second = Object.getOwnPropertyDescriptor(target, "prototype");
  expect(first.value).toBe(proto);
  expect(second).toEqual(first);
  expect(first.writable).toBe(true);
  expect(first.enumerable).toBe(false);
  expect(first.configurable).toBe(false);
});
