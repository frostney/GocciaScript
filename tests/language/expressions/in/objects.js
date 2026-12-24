test("in operator with objects", () => {
  const obj = {
    name: "test",
    age: 25,
    "special-key": "value",
    0: "zero",
    1: "one",
  };

  // String properties
  expect("name" in obj).toBe(true);
  expect("age" in obj).toBe(true);
  expect("special-key" in obj).toBe(true);
  expect("missing" in obj).toBe(false);

  // Numeric properties (as strings and numbers)
  expect("0" in obj).toBe(true);
  expect(0 in obj).toBe(true);
  expect("1" in obj).toBe(true);
  expect(1 in obj).toBe(true);
  expect("2" in obj).toBe(false);
  expect(2 in obj).toBe(false);

  // Empty string
  expect("" in obj).toBe(false);
});

test("in operator with objects with prototype", () => {
  const obj = Object.create({
    name: "test",
    age: 25,
  });

  expect("name" in obj).toBe(true);
  expect("age" in obj).toBe(true);
  expect("missing" in obj).toBe(false);
});

test("in operator with computed properties access in objects", () => {
  const obj = {
    name: "test",
    age: 25,
  };

  const computed = "name";
  expect(computed in obj).toBe(true);

  const computed2 = "age";
  expect(computed2 in obj).toBe(true);

  const computed3 = "missing";
  expect(computed3 in obj).toBe(false);
});

test("in operator in empty object", () => {
  const obj = {};
  expect("anything" in obj).toBe(false);
});

test("in operator with symbol keys", () => {
  const sym = Symbol("key");
  const other = Symbol("other");
  const obj = { [sym]: "value" };
  expect(sym in obj).toBe(true);
  expect(other in obj).toBe(false);
});

test("in operator with symbol keys in arrays", () => {
  const sym = Symbol("tag");
  const arr = [1, 2, 3];
  arr[sym] = "tagged";
  expect(sym in arr).toBe(true);
  expect(Symbol("missing") in arr).toBe(false);
});

test("in operator with Symbol.for keys", () => {
  const sym = Symbol.for("global");
  const obj = { [sym]: "registered" };
  expect(Symbol.for("global") in obj).toBe(true);
  expect(Symbol("global") in obj).toBe(false);
});

test("in operator with getter and setter properties", () => {
  const obj = {
    get readOnly() { return 42; },
    set writeOnly(_v) {},
    get readWrite() { return 1; },
    set readWrite(_v) {},
    data: "hello",
  };

  expect("readOnly" in obj).toBe(true);
  expect("writeOnly" in obj).toBe(true);
  expect("readWrite" in obj).toBe(true);
  expect("data" in obj).toBe(true);
  expect("missing" in obj).toBe(false);
});

test("private method presence checks the receiver brand without invoking method", () => {
  let count = 0;

  class Class {
    #method() {
      count++;
    }

    static hasMethod(value) {
      return #method in value;
    }
  }

  expect(Class.hasMethod({})).toBe(false);
  expect(Class.hasMethod(new Class())).toBe(true);
  expect(count).toBe(0);
});

test("private accessor presence checks the receiver brand without invoking getter", () => {
  let count = 0;

  class Class {
    get #accessor() {
      count++;
      return count;
    }

    static hasAccessor(value) {
      return #accessor in value;
    }
  }

  expect(Class.hasAccessor({})).toBe(false);
  expect(Class.hasAccessor(new Class())).toBe(true);
  expect(count).toBe(0);
});

test("static private field presence checks the class and no instance or subclass", () => {
  class Class {
    static #field = 1;

    static hasField(value) {
      return #field in value;
    }
  }

  class Derived extends Class {}

  expect(Class.hasField(Class)).toBe(true);
  expect(Class.hasField(new Class())).toBe(false);
  expect(Class.hasField(Derived)).toBe(false);
});

test("private setter presence checks the receiver brand without reading the accessor", () => {
  class Class {
    set #accessor(value) {}

    static hasAccessor(value) {
      return #accessor in value;
    }
  }

  expect(Class.hasAccessor({})).toBe(false);
  expect(Class.hasAccessor(new Class())).toBe(true);
});

// #1326: these names once matched the engine's private storage keys.
test("in finds own properties named like private storage keys", () => {
  const obj = { "#slot:a": 1, "#brand:b": 2, "#initialized:c": 3 };
  expect("#slot:a" in obj).toBe(true);
  expect("#brand:b" in obj).toBe(true);
  expect("#initialized:c" in obj).toBe(true);
  expect("#slot:missing" in obj).toBe(false);
  const key = "#slot:a";
  expect(key in obj).toBe(true);
});

test("a string named like a private storage key does not test a private field", () => {
  class Branded {
    #mark = 1;
    static hasMark(value) {
      return #mark in value;
    }
    static hasString(value) {
      return "#slot:0$mark" in value;
    }
  }
  const branded = new Branded();
  expect(Branded.hasMark(branded)).toBe(true);
  expect(Branded.hasString(branded)).toBe(false);
});

test("in sees prototype on unread generator methods and classes, and stays false on callables without one", () => {
  const genMethod = ({ *m() {} }).m;
  Object.setPrototypeOf(genMethod, null);
  expect("prototype" in genMethod).toBe(true);
  expect("prototype" in Object.create(genMethod)).toBe(true);
  expect("prototype" in new Proxy(genMethod, {})).toBe(true);
  expect(typeof genMethod.prototype).toBe("object");

  const asyncGenMethod = ({ async *m() {} }).m;
  Object.setPrototypeOf(asyncGenMethod, null);
  expect("prototype" in asyncGenMethod).toBe(true);
  expect("prototype" in Object.create(asyncGenMethod)).toBe(true);

  class Example {}
  expect("prototype" in Example).toBe(true);
  expect("prototype" in Object.create(Example)).toBe(true);

  const withoutProto = [
    () => {},
    async () => {},
    ({ m() {} }).m,
    ({ async m() {} }).m,
    Object.getOwnPropertyDescriptor({ get x() {} }, "x").get,
    Object.getOwnPropertyDescriptor({ set x(_v) {} }, "x").set,
    Example.bind(null),
  ];
  for (const fn of withoutProto) {
    expect("prototype" in fn).toBe(false);
    expect("prototype" in Object.create(fn)).toBe(false);
  }
});
