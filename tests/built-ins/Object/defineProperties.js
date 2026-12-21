/*---
description: Object.defineProperties
features: [Object.defineProperties]
---*/

test("Object.defineProperties with single property definition", () => {
  const obj = {};
  Object.defineProperties(obj, {
    foo: { value: 42, writable: true, enumerable: true, configurable: true },
  });
  expect(obj.foo).toBe(42);

  const descriptors = Object.getOwnPropertyDescriptor(obj, "foo");
  expect(descriptors.value).toBe(42);
  expect(descriptors.writable).toBe(true);
  expect(descriptors.enumerable).toBe(true);
  expect(descriptors.configurable).toBe(true);
});

test("Object.defineProperties with multiple property definitions", () => {
  const obj = {};

  Object.defineProperties(obj, {
    prop1: {
      value: "first",
      writable: true,
      enumerable: true,
      configurable: true,
    },
    prop2: {
      value: "second",
      writable: false,
      enumerable: true,
      configurable: false,
    },
    prop3: {
      get() {
        return "computed";
      },
      enumerable: false,
      configurable: true,
    },
    prop4: {
      get() {
        return "computed";
      },
      set(value) {
        this.prop4 = value;
      },
      enumerable: true,
      configurable: true,
    },
  });

  expect(obj.prop1).toBe("first");
  expect(obj.prop2).toBe("second");
  expect(obj.prop3).toBe("computed");
  expect(obj.prop4).toBe("computed");

  const descriptors = {
    prop1: Object.getOwnPropertyDescriptor(obj, "prop1"),
    prop2: Object.getOwnPropertyDescriptor(obj, "prop2"),
    prop3: Object.getOwnPropertyDescriptor(obj, "prop3"),
    prop4: Object.getOwnPropertyDescriptor(obj, "prop4"),
  };

  expect(descriptors.prop1.writable).toBe(true);
  expect(descriptors.prop2.writable).toBe(false);
  expect(descriptors.prop3.get).toBeInstanceOf(Function);
  expect(descriptors.prop4.get).toBeInstanceOf(Function);
  expect(descriptors.prop4.set).toBeInstanceOf(Function);

  expect(descriptors.prop1.enumerable).toBe(true);
  expect(descriptors.prop2.enumerable).toBe(true);
  expect(descriptors.prop3.enumerable).toBe(false);
  expect(descriptors.prop4.enumerable).toBe(true);

  expect(descriptors.prop1.configurable).toBe(true);
  expect(descriptors.prop2.configurable).toBe(false);
  expect(descriptors.prop3.configurable).toBe(true);
  expect(descriptors.prop4.configurable).toBe(true);
});

test("Object.defineProperties with empty object", () => {
  const obj = {};
  Object.defineProperties(obj, {});
  expect(obj).toEqual({});
});

test("Object.defineProperties preserves array index descriptor attributes", () => {
  const array = [];

  Object.defineProperties(array, {
    2: {
      value: "two",
      writable: false,
      enumerable: false,
      configurable: false,
    },
  });

  const desc = Object.getOwnPropertyDescriptor(array, "2");
  expect(array.length).toBe(3);
  expect(array[2]).toBe("two");
  expect(desc.value).toBe("two");
  expect(desc.writable).toBe(false);
  expect(desc.enumerable).toBe(false);
  expect(desc.configurable).toBe(false);
  expect(Object.keys(array)).not.toContain("2");
});

test("Object.defineProperties coerces primitive Properties values to objects", () => {
  const target = { existing: 1 };

  expect(Object.defineProperties(target, false)).toBe(target);
  expect(Object.defineProperties(target, 12)).toBe(target);
  expect(Object.defineProperties(target, "")).toBe(target);
  expect(target.existing).toBe(1);
});

test("Object.defineProperties reads enumerable accessor properties from Properties", () => {
  const target = {};
  const properties = {};
  let getterThis;

  Object.defineProperty(properties, "value", {
    get() {
      getterThis = this;
      return { value: 42, enumerable: true };
    },
    enumerable: true,
  });

  Object.defineProperties(target, properties);

  expect(getterThis).toBe(properties);
  expect(target.value).toBe(42);
  expect(Object.keys(target)).toEqual(["value"]);
});

test("Object.defineProperties validates all descriptors before defining any property", () => {
  const target = {};
  const properties = {};

  Object.defineProperty(properties, "valid", {
    value: { value: 1 },
    enumerable: true,
  });
  Object.defineProperty(properties, "invalid", {
    value: { get: 1 },
    enumerable: true,
  });

  expect(() => Object.defineProperties(target, properties)).toThrow(TypeError);
  expect(Object.hasOwn(target, "valid")).toBe(false);
});

test("Object.defineProperties throws for non-empty string Properties", () => {
  const target = {};

  expect(() => Object.defineProperties(target, "hello")).toThrow(TypeError);
  expect(Object.keys(target)).toEqual([]);
});

test("Object.defineProperties defines array length when valueOf triggers a collection", () => {
  const arr = [1, 2, 3, 4, 5];
  let calls = 0;
  const value = {
    valueOf() {
      calls++;
      Goccia.gc();
      return 3;
    },
  };
  Object.defineProperties(arr, { length: { value } });
  expect(arr.length).toBe(3);
  expect(arr[3]).toBeUndefined();
  expect(calls).toBe(2);
});

const definePropsLengthPair = (first, second) => {
  let calls = 0;
  return {
    get calls() {
      return calls;
    },
    valueOf() {
      return calls++ === 0 ? first : second;
    },
  };
};

test("Object.defineProperties defines array length when valueOf returns 1.5 then 1", () => {
  const arr = [1, 2, 3];
  const value = definePropsLengthPair(1.5, 1);
  Object.defineProperties(arr, { length: { value } });
  expect(arr.length).toBe(1);
  expect(value.calls).toBe(2);
});

test("Object.defineProperties defines array length when valueOf returns 2**32 + 1 then 1", () => {
  const arr = [1, 2, 3];
  const value = definePropsLengthPair(2 ** 32 + 1, 1);
  Object.defineProperties(arr, { length: { value } });
  expect(arr.length).toBe(1);
  expect(value.calls).toBe(2);
});

test("Object.defineProperties defines array length when valueOf returns 2**32 then 0", () => {
  const arr = [1, 2];
  const value = definePropsLengthPair(2 ** 32, 0);
  Object.defineProperties(arr, { length: { value } });
  expect(arr.length).toBe(0);
  expect(value.calls).toBe(2);
});

test("Object.defineProperties defines array length when valueOf returns -1 then 2**32 - 1", () => {
  const arr = [];
  const value = definePropsLengthPair(-1, 2 ** 32 - 1);
  Object.defineProperties(arr, { length: { value } });
  expect(arr.length).toBe(2 ** 32 - 1);
  expect(value.calls).toBe(2);
});

test("Object.defineProperties defines array length when valueOf returns NaN then 0", () => {
  const arr = [1, 2];
  const value = definePropsLengthPair(NaN, 0);
  Object.defineProperties(arr, { length: { value } });
  expect(arr.length).toBe(0);
  expect(value.calls).toBe(2);
});

test("Object.defineProperties defines array length when valueOf returns Infinity then 0", () => {
  const arr = [1, 2];
  const value = definePropsLengthPair(Infinity, 0);
  Object.defineProperties(arr, { length: { value } });
  expect(arr.length).toBe(0);
  expect(value.calls).toBe(2);
});

test("Object.defineProperties throws RangeError on array length when valueOf returns 1 then 2", () => {
  const arr = [1, 2, 3];
  const value = definePropsLengthPair(1, 2);
  expect(() => Object.defineProperties(arr, { length: { value } })).toThrow(RangeError);
  expect(value.calls).toBe(2);
  expect(arr.length).toBe(3);
});

test("Object.defineProperties throws RangeError on array length for -1", () => {
  const arr = [1, 2];
  expect(() => Object.defineProperties(arr, { length: { value: -1 } })).toThrow(RangeError);
  expect(arr.length).toBe(2);
});

test("Object.defineProperties throws RangeError on array length when valueOf returns -1 then 0", () => {
  const arr = [1, 2];
  const value = definePropsLengthPair(-1, 0);
  expect(() => Object.defineProperties(arr, { length: { value } })).toThrow(RangeError);
  expect(value.calls).toBe(2);
  expect(arr.length).toBe(2);
});
