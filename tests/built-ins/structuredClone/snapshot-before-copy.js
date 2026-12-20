/*---
description: structuredClone takes an object's or an array's enumerable own keys, and a Map's or a Set's entries, before it reads the first value
features: [structuredClone, Map, Set]
---*/

// HTML StructuredSerializeInternal copies "each key in EnumerableOwnProperties(value, key)", a list that is whole
// before the first value is read, and reads a key's value only when HasOwnProperty(value, key) is still true. A getter
// that runs during the copy can therefore remove a key from the copy only by deleting it.

const getterAt = (target, key, get) => Object.defineProperty(target, key, { get, enumerable: true, configurable: true });

describe("an object's keys", () => {
  test("a later key an earlier getter makes non-enumerable is still copied", () => {
    const source = {
      get first() {
        Object.defineProperty(source, "later", { enumerable: false });
        return 1;
      },
      later: 2,
    };

    expect(Object.getOwnPropertyNames(structuredClone(source))).toEqual(["first", "later"]);
  });

  test("a later key an earlier getter makes enumerable is not copied", () => {
    const source = {
      get first() {
        Object.defineProperty(source, "later", { enumerable: true });
        return 1;
      },
    };
    Object.defineProperty(source, "later", { value: 2, enumerable: false, configurable: true });

    const clone = structuredClone(source);

    expect(Object.getOwnPropertyNames(clone)).toEqual(["first"]);
    expect(Object.keys(source)).toEqual(["first", "later"]);
  });

  test("a later key an earlier getter deletes is skipped", () => {
    const source = {
      get first() {
        delete source.later;
        return 1;
      },
      later: 2,
      last: 3,
    };

    expect(Object.getOwnPropertyNames(structuredClone(source))).toEqual(["first", "last"]);
  });

  test("a later key an earlier getter deletes is skipped where the prototype has a property of that name", () => {
    const source = Object.create({ later: "from the prototype" });
    getterAt(source, "first", () => {
      delete source.later;
      return 1;
    });
    source.later = 2;

    const clone = structuredClone(source);

    expect(source.later).toBe("from the prototype");
    expect(Object.getOwnPropertyNames(clone)).toEqual(["first"]);
  });

  test("a key an earlier getter adds is not copied", () => {
    const source = {
      get first() {
        source.added = 3;
        return 1;
      },
      later: 2,
    };

    const clone = structuredClone(source);

    expect(Object.getOwnPropertyNames(clone)).toEqual(["first", "later"]);
    expect(Object.keys(source)).toEqual(["first", "later", "added"]);
  });

  test("a later key an earlier getter redefines as an accessor is read through its getter", () => {
    let calls = 0;
    const source = {
      get first() {
        getterAt(source, "later", () => {
          calls++;
          return "from the getter";
        });
        return 1;
      },
      later: 2,
    };

    const clone = structuredClone(source);

    expect(clone.later).toBe("from the getter");
    expect(calls).toBe(1);
  });

  test("a later key an earlier getter deletes and defines again, not enumerable, is copied", () => {
    const source = {
      get first() {
        delete source.later;
        Object.defineProperty(source, "later", { value: "defined again", enumerable: false, configurable: true });
        return 1;
      },
      later: 2,
    };

    const clone = structuredClone(source);

    expect(Object.getOwnPropertyDescriptor(clone, "later")).toEqual({
      value: "defined again",
      writable: true,
      enumerable: true,
      configurable: true,
    });
  });

  test("a key a getter of a nested object makes non-enumerable is still copied", () => {
    const source = {
      nested: {
        get inner() {
          Object.defineProperty(source, "later", { enumerable: false });
          return 1;
        },
      },
      later: 2,
    };

    expect(Object.getOwnPropertyNames(structuredClone(source))).toEqual(["nested", "later"]);
  });

  test("a nested object's keys are taken when the copy reaches it", () => {
    const nested = { kept: 1, hidden: 2 };
    const source = {
      get first() {
        Object.defineProperty(nested, "hidden", { enumerable: false });
        return 1;
      },
      nested,
    };

    expect(Object.getOwnPropertyNames(structuredClone(source).nested)).toEqual(["kept"]);
  });

  test("a Symbol key is never copied and its getter does not run", () => {
    let calls = 0;
    const symbol = Symbol("key");
    const source = { named: 1 };
    getterAt(source, symbol, () => {
      calls++;
      return 2;
    });

    const clone = structuredClone(source);

    expect(Reflect.ownKeys(clone)).toEqual(["named"]);
    expect(calls).toBe(0);
  });

  test("integer keys are read first in ascending order, then the other keys in the order they were made", () => {
    const reads = [];
    const source = {};
    for (const key of ["b", "2", "a", "10", "1", "-1", "01", "4294967294", "4294967295", "1.5"]) {
      getterAt(source, key, () => {
        reads.push(key);
        return key;
      });
    }
    const expected = ["1", "2", "10", "4294967294", "b", "a", "-1", "01", "4294967295", "1.5"];

    const clone = structuredClone(source);

    expect(reads).toEqual(expected);
    expect(Object.keys(clone)).toEqual(expected);
  });
});

describe("an array's keys", () => {
  test("a later index an earlier getter makes non-enumerable is still copied", () => {
    const source = ["zero", "one", "two"];
    getterAt(source, 0, () => {
      Object.defineProperty(source, 1, { enumerable: false });
      return "zero";
    });

    const clone = structuredClone(source);

    expect(Object.getOwnPropertyNames(clone)).toEqual(["0", "1", "2", "length"]);
    expect(clone[1]).toBe("one");
  });

  test("a later index an earlier getter makes enumerable is not copied", () => {
    const source = ["zero", "one", "two"];
    Object.defineProperty(source, 1, { enumerable: false });
    getterAt(source, 0, () => {
      Object.defineProperty(source, 1, { enumerable: true });
      return "zero";
    });

    const clone = structuredClone(source);

    expect(Object.getOwnPropertyNames(clone)).toEqual(["0", "2", "length"]);
    expect(clone.length).toBe(3);
  });

  test("a later index an earlier getter deletes is a hole in the clone", () => {
    const source = ["zero", "one", "two"];
    getterAt(source, 0, () => {
      delete source[1];
      return "zero";
    });

    const clone = structuredClone(source);

    expect(Object.getOwnPropertyNames(clone)).toEqual(["0", "2", "length"]);
    expect(clone.length).toBe(3);
  });

  test("an element an earlier getter pushes is not copied", () => {
    const source = ["zero", "one"];
    getterAt(source, 0, () => {
      source.push("pushed");
      return "zero";
    });

    const clone = structuredClone(source);

    expect(Object.getOwnPropertyNames(clone)).toEqual(["0", "1", "length"]);
    expect(clone.length).toBe(2);
    expect(source.length).toBe(3);
  });

  test("a named key an earlier getter adds is not copied", () => {
    const source = ["zero", "one"];
    getterAt(source, 0, () => {
      source.added = "named";
      return "zero";
    });

    expect(Object.getOwnPropertyNames(structuredClone(source))).toEqual(["0", "1", "length"]);
  });

  test("a later index an earlier getter redefines as an accessor is read through its getter", () => {
    let calls = 0;
    const source = ["zero", "one"];
    getterAt(source, 0, () => {
      getterAt(source, 1, () => {
        calls++;
        return "from the getter";
      });
      return "zero";
    });

    const clone = structuredClone(source);

    expect(clone[1]).toBe("from the getter");
    expect(calls).toBe(1);
  });

  test("a later index an earlier getter deletes and defines again, not enumerable, is copied", () => {
    const source = ["zero", "one", "two"];
    getterAt(source, 0, () => {
      delete source[1];
      Object.defineProperty(source, 1, { value: "defined again", enumerable: false, configurable: true });
      return "zero";
    });

    const clone = structuredClone(source);

    expect(Object.getOwnPropertyDescriptor(clone, "1")).toEqual({
      value: "defined again",
      writable: true,
      enumerable: true,
      configurable: true,
    });
  });

  test("indexes a getter cuts off by shortening the array are holes, and the clone keeps the first length", () => {
    const source = ["zero", "one", "two"];
    getterAt(source, 0, () => {
      source.length = 1;
      return "zero";
    });

    const clone = structuredClone(source);

    expect(Object.getOwnPropertyNames(clone)).toEqual(["0", "length"]);
    expect(clone.length).toBe(3);
  });

  test("a Symbol key is never copied and its getter does not run", () => {
    let calls = 0;
    const symbol = Symbol("key");
    const source = ["zero"];
    getterAt(source, symbol, () => {
      calls++;
      return 2;
    });

    const clone = structuredClone(source);

    expect(Reflect.ownKeys(clone)).toEqual(["0", "length"]);
    expect(calls).toBe(0);
  });

  test("indexes are read first in ascending order, then the other keys in the order they were made", () => {
    const reads = [];
    const source = [];
    for (const key of ["b", "2", "a", "10", "1", "-1", "01", "4294967294", "4294967295", "1.5"]) {
      getterAt(source, key, () => {
        reads.push(key);
        return key;
      });
    }
    const expected = ["1", "2", "10", "4294967294", "b", "a", "-1", "01", "4294967295", "1.5"];

    const clone = structuredClone(source);

    expect(reads).toEqual(expected);
    expect(Object.keys(clone)).toEqual(expected);
    expect(clone.length).toBe(4294967295);
  });

  test("the length is not copied as a key: the clone's is the array's own", () => {
    const source = ["zero", "one"];
    source.named = "kept";

    const clone = structuredClone(source);

    expect(Object.keys(clone)).toEqual(["0", "1", "named"]);
    expect(Object.getOwnPropertyDescriptor(clone, "length")).toEqual({
      value: 2,
      writable: true,
      enumerable: false,
      configurable: false,
    });
  });
});

describe("a Map's entries", () => {
  test("an entry added while an earlier entry is copied is not copied", () => {
    const source = new Map();
    source.set("first", {
      get value() {
        source.set("added", 2);
        return 1;
      },
    });

    const clone = structuredClone(source);

    expect([...clone.keys()]).toEqual(["first"]);
    expect([...source.keys()]).toEqual(["first", "added"]);
  });

  test("an entry deleted while an earlier entry is copied is still copied", () => {
    const source = new Map();
    source.set("first", {
      get value() {
        source.delete("later");
        return 1;
      },
    });
    source.set("later", 2);

    const clone = structuredClone(source);

    expect([...clone]).toEqual([["first", { value: 1 }], ["later", 2]]);
    expect(source.has("later")).toBe(false);
  });
});

describe("a Set's entries", () => {
  test("a value added while an earlier value is copied is not copied", () => {
    const source = new Set();
    source.add({
      get value() {
        source.add("added");
        return 1;
      },
    });

    const clone = structuredClone(source);

    expect([...clone]).toEqual([{ value: 1 }]);
    expect(source.has("added")).toBe(true);
  });

  test("a value deleted while an earlier value is copied is still copied", () => {
    const source = new Set();
    source.add({
      get value() {
        source.delete("later");
        return 1;
      },
    });
    source.add("later");

    const clone = structuredClone(source);

    expect([...clone]).toEqual([{ value: 1 }, "later"]);
    expect(source.has("later")).toBe(false);
  });
});
