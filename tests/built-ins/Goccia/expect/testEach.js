/*---
description: test.each and describe.each spread a row only when every row of the table is an array, read the table through its own every and forEach, and read a template as Vitest 4.1.10's formatTemplateString does
features: [test.each, describe.each]
---*/

const got = [];
const record = (label) => (...args) => {
  got.push([label, args]);
};

describe("test.each rows", () => {
  test.each([[1, 2], [3, 4]])("arrays %i %i", record("arrays"));
  test.each([[1, 2], 3])("mixed %s", record("mixed"));
  test.each([[1, 2], { a: 1 }])("mixed object %s", record("mixed object"));
  test.each([1, "a"])("scalars %s", record("scalars"));
  test.each([undefined, null])("undefined and null %s", record("undefined and null"));
  test.each([[undefined], [null]])("undefined and null in arrays %s", record("undefined and null in arrays"));
  test.each([[[1, 2], [3]], [[4]]])("nested %j", record("nested"));
  test.each([[], []])("empty rows", record("empty rows"));
  test.each([])("empty table", record("empty table"));
  test.each([{ length: 2, 0: "a", 1: "b" }])("array-like row", record("array-like row"));
  test.each(["ab"])("string row %s", record("string row"));
  test.each(Object.freeze([Object.freeze([1, 2])]))("frozen %i %i", record("frozen"));
  test("ran each row, spread only when every row is an array", () => {
    expect(got.splice(0)).toEqual([
      ["arrays", [1, 2]],
      ["arrays", [3, 4]],
      ["mixed", [[1, 2]]],
      ["mixed", [3]],
      ["mixed object", [[1, 2]]],
      ["mixed object", [{ a: 1 }]],
      ["scalars", [1]],
      ["scalars", ["a"]],
      ["undefined and null", [undefined]],
      ["undefined and null", [null]],
      ["undefined and null in arrays", [undefined]],
      ["undefined and null in arrays", [null]],
      ["nested", [[1, 2], [3]]],
      ["nested", [[4]]],
      ["empty rows", []],
      ["empty rows", []],
      ["array-like row", [{ length: 2, 0: "a", 1: "b" }]],
      ["string row", ["ab"]],
      ["frozen", [1, 2]],
    ]);
  });
});

describe("test.each holes", () => {
  // a hole is no row, so it neither counts against spreading nor registers a test
  test.each([[1], , [2]])("arrays around a hole %#", record("arrays around a hole"));
  test.each([, 1])("a scalar after a hole %#", record("a scalar after a hole"));
  test("skipped each hole", () => {
    expect(got.splice(0)).toEqual([
      ["arrays around a hole", [1]],
      ["arrays around a hole", [2]],
      ["a scalar after a hole", [1]],
    ]);
  });
});

describe("test.each tables that change between reads", () => {
  // the table is read twice, by every and then by forEach, as Vitest's is: the first read decides whether to spread
  const getterTable = () => {
    const table = [0];
    let reads = 0;
    Object.defineProperty(table, 0, {
      get() {
        reads++;
        return reads === 1 ? [1, 2] : 5;
      },
      enumerable: true,
    });
    return table;
  };
  const proxyTable = () => {
    let reads = 0;
    return new Proxy([[1, 2], [3]], {
      get(target, key, receiver) {
        if (key === "1") {
          reads++;
          return reads === 1 ? [3] : "x";
        }
        return Reflect.get(target, key, receiver);
      },
    });
  };
  test.each(getterTable())("getter", record("getter"));
  test.each(proxyTable())("proxy", record("proxy"));
  test("spread what the second read gave, as the first read decided", () => {
    expect(got.splice(0)).toEqual([
      ["getter", [5]],
      ["proxy", [1, 2]],
      ["proxy", ["x"]],
    ]);
  });
});

describe("test.each tables that are no array", () => {
  const methodTable = {
    every(fn) {
      return fn([1]) && fn([2]);
    },
    forEach(fn) {
      fn([1], 0);
      fn([2], 7);
    },
  };
  test.each(methodTable)("own every and forEach %#", record("own every and forEach"));
  test("used the table's own every and forEach", () => {
    expect(got.splice(0)).toEqual([
      ["own every and forEach", [1]],
      ["own every and forEach", [2]],
    ]);
  });
  test("reject a table without every and forEach when a test is registered", () => {
    const tables = [{ length: 1, 0: [1] }, new Set([[1]]), "ab", null, undefined, 1];
    tables.forEach((table) => {
      const register = test.each(table);
      expect(() => register("never", () => {})).toThrow(TypeError);
    });
  });
});

describe("test.each templates", () => {
  // a template with no values is no template: the table is its one string, a row passed whole
  test.each`
    a | b
  `("zero rows", record("zero rows"));
  test.each`
    a
    ${1}
    ${[2, 3]}
  `("one column $a", record("one column"));
  test.each`
    a | b
    ${1} | ${2}
    ${3}
  `("a missing last value $a", record("a missing last value"));
  test.each`
    a | b
    ${[1]} | ${{ c: 1 }}
  `("array and object values", record("array and object values"));
  test.each`
    a | b
    ${undefined} | ${null}
  `("undefined and null values", record("undefined and null values"));
  test.each`
    first name | b c |
    ${1} | ${2} | ${3}
  `("spaces and a trailing bar", record("spaces and a trailing bar"));
  test.each`
    a || b
    ${1} | ${2} | ${3}
  `("an empty name", record("an empty name"));
  // any array given more arguments is read as a template: its elements joined are the names
  test.each([1, 2], 3)("an array with more arguments", record("an array with more arguments"));
  test("read each template as Vitest's formatTemplateString", () => {
    expect(got.splice(0)).toEqual([
      ["zero rows", ["\n    a | b\n  "]],
      ["one column", [{ a: 1 }]],
      ["one column", [{ a: [2, 3] }]],
      ["a missing last value", [{ a: 1, b: 2 }]],
      ["array and object values", [{ a: [1], b: { c: 1 } }]],
      ["undefined and null values", [{ a: undefined, b: null }]],
      ["spaces and a trailing bar", [{ firstname: 1, bc: 2, "": 3 }]],
      ["an empty name", [{ a: 1, "": 2, b: 3 }]],
      ["an array with more arguments", [{ 12: 3 }]],
    ]);
  });
});

const suites = [];

describe.each([[1, 2], 3])("mixed suite %s", (...args) => {
  suites.push(["mixed", args]);
});

describe.skip.each([[1, 2]])("skipped suite %i", (...args) => {
  suites.push(["skipped", args]);
  test("is skipped", () => {
    throw new Error("a test in a skipped suite ran");
  });
});

// no function: describe.todo never calls one (#3647), where Vitest does
describe.todo.each([[1], [2]])("todo suite %i");

test.todo.each([[1], [2]])("todo test %i");

test.skip.each([[1], 2])("skipped test %s", () => {
  throw new Error("a skipped test ran");
});

describe("describe.each", () => {
  test("passed mixed rows whole and collected a skipped suite", () => {
    expect(suites).toEqual([
      ["mixed", [[1, 2]]],
      ["mixed", [3]],
      ["skipped", [1, 2]],
    ]);
  });
});
