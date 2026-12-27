// Differential suite S — .each and .for tables. Vitest decides:
// goccia's .each targets @vitest/runner's each, which spreads a row only when
// every row of the table is an array, reads the table through its every and
// forEach (.for through forEach alone), and reads a template as
// formatTemplateString does. The title tests below fail on purpose, so the
// failed-test names compare the titles too.

const fail = () => {
  throw new Error("title");
};
const seen = [];
const record = (label) => (...args) => {
  seen.push([label, args]);
};

describe("each rows", () => {
  test.each([[1, 2], [3]])("arrays", record("arrays"));
  test.each([[1, 2], 3])("mixed", record("mixed"));
  test.each([[1, 2], { a: 1 }])("mixed object", record("mixed object"));
  test.each([undefined, null])("undefined and null", record("undefined and null"));
  test.each([[1], , [2]])("holes", record("holes"));
  test.each([, 1])("a hole before a scalar", record("a hole before a scalar"));
  test.each([{ length: 1, 0: "a" }])("array-like row", record("array-like row"));
  test.each({
    every: (f) => f([1]),
    forEach: (f) => f([1], 0),
  })("a table with its own every and forEach", record("own methods"));
  test.each`
    a | b
    ${1} | ${[2]}
    ${3}
  `("template", record("template"));
  test.each([1, 2], 3)("an array with more arguments", record("more arguments"));
  test("passed each row whole unless every row is an array", () => {
    expect(seen).toEqual([
      ["arrays", [1, 2]],
      ["arrays", [3]],
      ["mixed", [[1, 2]]],
      ["mixed", [3]],
      ["mixed object", [[1, 2]]],
      ["mixed object", [{ a: 1 }]],
      ["undefined and null", [undefined]],
      ["undefined and null", [null]],
      ["holes", [1]],
      ["holes", [2]],
      ["a hole before a scalar", [1]],
      ["array-like row", [{ length: 1, 0: "a" }]],
      ["own methods", [1]],
      ["template", [{ a: 1, b: [2] }]],
      ["more arguments", [{ 12: 3 }]],
    ]);
  });
});

describe("for items", () => {
  const items = [];
  const keep = (label) => (item) => {
    items.push([label, item]);
  };
  test.for([[1], , [2]])("for holes", keep("holes"));
  test.for([[1, 2], 3])("for mixed", keep("mixed"));
  test.for({ forEach: (f) => f([1], 0) })("for its own forEach", keep("own forEach"));
  test.for([1, 2], 3)("for an array with more arguments", keep("more arguments"));
  test.for`
    a | b
    ${1} | ${2}
    ${3}
  `("for a template with a short row", keep("template"));
  test("passed each item whole, read through forEach alone", () => {
    expect(items).toEqual([
      ["holes", [1]],
      ["holes", [2]],
      ["mixed", [1, 2]],
      ["mixed", 3],
      ["own forEach", [1]],
      ["more arguments", { 12: 3 }],
      ["template", { a: 1, b: 2 }],
    ]);
  });
});

describe("each titles", () => {
  test.each([
    [1, "a", { b: 1 }],
    [2, "b", [3]],
  ])("arrays %# %$ %s %i %j %o %% $0 $1 end", fail);
  test.each([[1, 2], 3])("mixed %s %i $0", fail);
  test.each([[1], , [2]])("holes %#", fail);
  test.for([[1], , [2]])("for holes %# %s", fail);
  test.each([{ a: 1, b: { c: 2 } }, { a: "x" }])("object $a $b.c %s", fail);
  test.each`
    a | b
    ${1} | ${"x"}
    ${[2]} | ${{ c: 1 }}
  `("template $a $b", fail);
});

describe("each modifiers", () => {
  test.skip.each([[1], 2])("skipped %s", fail);
  test.todo.each([[1], [2]])("todo %s");
  test.skipIf(true).each([[1]])("skipIf %s", fail);
  test.runIf(false).each([[1]])("runIf %s", fail);
  describe.skip.each([[1], 2])("skipped suite %s", () => {
    test("in a skipped suite", fail);
  });
  describe.todo.each([[1]])("todo suite %s");
  describe.each([[1, 2], 3])("suite %s", (...args) => {
    test("got its row whole", () => {
      expect(args.length).toBe(1);
    });
  });
});
