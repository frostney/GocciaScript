// The texts are Vitest 4.1.10's.
test.each([
  [true, [1, 2], "[1, 2]"],
  [true, [], "[]"],
  [false, [1, 2], "Arguments [1, 2,]"],
])("a snapshot serializer's printer with min %s prints the arguments object of %j as %s", (min, values, text) => {
  const args = (function () { return arguments; })(...values);
  let printed;
  expect.addSnapshotSerializer({
    test: (v) => v === args,
    serialize(v, config, indentation, depth, refs, printer) {
      const settings = { ...config, plugins: [], min, indent: "", spacingInner: " ", spacingOuter: "" };
      printed = printer(v, settings, indentation, depth, refs);
      return "printed";
    },
  });

  expect(args).toMatchInlineSnapshot(`printed`);
  expect(printed).toBe(text);
});
