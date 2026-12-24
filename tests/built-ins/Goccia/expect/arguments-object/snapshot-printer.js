// The texts are Vitest 4.1.10's.
test.each([
  [true, "[1, 2]"],
  [false, "Arguments [1, 2,]"],
])("a snapshot serializer's printer with min %s prints an arguments object as %s", (min, text) => {
  const args = (function () { return arguments; })(1, 2);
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
