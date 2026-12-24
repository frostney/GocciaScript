// what value prints as when a snapshot serializer calls its printer with settings over its config
export const printedWith = (settings, value) => {
  const box = { value };
  let text;
  expect.addSnapshotSerializer({
    test: (v) => v === box,
    serialize(v, config, indentation, depth, refs, printer) {
      text = printer(v.value, { ...config, ...settings }, indentation, depth, refs);
      return "printed";
    },
  });
  expect(box).toMatchInlineSnapshot(`printed`);
  return text;
};
