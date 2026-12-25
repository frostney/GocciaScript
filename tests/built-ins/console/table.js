import { watchedValues } from "./helpers/watched-values.js";

test("console.table exists and returns undefined", () => {
  expect(typeof console.table).toBe("function");
  expect(console.table([1, 2, 3])).toBeUndefined();
});

test("console.table prints as console.log does, and runs no getter, setter or Proxy trap (#2834)", () => {
  const { values, ran } = watchedValues();
  console.table(values);
  values.forEach((v) => console.table(v));
  expect(ran).toEqual([]);
});
