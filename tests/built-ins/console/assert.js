import { watchedValues } from "./helpers/watched-values.js";

test("console.assert exists and returns undefined", () => {
  expect(typeof console.assert).toBe("function");
  expect(console.assert(true, "should not print")).toBeUndefined();
  expect(console.assert(false, "should print")).toBeUndefined();
});

test("console.assert runs no getter, setter or Proxy trap of what it prints (#2834)", () => {
  const { values, ran } = watchedValues();
  console.assert(false, ...values);
  expect(ran).toEqual([]);
});
