import { watchedValues } from "./helpers/watched-values.js";

test("console.debug exists and returns undefined", () => {
  expect(typeof console.debug).toBe("function");
  expect(console.debug("test debug")).toBeUndefined();
});

test("console.debug runs no getter, setter or Proxy trap of what it prints (#2834)", () => {
  const { values, ran } = watchedValues();
  console.debug(...values);
  expect(ran).toEqual([]);
});
