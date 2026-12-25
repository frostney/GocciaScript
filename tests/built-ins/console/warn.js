import { watchedValues } from "./helpers/watched-values.js";

test("console.warn exists and returns undefined", () => {
  expect(typeof console.warn).toBe("function");
  expect(console.warn("test warning")).toBeUndefined();
});

test("console.warn runs no getter, setter or Proxy trap of what it prints (#2834)", () => {
  const { values, ran } = watchedValues();
  console.warn(...values);
  expect(ran).toEqual([]);
});
