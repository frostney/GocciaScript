import { watchedValues } from "./helpers/watched-values.js";

test("console.error exists and returns undefined", () => {
  expect(typeof console.error).toBe("function");
  expect(console.error("test error")).toBeUndefined();
});

test("console.error runs no getter, setter or Proxy trap of what it prints (#2834)", () => {
  const { values, ran } = watchedValues();
  console.error(...values);
  expect(ran).toEqual([]);
});
