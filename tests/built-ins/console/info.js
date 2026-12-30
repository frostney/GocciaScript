import { watchedValues } from "./helpers/watched-values.js";

test("console.info exists and returns undefined", () => {
  expect(typeof console.info).toBe("function");
  expect(console.info("test info")).toBeUndefined();
});

test("console.info runs no getter, setter or Proxy trap of what it prints (#2834)", () => {
  const { values, ran } = watchedValues();
  console.info(...values);
  expect(ran).toEqual([]);
});
