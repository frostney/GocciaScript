import { watchedValues } from "./helpers/watched-values.js";

test("console.trace exists and returns undefined", () => {
  expect(typeof console.trace).toBe("function");
  expect(console.trace("test trace")).toBeUndefined();
});

test("console.trace runs no getter, setter or Proxy trap of what it prints (#2834)", () => {
  const { values, ran } = watchedValues();
  console.trace(...values);
  expect(ran).toEqual([]);
});
