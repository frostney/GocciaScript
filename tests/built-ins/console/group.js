import { watchedValues } from "./helpers/watched-values.js";

test("console.group exists and returns undefined", () => {
  expect(typeof console.group).toBe("function");
  expect(console.group("group label")).toBeUndefined();
});

test("console.group runs no getter, setter or Proxy trap of what it prints (#2834)", () => {
  const { values, ran } = watchedValues();
  console.group(...values);
  console.groupEnd();
  expect(ran).toEqual([]);
});

test("console.groupCollapsed runs no getter, setter or Proxy trap of what it prints (#2834)", () => {
  const { values, ran } = watchedValues();
  console.groupCollapsed(...values);
  console.groupEnd();
  expect(ran).toEqual([]);
});
