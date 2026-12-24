import { watchedValues } from "./helpers/watched-values.js";

test("console.dir exists and returns undefined", () => {
  expect(typeof console.dir).toBe("function");
  expect(console.dir({ a: 1 })).toBeUndefined();
});

test("console.dir runs no getter, setter or Proxy trap of what it prints (#2834)", () => {
  const { values, ran } = watchedValues();
  values.forEach((v) => console.dir(v));
  expect(ran).toEqual([]);
});
