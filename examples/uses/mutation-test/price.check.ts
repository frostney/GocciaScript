import { price } from "./price.ts";

const check = (actual: number, expected: number) => {
  if (actual !== expected) throw new Error(`${actual} instead of ${expected}`);
};

check(price(60, true), 55);
check(price(60, false), 60);
check(price(10, true), 10);
