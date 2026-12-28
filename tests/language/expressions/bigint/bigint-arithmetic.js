/*---
description: BigInt arithmetic operations
features: [bigint]
---*/

test("addition", () => {
  expect(1n + 2n).toBe(3n);
  expect(0n + 0n).toBe(0n);
});

test("subtraction", () => {
  expect(5n - 3n).toBe(2n);
  expect(3n - 5n).toBe(-2n);
});

test("multiplication", () => {
  expect(3n * 4n).toBe(12n);
  expect(0n * 100n).toBe(0n);
});

test("division truncates toward zero", () => {
  expect(7n / 2n).toBe(3n);
  expect(-7n / 2n).toBe(-3n);
});

test("modulo sign follows dividend", () => {
  expect(7n % 3n).toBe(1n);
  expect(-7n % 3n).toBe(-1n);
});

test("division and remainder by a divisor of more than 64 bits", () => {
  const a = 0xd2c663d797ff0f600ff0b3f951f9837dd32d6d7n;
  const b = 0x439986571864522ae12d7b6fn;
  expect(a / b).toBe(3594793514452865456n);
  expect(a % b).toBe(6905273531386253776385399687n);
  expect(-a / b).toBe(-3594793514452865456n);
  expect(-a % b).toBe(-6905273531386253776385399687n);
  expect((a / b) * b + (a % b)).toBe(a);
  expect((a * b) / b).toBe(a);
  expect((a * b) % b).toBe(0n);
});

test("exponentiation", () => {
  expect(2n ** 10n).toBe(1024n);
  expect(2n ** 0n).toBe(1n);
});

test("unary negation", () => {
  expect(-42n).toBe(-42n);
  expect(-(-42n)).toBe(42n);
});
