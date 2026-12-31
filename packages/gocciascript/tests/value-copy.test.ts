/** Copies of values, without the engine. */

import { expect, test } from "bun:test";
import {
  createValueReader,
  encodeValue,
  fromBytes,
  toBytes,
} from "../src/value-copy";

const copy = (value: unknown) => {
  const reader = createValueReader(
    fromBytes(toBytes(encodeValue(value, 1_000_000))),
  );
  const read = reader.value();
  expect(reader.atEnd()).toBe(true);
  return read;
};

test("what a copy can hold comes back as it was", () => {
  for (const value of [
    undefined,
    null,
    true,
    false,
    0,
    -0,
    1.5,
    -1e308,
    Number.NaN,
    Number.POSITIVE_INFINITY,
    "",
    "grün 😀 \0 :",
    "\ud800",
    -(2n ** 80n),
    [],
    [1, [undefined, null], "x"],
    { a: { b: [1] }, "": 2, 7: 3 },
    new Date(0),
    new Uint8Array([]),
    Uint8Array.of(0, 255, 10),
    Uint8Array.of(0, 255, 10, 216),
  ])
    expect(copy(value)).toEqual(value);
  expect(Object.is(copy(-0), -0)).toBe(true);
  expect(`${copy(new Date(Number.NaN))}`).toBe("Invalid Date");
});

test("a hole is undefined, and bytes are a Uint8Array", () => {
  expect(copy(Object.assign([], { 1: 1 }))).toStrictEqual([undefined, 1]);
  const { buffer } = Uint8Array.of(1, 2, 3, 4);
  expect(copy(buffer)).toEqual(Uint8Array.of(1, 2, 3, 4));
  expect(copy(new Uint8Array(buffer, 1, 2))).toEqual(Uint8Array.of(2, 3));
  expect(copy(new DataView(buffer, 2))).toEqual(Uint8Array.of(3, 4));
});

test("an error keeps its name and message, and nothing else", () => {
  const error = Object.assign(new RangeError("too far"), { secret: "/home/x" });
  const copied = copy(error) as Error;
  expect(copied).toBeInstanceOf(RangeError);
  expect(copied.message).toBe("too far");
  expect(encodeValue(error, 1000)).toBe("e0:s10:RangeErrors7:too far");
  const named = copy(
    Object.assign(new Error("no"), { name: "HttpError" }),
  ) as Error;
  expect(named).toBeInstanceOf(Error);
  expect(`${named}`).toBe("HttpError: no");
});

test("an instance is copied as an object with its own properties", () => {
  class User {
    name = "Ada";
    get shout() {
      return this.name.toUpperCase();
    }
  }
  expect(copy(new User())).toStrictEqual({ name: "Ada" });
});

test("a key named __proto__ is a property like any other", () => {
  const value = JSON.parse('{"__proto__":{"admin":true}}');
  const copied = copy(value) as object;
  expect(Object.keys(copied)).toEqual(["__proto__"]);
  expect(Object.getPrototypeOf(copied)).toBe(Object.prototype);
});

test("properties named by numbers are properties like any other", () => {
  const value = { 0: "a", 1: "b", 40: 1, 1023: [2], 4294967295: 3, "040": 4 };
  expect(copy(value)).toStrictEqual(value);
  expect(Object.getOwnPropertyDescriptors(copy(value))).toEqual(
    Object.getOwnPropertyDescriptors(value),
  );
});

test("what cannot be copied is a TypeError that names it", () => {
  const cycle: unknown[] = [];
  cycle.push([cycle]);
  let deep: unknown = 0;
  for (let i = 0; i < 1100; i++) deep = [deep];
  for (const [value, name] of [
    [() => {}, "a function"],
    [Symbol("x"), "a symbol"],
    [new Map(), "a Map"],
    [{ in: [new Set()] }, "a Set"],
    [/x/, "a RegExp"],
    [Promise.resolve(), "a Promise"],
    [cycle, "a cycle"],
    [deep, "a value nested too deeply"],
  ] as const)
    expect(() => encodeValue(value, 1_000_000)).toThrow(
      new TypeError(`${name} cannot be passed to a script`),
    );
  const twice = {};
  expect(copy([twice, twice])).toEqual([{}, {}]);
});

test("a copy is no larger than the script's memory", () => {
  // what the engine counts too: a value 8, an object 64 and a large one 256
  // more than their characters
  for (const [value, size] of [
    ["12345", 8 + 8],
    [[], 72 + 3],
    [[null, 1], 72 + 3 + 9 + 25],
    [{ a: null }, 72 + 3 + 8 + 4 + 9],
    [new Date(0), 72 + 17],
    [new Uint8Array(5), 328 + 3 + 3],
    [new Error("no"), 328 + 3 + 8 + 5],
  ] as const) {
    encodeValue(value, size);
    expect(() => encodeValue(value, size - 1)).toThrow(RangeError);
  }
  expect(() => encodeValue(new Array(2 ** 32 - 1), 1000)).toThrow(RangeError);
});

test("text that is no copy is refused", () => {
  for (const text of [
    "",
    "z",
    "s5:abc",
    "s:abc",
    "s-1:",
    "s1",
    "d123",
    "dxxxxxxxxxxxxxxxx",
    "a999999999:n",
    "o1:n",
    "o1:s1:a",
    "b9:x",
    "e0:n",
    "ix:1",
  ])
    expect(() => createValueReader(text).value()).toThrow();
});
