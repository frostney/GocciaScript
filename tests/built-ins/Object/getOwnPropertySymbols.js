/*---
description: Object.getOwnPropertySymbols returns own symbol-keyed properties
features: [Object.getOwnPropertySymbols]
---*/

test("returns empty array for object without symbol properties", () => {
  const obj = { a: 1, b: 2 };
  expect(Object.getOwnPropertySymbols(obj)).toEqual([]);
});

test("returns symbol keys", () => {
  const s1 = Symbol("first");
  const s2 = Symbol("second");
  const obj = { [s1]: 1, [s2]: 2, regular: 3 };
  const symbols = Object.getOwnPropertySymbols(obj);
  expect(symbols.length).toBe(2);
  expect(symbols).toContain(s1);
  expect(symbols).toContain(s2);
});

test("does not include string-keyed properties", () => {
  const sym = Symbol("key");
  const obj = { [sym]: "symbol", stringKey: "string" };
  const symbols = Object.getOwnPropertySymbols(obj);
  expect(symbols.length).toBe(1);
  expect(symbols[0]).toBe(sym);
});

test("returns empty array for empty object", () => {
  expect(Object.getOwnPropertySymbols({})).toEqual([]);
});

test("works with Symbol.iterator", () => {
  const obj = { [Symbol.iterator]: "iter" };
  const symbols = Object.getOwnPropertySymbols(obj);
  expect(symbols.length).toBe(1);
  expect(symbols[0]).toBe(Symbol.iterator);
});

test("with number coerces to empty array", () => {
  expect(Object.getOwnPropertySymbols(42)).toEqual([]);
});

test("with boolean coerces to empty array", () => {
  expect(Object.getOwnPropertySymbols(true)).toEqual([]);
});

test("with string coerces to empty array", () => {
  expect(Object.getOwnPropertySymbols("str")).toEqual([]);
});

test("throws for null", () => {
  expect(() => Object.getOwnPropertySymbols(null)).toThrow(TypeError);
});

test("throws for undefined", () => {
  expect(() => Object.getOwnPropertySymbols(undefined)).toThrow(TypeError);
});

test("lists only the symbols of an array, a typed array and a String object", () => {
  const a = Symbol("a");
  const b = Symbol("b");
  const array = Object.assign([1, 2, 3], { [b]: 1, x: 2, [a]: 3 });
  const typed = Object.assign(new Uint8Array(3), { [a]: 1 });
  const string = Object.assign(new String("abc"), { [b]: 1 });
  expect(Object.getOwnPropertySymbols(array)).toEqual([b, a]);
  expect(Object.getOwnPropertySymbols(typed)).toEqual([a]);
  expect(Object.getOwnPropertySymbols(string)).toEqual([b]);
});

test("lists non-enumerable symbols and a deleted symbol no more", () => {
  const a = Symbol("a");
  const b = Symbol("b");
  const o = Object.defineProperty({ [a]: 1 }, b, { value: 2, enumerable: false });
  expect(Object.getOwnPropertySymbols(o)).toEqual([a, b]);
  delete o[a];
  expect(Object.getOwnPropertySymbols(o)).toEqual([b]);
});

test("tells many symbols with one description apart and lists them in the order they were added", () => {
  const symbols = Array.from({ length: 300 }, () => Symbol("same"));
  const registered = Symbol.for("same");
  const obj = { same: "string", [registered]: "registered" };
  symbols.forEach((symbol, i) => {
    obj[symbol] = i;
  });
  expect(Object.getOwnPropertySymbols(obj)).toEqual([registered, ...symbols]);
  expect(symbols.every((symbol, i) => obj[symbol] === i)).toBe(true);
  expect(obj.same).toBe("string");
  expect(obj[Symbol.for("same")]).toBe("registered");
  expect(Symbol("same") in obj).toBe(false);

  // every second one deleted, and the first of them added again at the end
  symbols.filter((_, i) => i % 2 === 0).forEach((symbol) => {
    delete obj[symbol];
  });
  obj[symbols[0]] = "again";
  const odd = symbols.filter((_, i) => i % 2 === 1);
  expect(Object.getOwnPropertySymbols(obj)).toEqual([registered, ...odd, symbols[0]]);
  expect(symbols.every((symbol, i) => obj[symbol] === (i === 0 ? "again" : i % 2 === 1 ? i : undefined))).toBe(true);
});

test("gives each symbol with one description the property it is the first key of", () => {
  const symbols = Array.from({ length: 300 }, () => Symbol("same"));
  const objects = symbols.map((symbol, i) => ({ [symbol]: i, rest: -i }));
  expect(objects.every((obj, i) => obj[symbols[i]] === i && obj.rest === -i)).toBe(true);
  expect(objects.every((obj, i) => Object.getOwnPropertySymbols(obj)[0] === symbols[i])).toBe(true);
  expect(symbols[0] in objects[1]).toBe(false);
});
