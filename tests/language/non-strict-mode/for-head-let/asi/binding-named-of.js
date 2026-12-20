/*---
description: In non-strict mode with automatic semicolon insertion a for head that starts with let of declares a binding named of
features: [compat-non-strict-mode, compat-asi, compat-var, compat-for-in-loop, compat-traditional-for-loop]
---*/

test("let of declares the binding of a for-of loop", () => {
  const seen = [];

  for (let of of [9, 8]) seen.push(of);

  expect(seen).toEqual([9, 8]);
});

test("let of declares the binding of a for-in loop", () => {
  const seen = [];

  for (let of in { a: 1, b: 2 }) seen.push(of);

  expect(seen).toEqual(["a", "b"]);
});

test("let of with an initializer declares the counter of a traditional loop", () => {
  const readers = [];

  for (let of = 0; of < 2; of++) readers.push(() => of);

  expect(readers.map((read) => read())).toEqual([0, 1]);
});

test("let of without an initializer declares a binding of the loop", () => {
  var of = "outer";
  const seen = [];

  for (let of; ; ) {
    seen.push(of);
    of = "inner";
    break;
  }

  expect(seen).toEqual([undefined]);
  expect(of).toBe("outer");
});

test("let of starts a list of declarations", () => {
  const seen = [];

  for (let of, n = 1; n < 3; n++) {
    of = n * 2;
    seen.push(of);
  }

  expect(seen).toEqual([2, 4]);
});

test("let of declares the binding of a for await loop", async () => {
  const seen = [];

  for await (let of of [Promise.resolve(9), 8]) seen.push(of);

  expect(seen).toEqual([9, 8]);
});

test("let of takes a pattern filter", () => {
  const seen = [];
  const items = [{ kind: "a", value: 1 }, { kind: "b", value: 2 }];

  for (let of is { kind: "a" } of items) seen.push(of.value);

  expect(seen).toEqual([1]);
});

test("a line break between let and of does not end the declaration", () => {
  const seen = [];

  for (let
    of of [9, 8]) seen.push(of);

  expect(seen).toEqual([9, 8]);
});

test("a line break after the name of does not end the declaration", () => {
  const seen = [];

  for (let of
    of [9, 8]) seen.push(of);

  expect(seen).toEqual([9, 8]);
});

test("a comment between let and of does not end the declaration", () => {
  const seen = [];

  for (let /* the name */ of /* the keyword */ of [9, 8]) seen.push(of);

  expect(seen).toEqual([9, 8]);
});

test("a name of written with an escape is declared", () => {
  const seen = [];

  for (let \u006ff of [9, 8]) seen.push(of);

  expect(seen).toEqual([9, 8]);
});
