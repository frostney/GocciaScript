/*---
description: as Type and as const assertions are parsed and ignored at runtime
features: [types-as-comments]
---*/

test("as type assertion", () => {
  const x = 42 as number;
  expect(x).toBe(42);
});

test("as const assertion", () => {
  const x = 42 as const;
  expect(x).toBe(42);
});

test("as assertion in expression", () => {
  const arr = [1, 2, 3];
  const len = (arr as Array<number>).length;
  expect(len).toBe(3);
});

test("as assertion with string type", () => {
  const val = "hello" as string;
  expect(val).toBe("hello");
});

test("as const with array", () => {
  const colors = ["red", "green", "blue"] as const;
  expect(colors.length).toBe(3);
  expect(colors[0]).toBe("red");
});

test("as const with object", () => {
  const config = { port: 3000, host: "localhost" } as const;
  expect(config.port).toBe(3000);
});

test("as assertion does not swallow arithmetic operators", () => {
  const x = (10 as number) + 5;
  expect(x).toBe(15);
});

test("as assertion with multiplication", () => {
  const x = (6 as number) * 7;
  expect(x).toBe(42);
});

test("pattern-matching is follows an as typeof is assertion", () => {
  const is = 5;
  expect(5 as typeof is is 5).toBe(true);
});

test("pattern-matching is follows a standalone as is assertion", () => {
  type is = number;
  expect(5 as is is 5).toBe(true);
});

test("pattern-matching is follows a standalone as out assertion", () => {
  type out = number;
  expect(5 as out is 5).toBe(true);
});

test("pattern-matching is follows a standalone as declare assertion", () => {
  type declare = number;
  expect(5 as declare is 5).toBe(true);
});

test("as assertion after a private-name membership test", () => {
  class Marked {
    #mark = 1;

    static has(value) {
      return #mark in value as boolean;
    }
  }

  expect(Marked.has(new Marked())).toBe(true);
  expect(Marked.has({})).toBe(false);
});

test("as assertion on a private member before in tests the field value as the property key", () => {
  class Holder {
    #key = "k";

    has(target) {
      return this.#key as string in target;
    }
  }

  const holder = new Holder();
  expect(holder.has({ k: 1 })).toBe(true);
  expect(holder.has(holder)).toBe(false);
});
