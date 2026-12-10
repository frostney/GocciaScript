/*---
description: Enum members must have Number, String, or Symbol values
features: [enum-declaration]
---*/

test("rejects boolean value", () => {
  expect(() => {
    enum E { A = true }
  }).toThrow(TypeError);
});

test("rejects null value", () => {
  expect(() => {
    enum E { A = null }
  }).toThrow(TypeError);
});

test("rejects undefined value", () => {
  expect(() => {
    enum E { A = undefined }
  }).toThrow(TypeError);
});

test("rejects object value", () => {
  expect(() => {
    enum E { A = {} }
  }).toThrow(TypeError);
});

test("rejects array value", () => {
  expect(() => {
    enum E { A = [] }
  }).toThrow(TypeError);
});

test("rejects function value", () => {
  expect(() => {
    enum E { A = () => {} }
  }).toThrow(TypeError);
});

test("the value check names the member", () => {
  expect(() => {
    enum E { A = 1, B = {} }
  }).toThrow(new TypeError("Enum member 'B' must be a number, string, or symbol"));
});

test("the value check runs after every initializer", () => {
  const ran = [];

  expect(() => {
    enum E { A = (ran.push("A"), {}), B = (ran.push("B"), 2) }
  }).toThrow(TypeError);
  expect(ran).toEqual(["A", "B"]);
});

test("the value check names the first member in declaration order whose value is refused", () => {
  expect(() => {
    enum E { b = {}, "1" = [] }
  }).toThrow(new TypeError("Enum member 'b' must be a number, string, or symbol"));
});

test("a member is refused once an earlier initializer froze the object the enum's name refers to", () => {
  expect(() => {
    enum E { A = (Object.freeze(E), 1), B = 2 }
  }).toThrow(TypeError);
});

test("a member is refused when an earlier initializer made a non-configurable property of its name", () => {
  expect(() => {
    enum E { A = (Object.defineProperty(E, "B", { value: 9 }), 1), B = 2 }
  }).toThrow(TypeError);
});

test("a member that a later initializer deleted through the enum's name is refused by name", () => {
  expect(() => {
    enum E { A = 1, B = (delete E.A, 2) }
  }).toThrow(new TypeError("Enum member 'A' was deleted before the enum was made"));
});
