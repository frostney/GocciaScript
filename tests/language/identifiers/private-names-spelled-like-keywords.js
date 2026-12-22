/*---
description: >
  A private name spelled like a keyword keeps the early errors of any other
features: [classes, private-fields, private-methods]
---*/

// ES2026 §15.7.1 and §13.5.1.1. The `#` and its name are one token (§12.7).

describe("early errors of private names spelled like keywords", () => {
  test.each([
    ["an undeclared name", "class C { m() { return this.#in; } }"],
    ["a name outside a class", "this.#in"],
    ["a name declared twice", "class C { #in; #in; }"],
    ["a field and a method of one name", "class C { #var; #var() {} }"],
    ["two getters", "class C { get #var() {} get #var() {} }"],
    ["delete", "class C { #in; m() { delete this.#in; } }"],
    ["the name constructor", "class C { #constructor; }"],
    ["a space after the # of a read", "class C { #in; m() { return this.# in; } }"],
    ["a space after the # of a field", "class C { # in; }"],
    ["a string after the #", "class C { #'in'; }"],
    ["a number after the #", "class C { #1; }"],
    ["a name alone", "class C { #in; m() { return #in; } }"],
  ])("%s", (_, source) => {
    expect(() => new Function(source)).toThrow(SyntaxError);
  });
});
