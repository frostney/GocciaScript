/*---
description: An annotation whose type name has a character from U+0080 to U+00FF is read to its end
features: [types-as-comments, strict-type-enforcement]
---*/

describe("a non-ASCII type name", () => {
  // `Café` reached the name branch of the annotation's tokens and then failed the name test, so the tokenizer never
  // advanced and compiling the file did not end
  test("a Latin-1 letter in a type name does not stop the annotation's tokens", () => {
    type Café = number;
    let x: Café = 1;
    expect(x).toBe(1);
  });

  test("a name of letters above U+00FF still compiles", () => {
    type 日本 = number;
    let y: 日本 = 2;
    expect(y).toBe(2);
  });
});
