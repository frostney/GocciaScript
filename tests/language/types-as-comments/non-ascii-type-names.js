/*---
description: An annotation's type name is one token whatever characters above U+007F it holds, and white space above U+007F separates tokens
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

  test("a name mixing ASCII and letters above U+00FF is one token, so its array annotation is enforced", () => {
    // `keyof日本` was split into `keyof`, `日` and `本`, read as the keyof operator, and its array check skipped
    type keyof日本 = number;
    expect(() => {
      let x: keyof日本[] = 1;
    }).toThrow(TypeError);
  });

  test("a name of letters above U+00FF in an array annotation is enforced as an ASCII one is", () => {
    type 日本 = number;
    type Ab = number;
    expect(() => {
      let x: 日本[] = 1;
    }).toThrow(TypeError);
    expect(() => {
      let y: Ab[] = 1;
    }).toThrow(TypeError);
  });

  test("white space above U+007F separates an annotation's tokens as a space does", () => {
    // an ideographic space (U+3000) between the name and its brackets
    expect(() => {
      let x: number　[] = 1;
    }).toThrow(TypeError);
  });

  test("a name of letters above U+00FF still compiles", () => {
    type 日本 = number;
    let y: 日本 = 2;
    expect(y).toBe(2);
  });
});
