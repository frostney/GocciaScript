/*---
description: Logical not regular expressions after function declarations with void and generic return types inside arrow parameter defaults
features: [compat-function, types-as-comments, arrow-function, default-parameters, regexp]
---*/

describe("logical not after typed function declaration blocks inside scans", () => {
  test("function declaration with void return type followed by logical not", () => {
    const f = (a: number = (() => {
      let ran = 0;
      function g(): void {} !/}/.test("}") || (ran = 1);
      return ran;
    })()) => a;

    expect(f()).toBe(1);
  });

  test("function declaration with generic return type ending in single angle bracket followed by logical not", () => {
    const f = (a: number = (() => {
      let ran = 0;
      function g(): Array<number> { return []; } !/}/.test("}") || (ran = 1);
      return ran;
    })()) => a;

    expect(f()).toBe(1);
  });

  test("function declaration with nested generic return type ending in double angle bracket followed by logical not", () => {
    const f = (a: number = (() => {
      let ran = 0;
      function g(): Promise<Array<number>> { return null as any; } !/}/.test("}") || (ran = 1);
      return ran;
    })()) => a;

    expect(f()).toBe(1);
  });

  test("function declaration with triple-nested generic return type ending in triple angle bracket followed by logical not", () => {
    type Box<T> = { v: T };
    const f = (a: number = (() => {
      let ran = 0;
      function g(): Box<Box<Box<number>>> { return null as any; } !/}/.test("}") || (ran = 1);
      return ran;
    })()) => a;

    expect(f()).toBe(1);
  });
});
