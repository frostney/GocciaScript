/*---
description: ambient declarations (`declare`) are parsed and ignored at runtime
features: [types-as-comments]
---*/

declare const env: {
  mode: string;
  flags: Record<string, boolean>;
};
declare let counter: number;
declare var legacy: string;
declare function greet(name: string): void;
declare class Widget<T extends { id: string }> {
  render(): void;
}
declare abstract class Shape {}
declare enum Color { Red, Green }
declare const enum Size { Small, Large }
declare module "virtual:assets" {
  const url: string;
  export default url;
}
declare module "side-effect";
declare global {
  interface Window {
    app: unknown;
  }
}
declare namespace Lib.Inner {
  const version: string;
}
declare type Alias = string;
declare interface Shaped {
  area(): number;
}

test("every ambient form is skipped and binds nothing", () => {
  expect(typeof env).toBe("undefined");
  expect(typeof greet).toBe("undefined");
  expect(typeof Widget).toBe("undefined");
  expect(typeof Color).toBe("undefined");
  expect(typeof Lib).toBe("undefined");
});

test("code after ambient declarations runs", () => {
  const value = 41;
  expect(value + 1).toBe(42);
});

test("declare stays an identifier when no declaration follows it", () => {
  const declare = (input) => input * 2;
  expect(declare(21)).toBe(42);
  const table = { declare: 1 };
  expect(table.declare).toBe(1);
});

test("declare followed by a division or a division assignment is an expression", () => {
  let declare = 8;
  expect(declare / 2).toBe(4);
  declare /= 2;
  expect(declare / 2 / 2).toBe(1);
});

test("without ASI a declared interface's name may be on the line after the keyword", () => {
  declare interface
  Sized {
    size: number;
  }

  expect(typeof Sized).toBe("undefined");
});

test("without ASI a declared type alias's name may be on the line after the keyword", () => {
  declare type
  Id = string | number;

  expect(typeof Id).toBe("undefined");
});

test("without ASI a declared type alias named from may have its name on the line after the keyword", () => {
  const from = 1;
  declare type
  from = string;

  expect(from).toBe(1);
});

test("without ASI a declared namespace's name may be on the line after the keyword", () => {
  declare namespace
  Tools {
    const version: string;
  }

  expect(typeof Tools).toBe("undefined");
});

test("without ASI a declared module's name may be on the line after the keyword", () => {
  declare module
  "virtual:next-line" {
    const url: string;
  }

  const after = 1;
  expect(after).toBe(1);
});
