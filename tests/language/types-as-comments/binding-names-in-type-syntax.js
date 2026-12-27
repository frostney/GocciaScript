/*---
description: Where type syntax binds a name, a contextual word stays a name, plain or written with an escape, as it is outside types; debugger and an escaped reserved word are refused there as outside types
features: [types-as-comments]
---*/

// `debugger`, however written, and a reserved word written with an escape
// lex as names and are a SyntaxError wherever type syntax binds a name, with
// the message the parser gives for the same name outside types
// (scripts/test-cli-parser.ts). A contextual word is a binding name in
// JavaScript, plain or escaped, and stays one in type syntax; TypeScript's
// parser refuses the escaped form (TS1260).

describe("a contextual word binds a name in type syntax", () => {
  test("in a function type's parameters and its predicate", () => {
    let f: (as: number, from: string, let: boolean, of: unknown) => void;
    let g: (\u0061s: number, fr\u006Fm: string) => void;
    let h: (async: unknown) => async is string;
    let k: (\u0061wait: unknown) => asserts \u0061wait;

    expect([f, g, h, k]).toEqual([undefined, undefined, undefined, undefined]);
  });

  test("as a type parameter, a mapped type's key, an infer name and a tuple's label", () => {
    let a: <from, \u0061s>(x: from) => \u0061s;
    let m: { [static in "k"]: 1 };
    let i: Array<1> extends Array<infer of> ? of : never;
    let t: [as: string, \u0066rom?: number];

    expect([a, m, i, t]).toEqual([undefined, undefined, undefined, undefined]);
  });

  test("as an index signature's parameter and in a binding pattern", () => {
    let o: { [let: string]: number, [\u006Ff: number]: string };
    let p: ({ as, \u0066rom }: { as: 1, from: 2 }) => void;

    expect([o, p]).toEqual([undefined, undefined]);
  });

  test("names written with letters outside ASCII", () => {
    let f: (größe: number) => größe is 1;
    let t: [schlüssel: string];

    expect([f, t]).toEqual([undefined, undefined]);
  });
});
