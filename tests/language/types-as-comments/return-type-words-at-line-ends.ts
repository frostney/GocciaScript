/*---
description: A word such as `keyof` at the end of a line, after a ':' that can start a return type, is a name where no type and '=>' follow
features: [types-as-comments]
---*/

// The parser reads on from the ':' to learn which of the two it is, as a type.
// What it read is a block, or ends in a template's '}', when it is a name, and
// has to be read again (#4191).
const pick = 1;
const other = 2;
const unique = 3;
const keyof = 4;

describe("a word that a type can go on after, at the end of a line", () => {
  test("before a block and a regular expression that holds a '=>'", () => {
    let value: { [() => { pick ? (other) : unique
{ k: pick } /a => [)]/.test("x"); }]: 1 } = 1;

    expect(value).toBe(1);
  });

  test("before the '}' of a template in a return type", () => {
    const make = (p = (): (`${pick extends other ? (pick) : keyof
{}}${{ [((pick<other> / pick))]: 1 }}`) => 7) => p;

    expect(make()()).toBe(7);
  });

  test("before the type's operand", () => {
    const own = (q): keyof
{ [(pick / other)]: 1 } => q;
    const nested = (q): keyof
{ [((r): unique
symbol => r)]: 1 } => q;

    expect(own(5)).toBe(5);
    expect(nested(6)).toBe(6);
  });

  test("in a conditional in a function's body", () => {
    const name = () => pick ? (other) : keyof
;

    expect(name()).toBe(2);
  });

  // The '>=' is the list's '>' and the '=' of the '=>' after it.
  test("before a list whose '>' touches the '=>'", () => {
    const called = (value) => ["called", value];
    const inGroup = called<{ [((q): keyof
called<1>=> { let inner = 1; })]: 1 }>(2);
    const inTemplate = called<{ [`${((q): q is
called<1>=> { let inner = 1; })}`]: readonly
{ k: pick } }>(3);

    expect(inGroup).toEqual(["called", 2]);
    expect(inTemplate).toEqual(["called", 3]);
  });
});
