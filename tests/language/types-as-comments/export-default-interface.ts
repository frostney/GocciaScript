/*---
description: export default interface declares a type, so it is erased as export interface is and gives the module no default export
features: [modules, default-exports, types-as-comments]
---*/

import * as interfaceOnly from "./helpers/default-interface-only.ts";
import * as endsFile from "./helpers/default-interface-ends-file.ts";
import NamedAfterInterface from "./helpers/default-interface-before-class.ts";
import NamedBeforeInterface from "./helpers/default-interface-after-class.ts";
import triangle from "./helpers/default-interface-beside-named-default.ts";
import interfaceValue from "./helpers/default-interface-named-value.ts";

// `export` is only valid at module scope, so the forms are declared here
// rather than inside their tests. A constant follows each form, and the test
// of the form reads it: a form that took more than its own text would take
// the constant with it.
// TypeScript's parser takes every form here. Its checker merges the
// default-exported interfaces of one module into one declaration, and so
// reports the type parameter lists that differ between them (TS2428); it also
// refuses `let` and `static` as names in a module (TS1214) and an empty type
// argument list (TS1099), which GocciaScript, checking no types, erases.
interface Base { value: number }

export default interface EmptyBody {}

const afterEmptyBody = 1;

export default interface OneMember { value: number }

const afterOneMember = 2;

export default interface TypeParameters<T, U extends object = {}> { first: T; second: U }

const afterTypeParameters = 3;

export default interface ExtendsList extends Base, Array<{ id: string }> {}

const afterExtendsList = 4;

export default interface SeveralLines {
  point: { x: number; y: number };
  pair: [number, { label: string }];
  lookup: Map<string, Array<Set<number>>>;
  handler: (event: { type: string }) => void;
  choice: number extends string ? { yes: true } : { no: false };
  key: `id-${string}`;
  method<T>(value: T): { boxed: T };
}

const afterSeveralLines = 5;

export default
interface AfterDefault {}

const afterBreakAfterDefault = 6;

export default interface
AfterInterface {}

const afterBreakAfterInterface = 7;

export default interface AfterName
{}

const afterBreakAfterName = 8;

export default interface BeforeBody<T> extends Base
{}

const afterBreakBeforeBody = 9;

export
default
interface
EveryToken
<T>
extends
Base
{
}

const afterBreakAtEveryToken = 10;

export /* 1 */ default /* 2 */ interface /* 3 */ Commented /* 4 */ <T> /* 5 */ extends /* 6 */ Base /* 7 */ { /* 8 */ }

const afterBlockComments = 11;

export default // a comment to the end of the line
interface // another
LineCommented // and one more
{}

const afterLineComments = 12;

export default interface /* a comment that
holds a line break */ BrokenByComment {}

const afterCommentWithLineBreak = 13;

// `as` and `from` name an interface where its type parameters, its `extends`
// or its body follows them.
export default interface as { value: number }

const afterNameAs = 14;

export default interface from<T> extends Base { other: T }

const afterNameFrom = 15;

// So do `let` and `static`: GocciaScript does not check a declared name
// against the words strict code reserves.
export default interface let { value: number }

const afterNameLet = 20;

export default interface static extends Base {}

const afterNameStatic = 21;

export default interface EmptyTypeParameters<> {}

const afterEmptyTypeParameters = 16;

// The head is read as after `export interface` (#3089): an entry of the
// `extends` list is a name or a qualified name, whose parts after a `.` may be
// reserved words, with or without type arguments, and a word reserved only in
// strict code is a name there. What a type argument list holds is not checked.
export default interface QualifiedNames<T> extends Base, shapes.Shape<T[]>, shapes.class {}

const afterQualifiedNames = 17;

export default interface StrictModeWordEntry extends let {}

const afterStrictModeWordEntry = 18;

export default interface EmptyTypeArguments extends Base<> {}

const afterEmptyTypeArguments = 19;

// The code after each of these forms counts when it runs, and the counter is
// read before the form and after that code, so each test sees only what
// followed its own form.
let calls = 0;
const call = (): void => {
  calls++;
};

const callsBeforeSameLine = calls;

export default interface SameLine {} call();

const callsAfterSameLine = calls;
const callsBeforeSemicolon = calls;

export default interface WithSemicolon {}; call();

const callsAfterSemicolon = calls;
const callsBeforeParenthesis = calls;

export default interface BeforeParenthesis {}
(call)();

const callsAfterParenthesis = calls;
const callsBeforeRegExp = calls;

export default interface BeforeRegExp {} /call/.test("call") && call();

const callsAfterRegExp = calls;

describe("export default interface", () => {
  test("an interface with an empty body is erased", () => {
    expect(afterEmptyBody).toBe(1);
  });

  test("an interface with a member is erased", () => {
    expect(afterOneMember).toBe(2);
  });

  test("type parameters with a constraint and an object type default are erased", () => {
    expect(afterTypeParameters).toBe(3);
  });

  test("an extends list with an object type in its type arguments is erased", () => {
    expect(afterExtendsList).toBe(4);
  });

  test("members over several lines with nested braces, brackets and closing angles are erased", () => {
    expect(afterSeveralLines).toBe(5);
  });

  test("a line break after default", () => {
    expect(afterBreakAfterDefault).toBe(6);
  });

  test("a line break after interface", () => {
    expect(afterBreakAfterInterface).toBe(7);
  });

  test("a line break after the name", () => {
    expect(afterBreakAfterName).toBe(8);
  });

  test("a line break before the body, after type parameters and an extends list", () => {
    expect(afterBreakBeforeBody).toBe(9);
  });

  test("a line break after every token", () => {
    expect(afterBreakAtEveryToken).toBe(10);
  });

  test("a block comment between every two tokens", () => {
    expect(afterBlockComments).toBe(11);
  });

  test("a line comment after default, interface and the name", () => {
    expect(afterLineComments).toBe(12);
  });

  test("a comment that holds a line break between interface and the name", () => {
    expect(afterCommentWithLineBreak).toBe(13);
  });

  test("an interface named as", () => {
    expect(afterNameAs).toBe(14);
  });

  test("an interface named from, with type parameters and an extends list", () => {
    expect(afterNameFrom).toBe(15);
  });

  test("an interface named let", () => {
    expect(afterNameLet).toBe(20);
  });

  test("an interface named static, with an extends list", () => {
    expect(afterNameStatic).toBe(21);
  });

  test("an empty type parameter list", () => {
    expect(afterEmptyTypeParameters).toBe(16);
  });

  test("an extends list of qualified names with type arguments and a reserved word after a dot", () => {
    expect(afterQualifiedNames).toBe(17);
  });

  test("a word reserved only in strict code as an entry of the extends list", () => {
    expect(afterStrictModeWordEntry).toBe(18);
  });

  test("an empty type argument list in the extends list, which is not checked (#2828)", () => {
    expect(afterEmptyTypeArguments).toBe(19);
  });

  test("a statement on the line of the closing brace runs", () => {
    expect(callsAfterSameLine - callsBeforeSameLine).toBe(1);
  });

  test("a semicolon after the closing brace is an empty statement, and the statement after it runs", () => {
    expect(callsAfterSemicolon - callsBeforeSemicolon).toBe(1);
  });

  test("a parenthesis on the next line starts a statement of its own", () => {
    expect(callsAfterParenthesis - callsBeforeParenthesis).toBe(1);
  });

  test("a slash after the closing brace starts a regular expression", () => {
    expect(callsAfterRegExp - callsBeforeRegExp).toBe(1);
  });
});

describe("export default interface and the module's exports", () => {
  test("the module gets no default export from it", () => {
    expect(Object.keys(interfaceOnly)).toEqual(["sides"]);
    expect("default" in interfaceOnly).toBe(false);
  });

  test("a default import of such a module does not link", async () => {
    const linking = import("./helpers/default-interface-importer.ts");

    await expect(linking).rejects.toThrow(SyntaxError);
    await expect(linking).rejects.toThrow('has no export named "default"');
  });

  test("a default export of a name declared only as an interface still fails as an undeclared name", async () => {
    // TypeScript erases `export default D;` when `D` names only a type. Here
    // the interface binds nothing, so the export reads a name with no binding.
    const evaluating = import("./helpers/default-export-of-interface-name.ts");

    await expect(evaluating).rejects.toThrow(ReferenceError);
    await expect(evaluating).rejects.toThrow("D is not defined");
  });

  test("an interface that ends the file, with no line break after it, is erased", () => {
    expect(Object.keys(endsFile)).toEqual(["kept"]);
  });

  test("a class after an interface of its name is the default export", () => {
    expect(NamedAfterInterface.name).toBe("Named");
    expect(new NamedAfterInterface().label).toBe("class after interface");
  });

  test("a class before an interface of its name is the default export", () => {
    expect(NamedBeforeInterface.name).toBe("Named");
    expect(new NamedBeforeInterface().label).toBe("class before interface");
  });

  test("a value exported as default beside the interface is the default export", () => {
    expect(triangle).toEqual({ sides: 3 });
  });

  test("a value whose name starts with interface is exported as before", () => {
    expect(interfaceValue).toBe(7);
  });
});
