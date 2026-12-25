/*---
description: Verify errors inside JSX expressions report correct original line numbers
features: [jsx]
---*/

import { throwFromJsx } from "./helpers/throw-after-multiline.jsx";
import { throwFromTsx } from "./helpers/throw-after-multiline.tsx";

const createElement = (tag, props, ...children) => ({ tag, props, children });
const Fragment = Symbol("Fragment");

describe("JSX error line numbers", () => {
  test("error in expression child reports original line", () => {
    let caught = false;
    try {
      const el = <div>{undefinedVariable}</div>;
    } catch (e) {
      caught = true;
      expect(e.message).toContain("undefinedVariable");
    }
    expect(caught).toBe(true);
  });

  test("error in attribute expression reports original line", () => {
    let caught = false;
    try {
      const el = <div value={nonExistentVar}></div>;
    } catch (e) {
      caught = true;
      expect(e.message).toContain("nonExistentVar");
    }
    expect(caught).toBe(true);
  });

  // A stack frame's line of this file, read from an error made where it stands.
  const lineOf = (error) => Number(/error-line-numbers\.jsx:(\d+):/.exec(error.stack)[1]);
  const locOf = (error, file = "error-line-numbers.jsx") => {
    const escaped = file.replace(/\./g, "\\.");
    const match = new RegExp(`${escaped}:(\\d+):(\\d+)`).exec(error.stack);
    return match ? { line: Number(match[1]), col: Number(match[2]) } : null;
  };
  const locsOf = (error, file = "error-line-numbers.jsx") => {
    const escaped = file.replace(/\./g, "\\.");
    const re = new RegExp(`${escaped}:(\\d+):(\\d+)`, "g");
    return Array.from(error.stack.matchAll(re), (match) => ({
      line: Number(match[1]),
      col: Number(match[2]),
    }));
  };

  test("a line or paragraph separator written in JSX ends a line, as anywhere in the file", () => {
    const before = new Error();
    const el = <a t="x y">p q</a>;
    const after = new Error();
    expect(el.props.t).toBe("x\u2028y");
    expect(lineOf(after) - lineOf(before)).toBe(4);
  });

  test("a line or paragraph separator a reference decodes to ends no line", () => {
    const before = new Error();
    const el = <a t="x&#x2028;y">p&#x2029;q</a>;
    const after = new Error();
    expect(el.props.t).toBe("x\u2028y");
    expect(lineOf(after) - lineOf(before)).toBe(2);
  });

  test("runtime error on the same line after an element reports its original column", () => {
    const base = lineOf(new Error());
    let caught = null;
    try {
      const e = <p a="1" b="2">x</p>; const y = missingSameLine;
    } catch (e) {
      caught = e;
    }
    expect(locOf(caught)).toEqual({ line: base + 3, col: 49 });
  });

  test("runtime error after multiline JSX text reports original line and column", () => {
    const base = lineOf(new Error());
    let caughtNextLine = null;
    let caughtSameLine = null;
    try {
      const a = <a>
        hello
      </a>;
      const b = missingAfterMultiline;
    } catch (e) {
      caughtNextLine = e;
    }
    try {
      const a = <a>
        hello
      </a>; const b = missingSameLineAfterMultiline;
    } catch (e) {
      caughtSameLine = e;
    }
    expect(locOf(caughtNextLine)).toEqual({ line: base + 7, col: 17 });
    expect(locOf(caughtSameLine)).toEqual({ line: base + 14, col: 23 });
  });

  test("stack trace frames inside a JSX expression child report original lines and columns", () => {
    const base = lineOf(new Error());
    const f = () => { throw new Error("boom"); };
    let caught = null;
    try {
      const x = <p a="1" b="2">text {f()}</p>;
    } catch (e) {
      caught = e;
    }
    expect(locsOf(caught).slice(0, 2)).toEqual([
      { line: base + 1, col: 29 },
      { line: base + 4, col: 38 },
    ]);
  });

  test("stack trace frames after multiline JSX text report original lines and columns", () => {
    const base = lineOf(new Error());
    const a = <a>
      hello
    </a>;
    const f = () => { throw new Error("boom"); };
    let caught = null;
    try {
      f();
    } catch (e) {
      caught = e;
    }
    expect(locsOf(caught).slice(0, 2)).toEqual([
      { line: base + 4, col: 29 },
      { line: base + 7, col: 7 },
    ]);
  });

  test("expression container inside multiline JSX text reports original line and column", () => {
    const base = lineOf(new Error());
    let caught = null;
    try {
      const a = <a>
        hello
        {missingInMultilineChild}
      </a>;
    } catch (e) {
      caught = e;
    }
    expect(locOf(caught)).toEqual({ line: base + 5, col: 10 });
  });

  test("attribute expression, multiline string attribute, spread, shorthand and handler report original positions", () => {
    const base = lineOf(new Error());
    let caughtExpr = null;
    try {
      const a = <p x="1" y={missingAttrExpr} />;
    } catch (e) {
      caughtExpr = e;
    }
    expect(locOf(caughtExpr)).toEqual({ line: base + 3, col: 29 });

    const baseStr = lineOf(new Error());
    let caughtAfterStr = null;
    try {
      const a = <p x="l1
l2" y={missingAfterStr} />;
    } catch (e) {
      caughtAfterStr = e;
    }
    expect(locOf(caughtAfterStr)).toEqual({ line: baseStr + 4, col: 8 });

    const baseSpread = lineOf(new Error());
    let caughtSpread = null;
    try {
      const a = <p
        x="1"
        {...missingSpread}
      />;
    } catch (e) {
      caughtSpread = e;
    }
    expect(locOf(caughtSpread)).toEqual({ line: baseSpread + 5, col: 13 });

    const baseShort = lineOf(new Error());
    let caughtShort = null;
    try {
      const a = <p
        x="1"
        {missingShort}
      />;
    } catch (e) {
      caughtShort = e;
    }
    expect(locOf(caughtShort)).toEqual({ line: baseShort + 5, col: 10 });

    const baseHandler = lineOf(new Error());
    let caughtHandler = null;
    const el = <p
      a="1"
      onClick={() => {
        throw new Error("handler");
      }}
    />;
    try {
      el.props.onClick();
    } catch (e) {
      caughtHandler = e;
    }
    expect(locOf(caughtHandler)).toEqual({ line: baseHandler + 5, col: 15 });
  });

  test("nested elements, fragments, and uppercase or dotted components report original positions", () => {
    const baseNested = lineOf(new Error());
    let caughtNested = null;
    try {
      const a = <div>
        hello
        <span x="1">
          world
          {missingNested}
        </span>
      </div>;
    } catch (e) {
      caughtNested = e;
    }
    expect(locOf(caughtNested)).toEqual({ line: baseNested + 7, col: 12 });

    const baseFrag = lineOf(new Error());
    let caughtFrag = null;
    try {
      const a = <>
        hello
      </>; const b = missingAfterFrag;
    } catch (e) {
      caughtFrag = e;
    }
    expect(locOf(caughtFrag)).toEqual({ line: baseFrag + 5, col: 22 });

    const baseComp = lineOf(new Error());
    let caughtComp = null;
    try {
      const a = <MissingComponent a="1" />;
    } catch (e) {
      caughtComp = e;
    }
    expect(locOf(caughtComp)).toEqual({ line: baseComp + 3, col: 18 });

    const baseDotted = lineOf(new Error());
    let caughtDotted = null;
    try {
      const a = <MissingNamespace.Child a="1" />;
    } catch (e) {
      caughtDotted = e;
    }
    expect(locOf(caughtDotted)).toEqual({ line: baseDotted + 3, col: 18 });
  });

  test("imported JSX and TSX modules report original positions across frames", () => {
    const base = lineOf(new Error());
    let caughtJsx = null;
    let caughtTsx = null;
    try {
      const el = <p a="1" b="2">{throwFromJsx()}</p>;
    } catch (e) {
      caughtJsx = e;
    }
    try {
      const el = <p a="1" b="2">{throwFromTsx()}</p>;
    } catch (e) {
      caughtTsx = e;
    }
    expect(locOf(caughtJsx, "throw-after-multiline.jsx")).toEqual({ line: 6, col: 43 });
    expect(locOf(caughtJsx)).toEqual({ line: base + 4, col: 34 });
    expect(locOf(caughtTsx, "throw-after-multiline.tsx")).toEqual({ line: 6, col: 50 });
    expect(locOf(caughtTsx)).toEqual({ line: base + 9, col: 34 });
  });
});
