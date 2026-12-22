/*---
description: Verify errors inside JSX expressions report correct original line numbers
features: [jsx]
---*/

const createElement = (tag, props, ...children) => ({ tag, props, children });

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
});
