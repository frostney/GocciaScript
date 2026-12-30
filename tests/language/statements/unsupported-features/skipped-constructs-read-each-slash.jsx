/*---
description: >
  A construct that warning mode skips is read as the parser reads it with the
  construct's option on in a JSX file, with a slash in an element's attribute,
  text and expression container.
features: [parser-warnings, unsupported-features, jsx]
---*/

const hasGoccia = typeof Goccia !== "undefined";
const createElement = (tag, props, ...children) => ({ tag, props, children });

describe.runIf(hasGoccia)("each construct that warning mode skips, with JSX in it", () => {
  test("a function declaration", () => {
    let x = 1;
    function f(s) {
      const a = 4 / 2;
      let b = 8;
      b /= 2;
      const re = /[/{]/;
      const t = `${a / 2}}{${{ a }.a / 2}`;
      // a } and a /
      /* } / */
      const e = <p title="a / b">1 / 2 is {a / 2} {"}"}</p>;
      x = 2;
    }
    const after = 2 / 2;
    expect(x).toBe(1);
    expect(after).toBe(1);
  });

  test("a function expression", () => {
    let x = 1;
    const f = function (s) {
      const a = 4 / 2;
      let b = 8;
      b /= 2;
      const re = /[/{]/;
      const t = `${a / 2}}{${{ a }.a / 2}`;
      // a } and a /
      /* } / */
      const e = <p title="a / b">1 / 2 is {a / 2} {"}"}</p>;
      x = 2;
    };
    const after = 4 / 2;
    expect(f).toBe(undefined);
    expect(x).toBe(1);
    expect(after).toBe(2);
  });

  test("the body of a for(;;) loop", () => {
    let x = 1;
    for (let i = 0; i < 4 / 2; i++) {
      const a = 4 / 2;
      let b = 8;
      b /= 2;
      const re = /[/{]/;
      const t = `${a / 2}}{${{ a }.a / 2}`;
      // a } and a /
      /* } / */
      const e = <p title="a / b">1 / 2 is {a / 2} {"}"}</p>;
      x = 2;
    }
    const after = 6 / 2;
    expect(x).toBe(1);
    expect(after).toBe(3);
  });

  test("the body of a with statement", () => {
    let x = 1;
    with ({ y: 4 }) {
      const a = 4 / 2;
      let b = 8;
      b /= 2;
      const re = /[/{]/;
      const t = `${a / 2}}{${{ a }.a / 2}`;
      // a } and a /
      /* } / */
      const e = <p title="a / b">1 / 2 is {a / 2} {"}"}</p>;
      x = 2;
    }
    const after = 8 / 2;
    expect(x).toBe(1);
    expect(after).toBe(4);
  });
});
