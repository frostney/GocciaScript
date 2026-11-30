/*---
description: >
  Under compat-annex-b a Script entry reads the HTML-like comments of ES2026
  B.1.1 (sec-html-like-comments): <!-- starts a single-line comment anywhere,
  and --> starts one at the start of a line, including after a multi-line
  comment that spans lines. The entry has no module syntax, so detection
  settles on Script (ADR 0140) and reads it with them (ADR 0222).
features: [compat-annex-b]
---*/

let openTarget = 1;
const openComment = 2 <!-- the rest of the line, --openTarget included, is a comment
;

const closeComment = 3
--> the rest of this line is a comment
;

let afterBlock = 4; /* a multi-line comment
*/ --> the line terminator inside it lets --> start a comment
afterBlock = afterBlock * 10;

const functionBody = (b) => {
  return 5 <!--b
  ;
};

const arrowBody = (b) => 6 <!--b
;

describe("HTML-like comments in a Script entry under compat-annex-b", () => {
  test("<!-- starts a single-line comment", () => {
    expect(openComment).toBe(2);
    expect(openTarget).toBe(1);
  });

  test("--> at the start of a line starts a single-line comment", () => {
    expect(closeComment).toBe(3);
  });

  test("--> after a multi-line comment that spans lines starts a single-line comment", () => {
    expect(afterBlock).toBe(40);
  });

  test("function bodies in the entry read them", () => {
    expect(functionBody(1)).toBe(5);
    expect(arrowBody(1)).toBe(6);
  });
});
