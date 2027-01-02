import { describe, expect, test } from "bun:test";
import { CodeBlock } from "@astryxdesign/core/CodeBlock";
import { parseHTML } from "linkedom";
import { renderToStaticMarkup } from "react-dom/server";

/** What the page holds for each line of `code`. */
function shownLines(code: string, highlightMode: "ranges" | "spans") {
  const { document } = parseHTML(
    renderToStaticMarkup(
      <CodeBlock code={code} language="ts" highlightMode={highlightMode} />,
    ),
  );
  return [...document.querySelectorAll("[data-line]")].map(
    (line) => line.textContent + (line.querySelector("br") ? "<br>" : ""),
  );
}

/** The package's own text for a blank line is a zero-width space, which a
 *  reader copies with the code and a compiler refuses (#4200). The patch in
 *  `patches/` makes it a `<br>`. An install for another version of the package
 *  succeeds without the patch, and then this fails. With "\n" in place of the
 *  `<br>`, Firefox copies one line too many when a selection ends there. */
describe.each([
  "ranges",
  "spans",
] as const)("a code block coloured with %s", (highlightMode) => {
  test("shows a blank line as a line break", () => {
    const code = "const a = 1;\n\n\n  f(a);";
    expect(shownLines(code, highlightMode)).toEqual([
      "const a = 1;",
      "<br>",
      "<br>",
      "  f(a);",
    ]);
  });

  test("keeps a zero-width space that is in the code", () => {
    const code = 'const a = "\u200b";\n\u200b';
    expect(shownLines(code, highlightMode)).toEqual(code.split("\n"));
  });
});
