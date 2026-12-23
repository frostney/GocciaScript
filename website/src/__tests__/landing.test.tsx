import { describe, expect, test } from "bun:test";
import { renderToStaticMarkup } from "react-dom/server";
import { Landing } from "@/components/landing";
import type { Test262Count } from "@/lib/test262-counts";

function conformanceSentence(
  annexBIncluded: boolean,
  count: Test262Count = { passed: 10, total: 20, unit: "tests" },
): string {
  const text = renderToStaticMarkup(
    <Landing
      compatibility={{ count, annexBIncluded }}
      release={null}
      locale="en-US"
    />,
  ).replace(/<[^>]+>/g, "");
  const start = text.indexOf("The latest published report");
  return text.slice(start, text.indexOf("; see results", start));
}

describe("landing conformance sentence", () => {
  test("names the Annex B exclusion while the run leaves annexB out", () => {
    expect(conformanceSentence(false)).toBe(
      "The latest published report, Annex B excluded, has 10 of 20 tests passing",
    );
  });

  test("drops the exclusion once the run includes annexB", () => {
    expect(conformanceSentence(true)).toBe(
      "The latest published report has 10 of 20 tests passing",
    );
  });

  test("names runs for a report without test counts", () => {
    expect(
      conformanceSentence(true, { passed: 1999, total: 2000, unit: "runs" }),
    ).toBe("The latest published report has 1,999 of 2,000 runs passing");
  });
});
