import { test262CountText, test262SummaryCount } from "@/lib/test262-counts";
import type { Test262TimelinePoint } from "@/lib/test262-dashboard";
import { TEST262_MODE_LABELS, TEST262_MODES } from "@/lib/test262-modes";
import { dayIn } from "@/lib/utc-date";

// The sentences the Compatibility page and its Markdown alternate share.

/** What the count means, and the tests that fail while there are any. */
export function compatibilityReading({
  createdAt,
  summary,
}: Test262TimelinePoint): string {
  const { passed, total, unit } = test262SummaryCount(summary);
  const failed = total - passed;
  return [
    "test262 is the official test suite for JavaScript, and we run all of it on the `main` branch.",
    `The latest run was on ${dayIn(createdAt)}.`,
    failed > 0 &&
      `${failed.toLocaleString("en-US")} ${failed === 1 ? unit.slice(0, -1) : unit} didn't pass, and the JSON result names every run that failed.`,
  ]
    .filter(Boolean)
    .join(" ");
}

/** The runs in each mode, or why there are none to show. */
export function modesReading({ summary }: Test262TimelinePoint): string {
  const { byMode } = summary;
  if (!byMode) return "This report doesn't say which mode each test ran in.";
  const runs = TEST262_MODES.map((mode) => {
    const { passed, run } = byMode[mode];
    return `${test262CountText({ passed, total: run })} ${TEST262_MODE_LABELS[mode].toLowerCase()}`;
  });
  return `If you count runs instead, ${runs.join(" and ")} runs pass.`;
}

/** Where the results themselves are, and the same page in another form. */
export const compatibilityMore = (
  latest: Pick<Test262TimelinePoint, "runUrl" | "jsonUrl"> | null,
  runsUrl: string,
  otherForm = "[this page as Markdown](/compatibility.md)",
) =>
  `The docs explain [how test262 is run](/docs/test262). You can also open ${latest ? `the [latest run](${latest.runUrl}), [its results as JSON](${latest.jsonUrl})` : `[every run on GitHub](${runsUrl})`} or ${otherForm}.`;
