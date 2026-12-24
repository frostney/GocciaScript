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
    "test262 is the official test suite for JavaScript. GocciaScript runs all of it on the main branch.",
    `Latest run: ${dayIn(createdAt)}.`,
    failed > 0 &&
      `${failed.toLocaleString("en-US")} ${failed === 1 ? unit.slice(0, -1) : unit} did not pass, and the JSON result names every run that failed.`,
  ]
    .filter(Boolean)
    .join(" ");
}

export const NOT_COVERED_TITLE = "What the count does not tell you";

export const NOT_COVERED = [
  {
    title: "What is off by default",
    text: "The tests run with the whole language on. In your application, var, function, == and other old forms are off until you turn them on, and there is no eval.",
    link: {
      label: "What is off, and how to turn it on",
      href: "/docs/language-tables#recommended-profile-compatibility-paths",
    },
  },
  {
    title: "Web APIs",
    text: "test262 has no tests for fetch, URL, console and the like. GocciaScript has these and some others. A new one goes in only when a script cannot bring it itself.",
    link: {
      label: "Web APIs",
      href: "/docs/language-tables#web-platform-apis",
    },
  },
  {
    title: "Proposals",
    text: "test262 has no tests for proposals in an early stage. GocciaScript has some of those, such as pattern matching, type annotations and enums.",
    link: {
      label: "Proposals and their stages",
      href: "/docs/language-tables#tc39-proposals",
    },
  },
  {
    title: "Node.js",
    text: "test262 has no tests for CommonJS or node: modules. GocciaScript has node:async_hooks, which a package cannot bring itself. What a package can bring is left to packages.",
    link: { label: "Which imports work", href: "/docs/module-resolution" },
  },
];

/** The runs in each mode, or why there are none to show. */
export function modesReading({ summary }: Test262TimelinePoint): string {
  const { byMode } = summary;
  if (!byMode) return "This report does not say which mode each test ran in.";
  const runs = TEST262_MODES.map((mode) => {
    const { passed, run } = byMode[mode];
    return `${test262CountText({ passed, total: run })} ${TEST262_MODE_LABELS[mode].toLowerCase()}`;
  });
  return `Counted as runs, ${runs.join(" and ")} runs pass.`;
}
