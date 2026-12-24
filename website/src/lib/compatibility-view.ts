import type { Figures } from "@/lib/tables";
import {
  type Test262Count,
  test262CategoryCount,
  test262CountText,
  test262SummaryCount,
} from "@/lib/test262-counts";
import type {
  Test262DashboardData,
  Test262TimelinePoint,
} from "@/lib/test262-dashboard";
import {
  TEST262_MODE_LABELS,
  TEST262_MODES,
  test262ModeRate,
} from "@/lib/test262-modes";
import { compatibilityPercent } from "@/lib/test262-percent";
import { dayAndMonth, dayAndTime } from "@/lib/utc-date";

// What the Compatibility page shows of the test262 history: one area over one
// range of days, as the address names them.

/** test262's top-level directories, in the order the page lists them. One it
 *  gains later goes last, under its own name. */
const AREAS: Record<string, { name: string; what: string }> = {
  language: { name: "Language", what: "Syntax, statements and expressions." },
  "built-ins": {
    name: "Built-ins",
    what: "Built-in objects such as Array, Map, Promise and Temporal.",
  },
  intl402: {
    name: "Intl",
    what: "Dates, numbers and text for each locale (ECMA-402).",
  },
  annexB: {
    name: "Annex B",
    what: "Old features that browsers still need.",
  },
  staging: {
    name: "Staging",
    what: "New tests that test262 has not sorted in yet, many for proposals.",
  },
  harness: { name: "Harness", what: "test262's own helper functions." },
};

const ORDER = Object.keys(AREAS);

export const areaName = (key: string) => AREAS[key]?.name ?? key;

export type Area = {
  key: string;
  name: string;
  what: string;
  count: Test262Count;
};

const byOrder = (left: string, right: string) =>
  (ORDER.indexOf(left) + 1 || ORDER.length + 1) -
    (ORDER.indexOf(right) + 1 || ORDER.length + 1) || left.localeCompare(right);

export function areasOf(point: Test262TimelinePoint): Area[] {
  return point.summary.byCategory
    .map((category) => ({
      key: category.category,
      name: areaName(category.category),
      what: AREAS[category.category]?.what ?? "",
      count: test262CategoryCount(category),
    }))
    .sort((left, right) => byOrder(left.key, right.key));
}

export const RANGES = [
  { key: "14d", name: "14 days", days: 14 },
  { key: "30d", name: "30 days", days: 30 },
  { key: "all", name: "All", days: Infinity },
] as const;

export type Range = (typeof RANGES)[number]["key"];

export type CompatibilityPoint = {
  at: string;
  /** Points on the same line were counted the same way. */
  line: number;
  count: Test262Count;
  /** The share of `count` that passed, from 0 to 1. */
  share: number;
  /** How long the whole suite took. */
  minutes: number;
};

const DAY_MS = 86_400_000;
const startOfDay = (at: string) => Date.parse(`${at.slice(0, 10)}T00:00:00Z`);

/** The latest run of each day in the range, for one area or for all tests. */
export function compatibilityTimeline(
  { timeline }: Test262DashboardData,
  area: string | undefined,
  range: Range,
): CompatibilityPoint[] {
  const days = RANGES.find(({ key }) => key === range)?.days ?? Infinity;
  const last = timeline.at(-1);
  const since = last ? startOfDay(last.createdAt) - (days - 1) * DAY_MS : 0;
  let line = 0;
  let countedAs: string | null = null;
  return timeline.flatMap((point) => {
    if (startOfDay(point.createdAt) < since) return [];
    const { summary } = point;
    const category = summary.byCategory.find(
      ({ category }) => category === area,
    );
    // A run from before the area joined the suite says nothing about it.
    if (area && !category) {
      countedAs = null;
      return [];
    }
    const count = category
      ? test262CategoryCount(category)
      : test262SummaryCount(summary);
    if (count.total === 0) return [];
    const way = `${count.unit} ${Boolean(summary.byMode)}`;
    if (way !== countedAs) line += 1;
    countedAs = way;
    return [
      {
        at: point.createdAt,
        line,
        count,
        share: count.passed / count.total,
        minutes: Number((summary.durationSeconds / 60).toFixed(2)),
      },
    ];
  });
}

export const countShare = ({ passed, total }: Test262Count) =>
  compatibilityPercent(passed, total);

/** The figures behind the page, for its tables. */
export function compatibilityFigures(
  data: Test262DashboardData,
  latest: Test262TimelinePoint,
  points: CompatibilityPoint[],
  shown: string,
): Figures[] {
  const modes = TEST262_MODES.map(
    (mode) => `${TEST262_MODE_LABELS[mode]} runs`,
  );
  const { byCategory } = latest.summary;
  return [
    {
      title: `Areas in the latest run, ${dayAndTime(latest.createdAt)}`,
      columns: ["Area", "Passing", "Share", ...modes],
      rows: areasOf(latest).map(({ key, name, count }) => [
        name,
        `${test262CountText(count)} ${count.unit}`,
        countShare(count),
        ...TEST262_MODES.map((mode) =>
          test262ModeRate(
            byCategory.find(({ category }) => category === key)?.byMode,
            mode,
          ),
        ),
      ]),
    },
    {
      title: `The five path groups with the lowest share, of those with at least ${data.source.minGroupTests} tests`,
      columns: ["Path", "Passing", "Share", ...modes],
      rows: data.leastCovered.map(({ key, passed, tests, byMode }) => [
        key,
        `${test262CountText({ passed, total: tests })} tests`,
        compatibilityPercent(passed, tests),
        ...TEST262_MODES.map((mode) => test262ModeRate(byMode, mode)),
      ]),
    },
    {
      title: `${shown}, the last run of each day`,
      columns: ["Day", "Passing", "Share", "Duration of the suite"],
      rows: points
        .map(({ at, count, minutes }) => [
          dayAndMonth(at),
          `${test262CountText(count)} ${count.unit}`,
          countShare(count),
          `${minutes.toFixed(1)} min`,
        ])
        .reverse(),
    },
  ];
}
