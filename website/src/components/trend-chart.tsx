"use client";

import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import { type KeyboardEvent, type PointerEvent, useState } from "react";
import {
  Dots,
  HALO,
  Plot,
  percent,
  SERIES,
  scaleStep,
  TEXT,
} from "@/components/plot";
import { times } from "@/lib/ratio";
import { type Test262Count, test262FigureText } from "@/lib/test262-counts";
import { compatibilityPercent } from "@/lib/test262-percent";
import { dayAndTime, shortDay } from "@/lib/utc-date";

const HEIGHT = 300;
const TOP = 14;
const BOTTOM = HEIGHT - 28;
const DAY_MS = 86_400_000;

type Series = keyof typeof SERIES;

type TrendPoint = Partial<Record<Series, number | null>> & {
  at: string;
  /** Points on the same line were measured the same way. */
  line: number;
  /** What a `share` is a share of. */
  count?: Test262Count;
};

type Kind = {
  series: Series[];
  /** The top of the scale for the largest value. */
  max: (largest: number) => number;
  axis: (value: number) => string;
  text: (value: number, point: TrendPoint) => string;
  /** A point in words, without its time. */
  read: (point: TrendPoint) => string;
  reference?: { value: number; name: string };
  whyALineStops: string;
};

const KINDS = {
  speed: {
    series: ["jit", "interpreter"],
    max: (largest) => Math.max(1, Math.ceil(largest * 4) / 4),
    axis: (value) => value.toFixed(2),
    text: times,
    read: ({ jit, interpreter }) =>
      [
        jit && `${times(jit)} with the JIT`,
        interpreter && `${times(interpreter)} interpreter only`,
      ]
        .filter(Boolean)
        .join(", "),
    reference: { value: 1, name: "QuickJS 1.00×" },
    whyALineStops:
      "A line stops where a run failed or was measured in another way.",
  },
  share: {
    series: ["share"],
    max: () => 1,
    axis: (value) => `${value * 100}%`,
    text: (_, { count }) =>
      count ? compatibilityPercent(count.passed, count.total) : "",
    read: ({ count }) =>
      count
        ? `${compatibilityPercent(count.passed, count.total)}, ${test262FigureText(count)} pass`
        : "",
    whyALineStops: "A line stops where the tests were counted in another way.",
  },
  duration: {
    series: ["minutes"],
    max: (largest) => Math.max(1, Math.ceil(largest)),
    axis: String,
    text: (value) => `${value.toFixed(1)} min`,
    read: ({ minutes }) => (minutes ? `${minutes.toFixed(1)} minutes` : ""),
    whyALineStops: "A line stops where the tests were counted in another way.",
  },
} satisfies Record<string, Kind>;

/** One kind of figure over time. Any run can be read by pointing at it, or with
 *  the arrow keys once the chart has focus. */
export function TrendChart({
  kind: kindName,
  points,
  since,
  label,
}: {
  kind: keyof typeof KINDS;
  points: TrendPoint[];
  since: string;
  label: string;
}) {
  const [picked, setPicked] = useState<number | null>(null);
  const runs = points.map((point) => ({
    ...point,
    time: Date.parse(point.at),
  }));
  const start = Date.parse(since);
  const end = Math.max(runs.at(-1)?.time ?? start, start + DAY_MS);
  const kind: Kind = KINDS[kindName];
  const max = kind.max(
    Math.max(
      ...points.flatMap((point) => kind.series.map((key) => point[key] ?? 0)),
    ),
  );
  const share = (time: number) => (time - start) / (end - start);
  const x = (time: number) => percent(share(time));
  const y = (value: number) =>
    Number((BOTTOM - (BOTTOM - TOP) * (value / max)).toFixed(1));

  const days = Math.max(1, Math.round((end - start) / DAY_MS));
  const every = Math.max(1, Math.round(days / 3));
  const ticks = [0, every, 2 * every]
    .filter((tick) => tick < days - every / 2)
    .map((tick) => start + tick * DAY_MS)
    .concat(end);
  const gridStep = scaleStep(max);
  const grid = Array.from(
    { length: Math.floor(max / gridStep) + 1 },
    (_, index) => index * gridStep,
  ).filter((value) => value !== kind.reference?.value);

  const last = runs.length - 1;
  // The latest value of each series, at the right. Two texts stay a line
  // apart, however close the values are.
  const ends = kind.series
    .map((series) => ({ series, y: y(runs[last]?.[series] ?? 0) }))
    .sort((left, right) => left.y - right.y);
  if (ends.length === 2) {
    const overlap = Math.max(0, 16 - (ends[1].y - ends[0].y)) / 2;
    ends[0].y -= overlap;
    ends[1].y += overlap;
  }
  const run = picked === null ? null : runs[picked];
  const read = (index: number) =>
    `${dayAndTime(points[index].at)}: ${kind.read(points[index])}`;

  function point(event: PointerEvent<SVGRectElement>) {
    const box = event.currentTarget.getBoundingClientRect();
    const time =
      start + ((event.clientX - box.left) / box.width) * (end - start);
    let nearest = 0;
    runs.forEach((candidate, index) => {
      if (
        Math.abs(candidate.time - time) < Math.abs(runs[nearest].time - time)
      ) {
        nearest = index;
      }
    });
    setPicked(nearest);
  }

  function step(event: KeyboardEvent) {
    const from = picked ?? last;
    const to = {
      ArrowLeft: from - 1,
      ArrowDown: from - 1,
      ArrowRight: from + 1,
      ArrowUp: from + 1,
      PageDown: from - 5,
      PageUp: from + 5,
      Home: 0,
      End: last,
    }[event.key];
    if (to === undefined) return;
    event.preventDefault();
    setPicked(Math.min(last, Math.max(0, to)));
  }

  if (last < 0) return null;
  return (
    <VStack gap={3}>
      <Plot layout="trend" height={HEIGHT} role="group" aria-label={label}>
        <g aria-hidden>
          {grid.map((value) => (
            <g key={value}>
              <line
                x2="100%"
                y1={y(value)}
                y2={y(value)}
                stroke="var(--rule)"
              />
              <text {...TEXT.axis} x={-8} y={y(value) + 4} textAnchor="end">
                {kind.axis(value)}
              </text>
            </g>
          ))}
          {kind.reference && (
            <line
              x2="100%"
              y1={y(kind.reference.value)}
              y2={y(kind.reference.value)}
              stroke="var(--ink-2)"
              strokeWidth={1.5}
              strokeDasharray="6 4"
            />
          )}
          {ticks.map((time) => (
            <text
              {...TEXT.axis}
              key={time}
              x={x(time)}
              y={HEIGHT - 6}
              textAnchor="middle"
            >
              {shortDay(time)}
            </text>
          ))}
          <Plot
            height={HEIGHT}
            viewBox={`0 0 1000 ${HEIGHT}`}
            preserveAspectRatio="none"
          >
            {kind.series.map((series) => (
              <path
                key={series}
                d={linePath(runs, series, (time) => share(time) * 1000, y)}
                fill="none"
                stroke={SERIES[series].color}
                strokeWidth={2}
                strokeLinejoin="round"
                strokeLinecap="round"
                vectorEffect="non-scaling-stroke"
              />
            ))}
          </Plot>
          {run && (
            <line
              x1={x(run.time)}
              x2={x(run.time)}
              y1={TOP}
              y2={BOTTOM}
              stroke="var(--ink-2)"
            />
          )}
          {kind.reference && (
            <text
              {...TEXT.reference}
              {...HALO}
              x="100%"
              y={y(kind.reference.value) + 18}
              textAnchor="end"
            >
              {kind.reference.name}
            </text>
          )}
          {ends.map(({ series, y: endY }) => {
            const final = runs[last][series] ?? null;
            return (
              <Dots key={series} series={series}>
                {runs.map((run, index) => {
                  const value = run[series] ?? null;
                  // A run with no other to draw a line to, and the one that
                  // is read.
                  const isAlone = [runs[index - 1], runs[index + 1]].every(
                    (next) => next?.line !== run.line || next[series] == null,
                  );
                  const isShown = index === (picked ?? last);
                  return (
                    value !== null &&
                    (isAlone || isShown) && (
                      <circle
                        key={run.at}
                        cx={x(run.time)}
                        cy={y(value)}
                        r={isShown ? 5 : 3.5}
                      />
                    )
                  );
                })}
                {final !== null && (
                  <text
                    {...TEXT.value}
                    stroke="none"
                    x={x(runs[last].time)}
                    dx={10}
                    y={endY + 5}
                  >
                    {kind.text(final, runs[last])}
                  </text>
                )}
              </Dots>
            );
          })}
        </g>
        <rect
          role="slider"
          tabIndex={0}
          aria-label="Run"
          aria-valuemin={1}
          aria-valuemax={runs.length}
          aria-valuenow={(picked ?? last) + 1}
          aria-valuetext={read(picked ?? last)}
          y={TOP}
          width="100%"
          height={BOTTOM - TOP}
          fill="transparent"
          onKeyDown={step}
          onPointerDown={point}
          onPointerMove={point}
          // A finger that lifts leaves the chart too, and the reading stays.
          onPointerLeave={(event) => {
            if (event.pointerType === "mouse") setPicked(null);
          }}
          onBlur={() => setPicked(null)}
        />
      </Plot>
      <Text color="secondary" hasTabularNumbers>
        {picked === null
          ? `Point at the chart, or use the arrow keys on it, to read one run. ${kind.whyALineStops}`
          : read(picked)}
      </Text>
    </VStack>
  );
}

/** A line through the runs, lifted where a run was measured in another way
 *  than the one before it. */
function linePath(
  runs: (TrendPoint & { time: number })[],
  series: Series,
  x: (time: number) => number,
  y: (value: number) => number,
): string {
  let line: number | null = null;
  let path = "";
  for (const run of runs) {
    const value = run[series] ?? null;
    if (value === null) {
      line = null;
      continue;
    }
    const at = `${x(run.time).toFixed(1)} ${y(value)}`;
    path += `${run.line === line ? "L" : "M"}${at}`;
    line = run.line;
  }
  return path;
}
