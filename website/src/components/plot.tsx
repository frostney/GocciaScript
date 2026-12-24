import type { ReactNode, SVGProps } from "react";

/** The drawing a chart is made of. Astryx has no chart component, so this is
 *  the one place the site draws its own. Across it is measured in percent and
 *  down in pixels: the server can then draw it without knowing its width, and
 *  the text in it keeps its size. `layout` leaves room beside it for names and
 *  values (`[data-plot]` in globals.css). */
export function Plot({
  layout,
  ...svg
}: {
  layout?: "wide" | "narrow" | "bars" | "trend";
  height: number;
} & SVGProps<SVGSVGElement>) {
  return <svg width="100%" overflow="visible" data-plot={layout} {...svg} />;
}

export const SERIES = {
  jit: { color: "var(--series-1)", name: "With the JIT" },
  interpreter: { color: "var(--series-2)", name: "Interpreter only" },
} as const;

export const percent = (share: number) =>
  `${Number((share * 100).toFixed(2))}%`;

/** The text styles of a chart. Text is always in a text colour: the mark
 *  beside it carries the series. */
export const TEXT = {
  axis: { fontSize: 13, fill: "var(--ink-2)" },
  reference: { fontSize: 13, fontWeight: 600, fill: "var(--ink)" },
  name: { fontSize: 15, fill: "var(--ink)" },
  value: { fontSize: 14, fill: "var(--ink)" },
} as const;

/** Paper around a text that crosses a line, so that it stays readable. */
export const HALO = {
  paintOrder: "stroke",
  stroke: "var(--paper)",
  strokeWidth: 5,
  strokeLinejoin: "round",
} as const;

/** The dots of a series, each with a ring of paper that keeps two that touch
 *  apart. */
export function Dots({
  series,
  children,
}: {
  series: keyof typeof SERIES;
  children: ReactNode;
}) {
  return (
    <g fill={SERIES[series].color} stroke="var(--paper)" strokeWidth={2}>
      {children}
    </g>
  );
}
