import { HStack } from "@astryxdesign/core/HStack";
import { Text } from "@astryxdesign/core/Text";
import { Fragment } from "react";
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

/** What the two kinds of dot stand for. */
export function SeriesKey({
  jit = SERIES.jit.name,
  interpreter = SERIES.interpreter.name,
}: {
  jit?: string;
  interpreter?: string;
}) {
  return (
    <HStack gap={5} wrap="wrap">
      {(
        [
          ["jit", jit],
          ["interpreter", interpreter],
        ] as const
      ).map(([series, name]) => (
        <HStack key={series} gap={2} vAlign="center">
          <Plot width={14} height={14} aria-hidden>
            <Dots series={series}>
              <circle cx={7} cy={7} r={5} />
            </Dots>
          </Plot>
          <Text color="secondary">{name}</Text>
        </HStack>
      ))}
    </HStack>
  );
}

export type DotRow = {
  name: string;
  jit: number | null;
  interpreter: number | null;
  /** Said after the figures when the row is pointed at. */
  note?: string;
};

const TOP = 30;
/** The room for the names beside a wide plot, as in globals.css. */
const NAMES = 210;

/** GocciaScript with and without its JIT, a row for each CPU or workload, on
 *  a scale where QuickJS is 1. Drawn twice, with the names beside the rows and
 *  above them, and the stylesheet shows the one that fits. */
export function DotPlot({ rows, label }: { rows: DotRow[]; label: string }) {
  return (
    <>
      <DotRows rows={rows} label={label} layout="wide" />
      <DotRows rows={rows} label={label} layout="narrow" />
    </>
  );
}

function DotRows({
  rows,
  label,
  layout,
}: {
  rows: DotRow[];
  label: string;
  layout: "wide" | "narrow";
}) {
  const narrow = layout === "narrow";
  const rowHeight = narrow ? 46 : 38;
  // The least width this layout is shown at, which decides where a value fits.
  const width = narrow ? 260 : 350;
  const bottom = TOP + rows.length * rowHeight;
  const largest = Math.max(
    ...rows.flatMap((row) => [row.jit ?? 0, row.interpreter ?? 0]),
  );
  // Room after the largest value for its label.
  const max = Math.max(1.25, Math.ceil((largest + 0.2) * 4) / 4);
  const step = scaleStep(max);
  const x = (value: number) => percent(value / max);
  const px = (value: number) => (value / max) * width;
  const rowY = (index: number) =>
    TOP + index * rowHeight + (narrow ? 32 : rowHeight / 2);
  const grid = Array.from(
    { length: Math.ceil(max / step) },
    (_, index) => index * step,
  ).filter((value) => value !== 1);

  return (
    <Plot
      layout={layout}
      height={bottom + 8}
      role="img"
      aria-label={`${label}. The same figures are under “All figures as a table”.`}
    >
      <g {...TEXT.axis} textAnchor="middle">
        {grid.map((value) => (
          <g key={value}>
            <line
              x1={x(value)}
              x2={x(value)}
              y1={TOP - 6}
              y2={bottom}
              stroke="var(--rule)"
            />
            {/* A label next to QuickJS's would run into it. */}
            {Math.abs(px(value) - px(1)) > 65 && (
              <text
                x={x(value)}
                y={14}
                textAnchor={value === 0 ? "start" : undefined}
              >
                {value.toFixed(2)}
              </text>
            )}
          </g>
        ))}
      </g>
      <line
        x1={x(1)}
        x2={x(1)}
        y1={TOP - 6}
        y2={bottom}
        stroke="var(--ink-2)"
        strokeWidth={1.5}
        strokeDasharray="6 4"
      />
      <text {...TEXT.reference} x={x(1)} y={14} textAnchor="middle">
        QuickJS 1.00×
      </text>
      <g {...TEXT.name} {...(narrow && HALO)}>
        {rows.map(({ name }, index) =>
          narrow ? (
            <text key={name} y={rowY(index) - 14}>
              {name}
            </text>
          ) : (
            <NameBeside key={name} name={name} y={rowY(index)} />
          ),
        )}
      </g>
      <g stroke="var(--series-other)" strokeWidth={2}>
        {rows.map(
          ({ name, jit, interpreter }, index) =>
            jit !== null &&
            interpreter !== null && (
              <line
                key={name}
                x1={x(jit)}
                x2={x(interpreter)}
                y1={rowY(index)}
                y2={rowY(index)}
              />
            ),
        )}
      </g>
      {(["jit", "interpreter"] as const).map((series) => (
        <Dots key={series} series={series}>
          {rows.map((row, index) => {
            const value = row[series];
            return (
              value !== null && (
                <circle key={row.name} cx={x(value)} cy={rowY(index)} r={6} />
              )
            );
          })}
        </Dots>
      ))}
      <g {...TEXT.value} {...HALO}>
        {rows.map(({ name, jit, interpreter }, index) => {
          const y = rowY(index) + 5;
          if (jit === null && interpreter === null) {
            return (
              <text key={name} x={8} y={y}>
                No result
              </text>
            );
          }
          // The larger value goes after its dot. The smaller goes before its
          // own where there is room, after it where the next dot is far
          // enough, and else in front of the larger one.
          const larger = Math.max(jit ?? 0, interpreter ?? 0);
          const smaller =
            jit !== null && interpreter !== null
              ? Math.min(jit, interpreter)
              : null;
          const before = smaller !== null && px(smaller) > (narrow ? 40 : 12);
          const after = smaller !== null && px(larger) - px(smaller) > 68;
          return (
            <Fragment key={name}>
              {smaller !== null && (before || after) && (
                <text
                  x={x(smaller)}
                  y={y}
                  dx={before ? -12 : 12}
                  textAnchor={before ? "end" : undefined}
                >
                  {times(smaller)}
                </text>
              )}
              <text x={x(larger)} dx={12} y={y}>
                {smaller !== null && !before && !after
                  ? `${times(smaller)} · ${times(larger)}`
                  : times(larger)}
              </text>
            </Fragment>
          );
        })}
      </g>
      <g fill="transparent">
        {rows.map((row, index) => (
          <rect
            key={row.name}
            x={narrow ? 0 : -NAMES}
            y={TOP + index * rowHeight}
            width="100%"
            height={rowHeight}
          >
            <title>{rowText(row)}</title>
          </rect>
        ))}
      </g>
    </Plot>
  );
}

/** A name at the left of its row. What follows a "·" goes on a second line. */
function NameBeside({ name, y }: { name: string; y: number }) {
  const [first, ...rest] = name.split(" · ");
  if (rest.length === 0) {
    return (
      <text x={-NAMES} y={y + 5}>
        {name}
      </text>
    );
  }
  return (
    <text x={-NAMES} y={y - 2}>
      {first}
      <tspan {...TEXT.axis} x={-NAMES} dy={16}>
        {rest.join(" · ")}
      </tspan>
    </text>
  );
}

function rowText({ name, jit, interpreter, note }: DotRow): string {
  const said = [
    jit !== null && `${times(jit)} with the JIT`,
    interpreter !== null && `${times(interpreter)} interpreter only`,
    note,
  ].filter(Boolean);
  return `${name}: ${said.join(", ") || "no result"}`;
}

export type BarGroup = {
  name: string;
  bars: { name: string; ratio: number; series?: keyof typeof SERIES }[];
};

/** The room for the names beside the bars, as in globals.css. */
const ENGINES = 150;
const BAR_ROW = 30;
const GROUP_HEAD = 34;

/** One bar for each engine, fastest first. GocciaScript's has its series'
 *  colour and a bold name. */
export function BarPlot({
  groups,
  label,
}: {
  groups: BarGroup[];
  label: string;
}) {
  const max = Math.max(
    1,
    ...groups.flatMap((group) => group.bars.map((bar) => bar.ratio)),
  );
  let y = 0;
  const marks = groups.map((group) => {
    const head = y;
    y += GROUP_HEAD;
    const bars = [...group.bars]
      .sort((left, right) => left.ratio - right.ratio)
      .map((bar) => {
        const top = y;
        y += BAR_ROW;
        return { ...bar, top };
      });
    return { name: group.name, head, bars };
  });
  return (
    <Plot
      layout="bars"
      height={y + 6}
      role="img"
      aria-label={`${label}. The same figures are under “All figures as a table”.`}
    >
      {marks.map((group) => (
        <g key={group.name}>
          <text {...TEXT.reference} x={-ENGINES} y={group.head + 20}>
            {group.name}
          </text>
          {group.bars.map((bar) => {
            const fill = bar.series
              ? SERIES[bar.series].color
              : "var(--series-other)";
            const width = percent(bar.ratio / max);
            return (
              <g key={bar.name}>
                <text
                  {...TEXT.name}
                  fontWeight={bar.series ? 600 : 400}
                  x={-ENGINES}
                  y={bar.top + 15}
                >
                  {bar.name}
                </text>
                {/* Rounded where it ends, square where it starts. */}
                <rect
                  y={bar.top + 2}
                  width={width}
                  height={16}
                  rx={4}
                  fill={fill}
                />
                <rect y={bar.top + 2} width={5} height={16} fill={fill} />
                <text {...TEXT.value} x={width} dx={8} y={bar.top + 15}>
                  {times(bar.ratio)}
                </text>
              </g>
            );
          })}
        </g>
      ))}
    </Plot>
  );
}
