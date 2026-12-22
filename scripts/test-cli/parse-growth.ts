/**
 * Whether a parse grows linearly with its input, judged inside one process.
 *
 * A check that times one run against a fixed number of milliseconds fails
 * whenever the machine holds that run up. On the hosted macOS Intel runner
 * one goccia:ast read that usually takes about 300 ms took more than 1,000 ms
 * in 1 to 2.5 per cent of its runs, with no check beside it and beside every
 * other one, while the process did the same work (#3168). A ratio of two
 * sizes taken in one process, round by round, does not depend on how fast the
 * machine is at that moment: a slow moment lands on one half of one round and
 * the median of the rounds passes it over, while a read that grows with the
 * square of its size makes every round's ratio large. Two timings taken in
 * separate processes are what #2979 failed on.
 */

import { writeFileSync } from "fs";
import { join } from "path";

import { normalizeLineEndings, runLoaderJson } from "./assertions";

/** A text made of `open` repeated `depth` times, then `inner`, then `close` repeated `depth` times. */
export interface NestedText {
  before: string;
  open: string;
  inner: string;
  close: string;
  after: string;
}

/** The larger size is this many times the smaller one. */
export const PARSE_GROWTH_FACTOR = 4;
/** Linear work makes each round's ratio about the factor (less when a fixed
 * cost per read weighs in), quadratic work about its square: the bound sits
 * twice the factor from each. */
export const PARSE_GROWTH_BOUND = 8;
/** Rounds of one read of each size, alternating which goes first. */
export const PARSE_GROWTH_ROUNDS = 9;

const median = (values: number[]): number => {
  const sorted = [...values].sort((a, b) => a - b);
  return sorted[Math.floor(sorted.length / 2)];
};

/**
 * Asserts that goccia:ast's `parse(text, parseOptions)` of `shape` at
 * `smallDepth * PARSE_GROWTH_FACTOR` levels takes, in the median of
 * PARSE_GROWTH_ROUNDS alternating rounds, at most PARSE_GROWTH_BOUND times as
 * long as at `smallDepth` levels, both read in one process. Prints the times
 * it measured and returns the median ratio. `timeout` only guards against a
 * hang: it must let a quadratic read finish its rounds, so that a regression
 * fails on its ratio. `bin` names another loader binary.
 */
export function expectParseGrowsLinearly(
  label: string,
  tmp: string,
  shape: NestedText,
  smallDepth: number,
  parseOptions: Record<string, unknown>,
  opts: { timeout: number; bin?: string },
): number {
  const depths = [smallDepth, smallDepth * PARSE_GROWTH_FACTOR];
  const path = join(tmp, "parse-growth.js");
  // Both texts are built before the clock starts; one untimed read of the
  // smaller one comes first, so the first round does not pay for what the
  // first read of a run sets up.
  writeFileSync(path, `import { parse } from "goccia:ast";
const shape = ${JSON.stringify(shape)};
const options = ${JSON.stringify(parseOptions)};
const texts = ${JSON.stringify(depths)}.map((depth) =>
  shape.before + shape.open.repeat(depth) + shape.inner + shape.close.repeat(depth) + shape.after);
const read = (index) => {
  const start = performance.now();
  parse(texts[index], options);
  return performance.now() - start;
};
read(0);
const rounds = Array.from({ length: ${PARSE_GROWTH_ROUNDS} }, (_, round) => {
  if (round % 2 === 0) {
    const small = read(0);
    return [small, read(1)];
  }
  const large = read(1);
  return [read(0), large];
});
console.log(JSON.stringify(rounds));
`);
  const res = runLoaderJson("", ["--experimental-ast", path], { timeout: opts.timeout, bin: opts.bin });
  if (res.exitCode !== 0 || res.json.ok !== true)
    throw new Error(`${label}: the timed reads should run, got exit ${res.exitCode} ${JSON.stringify(res.json.error)}`);
  const rounds: [number, number][] = JSON.parse(normalizeLineEndings(res.json.output));
  // A read too short for the clock counts as a hundredth of a millisecond.
  const ratios = rounds.map(([small, large]) => large / Math.max(small, 0.01));
  const ratio = median(ratios);
  const times = `${depths[0]} levels: ${median(rounds.map((round) => round[0])).toFixed(1)} ms, ` +
    `${depths[1]} levels: ${median(rounds.map((round) => round[1])).toFixed(1)} ms (medians of ${rounds.length} rounds)`;
  if (!(ratio <= PARSE_GROWTH_BOUND))
    throw new Error(`${label} must take time linear in its size: ${depths[1]} levels took a median ${ratio.toFixed(1)} ` +
      `times as long as ${depths[0]}, over the bound of ${PARSE_GROWTH_BOUND}; ${times}; ` +
      `each round's small and large read in ms: ${JSON.stringify(rounds.map((round) => round.map((ms) => Math.round(ms * 10) / 10)))}`);
  console.log(`  ${label}: ${depths[1]} levels took ${ratio.toFixed(2)} times as long as ${depths[0]} ` +
    `(bound ${PARSE_GROWTH_BOUND}); ${times}`);
  return ratio;
}
