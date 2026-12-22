/**
 * Whether a parse grows linearly with its input, judged inside one process.
 *
 * A check that times one run against a fixed number of milliseconds fails
 * whenever the machine holds that run up. On the hosted macOS Intel runner
 * one goccia:ast read that usually takes about 300 ms took more than 1,000 ms
 * in 1 to 2.5 per cent of its runs, alone and beside the CLI checks it ran
 * with, while the process did the same work (#3168). So the check times two
 * sizes in one process instead, in rounds that alternate which goes first,
 * and compares the fastest of each: a busy machine only adds time, so the
 * fastest of several is the nearest to the work itself, while a read that
 * grows with the square of its size is slow in every round. Alternating keeps
 * both sizes under the same conditions: timing each size in a stretch of its
 * own is what #2979 failed on. The smaller size is read FACTOR times in a row
 * for each read of the larger, so that on linear work both take about as
 * long. A busy machine holds a long stretch of work up more surely than a
 * short one, which can fit between two others: on that runner, with one read
 * of each size four times apart, the fastest larger read took up to 7.7 times
 * as long as the fastest smaller one during a whole run of the CLI checks,
 * where the usual ratio was about 4. With the stretches as long as each
 * other, that runner's worst ratio for a linear read was 2.65 in about 1,000
 * checks beside the CLI checks; the spread comes from neighbours that load
 * memory rather than the CPU (on an arm64 Mac, 18 processes streaming memory
 * spread it to 0.67 to 2.0, 18 busy loops only to 0.90 to 1.10).
 */

import { writeFileSync } from "fs";
import { join } from "path";

import { normalizeLineEndings, runLoaderJson } from "./assertions";

/** The text `before`, then `open` repeated `depth` times, `inner`, `close`
 * repeated `depth` times, and `after`. */
export interface NestedText {
  before: string;
  open: string;
  inner: string;
  close: string;
  after: string;
}

/** The larger size is this many times the smaller one. One read of the
 * larger against FACTOR reads of the smaller comes to about 1 for linear
 * work, less when a cost that does not grow with the size weighs in, and
 * about FACTOR for quadratic work, less such a cost there too. */
const PARSE_GROWTH_FACTOR = 8;
/** Rounds of one stretch of each size, alternating which goes first. */
const PARSE_GROWTH_ROUNDS = 9;

/**
 * Asserts that one goccia:ast `parse(text, parseOptions)` of `shape` at
 * `smallDepth * PARSE_GROWTH_FACTOR` levels takes at most
 * `bound` times as long as PARSE_GROWTH_FACTOR of them at `smallDepth` levels,
 * comparing the fastest of PARSE_GROWTH_ROUNDS alternating rounds in one
 * process. Prints the times it measured when it passes. `bound` sits between
 * the largest ratio a linear read gave and the smallest the regression the
 * check guards against gave, near the middle of the two as a ratio, both
 * measured on the macOS Intel runner, where they were closer than on an arm64
 * Mac. `timeout` only guards against a hang: it
 * should let a quadratic read finish its rounds, so that a regression fails
 * on its ratio. `bin` names another loader binary.
 */
export function expectParseGrowsLinearly(
  label: string,
  tmp: string,
  shape: NestedText,
  smallDepth: number,
  parseOptions: Record<string, unknown>,
  opts: { bound: number; timeout: number; bin?: string },
): void {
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
const read = (index, times) => {
  const start = performance.now();
  for (const _ of Array.from({ length: times })) parse(texts[index], options);
  return performance.now() - start;
};
read(0, 1);
const rounds = Array.from({ length: ${PARSE_GROWTH_ROUNDS} }, (_, round) => {
  if (round % 2 === 0) {
    const small = read(0, ${PARSE_GROWTH_FACTOR});
    return [small, read(1, 1)];
  }
  const large = read(1, 1);
  return [read(0, ${PARSE_GROWTH_FACTOR}), large];
});
console.log(JSON.stringify(rounds));
`);
  let rounds: [number, number][];
  try {
    const res = runLoaderJson("", ["--experimental-ast", path], { timeout: opts.timeout, bin: opts.bin });
    if (res.exitCode !== 0 || res.json.ok !== true)
      throw new Error(`the timed reads should run, got exit ${res.exitCode} ${JSON.stringify(res.json.error)}`);
    rounds = JSON.parse(normalizeLineEndings(res.json.output));
  } catch (error) {
    // A read that grows with the square of its size may not finish its
    // rounds before the timeout.
    throw new Error(`${label} (${depths[0]} and ${depths[1]} levels in ${PARSE_GROWTH_ROUNDS} rounds): ` +
      `${error instanceof Error ? error.message : String(error)}`);
  }
  const small = Math.min(...rounds.map((round) => round[0]));
  const large = Math.min(...rounds.map((round) => round[1]));
  const ratio = large / small;
  const smaller = `${PARSE_GROWTH_FACTOR} reads of ${depths[0]} levels`;
  const times = `fastest of ${rounds.length} rounds: ${smaller} ${small.toFixed(1)} ms, ` +
    `one of ${depths[1]} levels ${large.toFixed(1)} ms`;
  const each = `each round's ${smaller} and one of ${depths[1]} levels in ms: ` +
    JSON.stringify(rounds.map((round) => round.map((ms) => Math.round(ms * 10) / 10)));
  // A clock that did not move between the reads would give 0 or NaN and pass.
  if (!(small > 0 && large > 0))
    throw new Error(`${label}: the clock did not measure the reads; ${times}; ${each}`);
  if (!(ratio <= opts.bound))
    throw new Error(`${label} must take time linear in its size: one read of ${depths[1]} levels took ` +
      `${ratio.toFixed(2)} times as long as ${smaller}, over the bound of ${opts.bound}; ${times}; ${each}`);
  console.log(`  ${label}: one read of ${depths[1]} levels took ${ratio.toFixed(2)} times as long as ${smaller} ` +
    `(bound ${opts.bound}); ${times}`);
}
