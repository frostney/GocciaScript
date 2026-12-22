/**
 * Whether a parse grows linearly with its input, judged inside one process.
 *
 * A check that times one run against a fixed number of milliseconds fails
 * whenever the machine holds that run up. On the hosted macOS Intel runner
 * one goccia:ast read that usually takes about 300 ms took more than 1,000 ms
 * in 1 to 2.5 per cent of its runs, alone and beside the CLI checks it ran
 * with, while the process did the same work (#3168). So the check times two
 * sizes in one process instead, in rounds that alternate which size goes
 * first, and compares the fastest read of each: a busy machine only adds time
 * to a read, so the fastest of several is the nearest to the work itself,
 * while a read that grows with the square of its size is slow in every round.
 * Alternating keeps both sizes under the same conditions: timing each size in
 * a stretch of its own is what #2979 failed on.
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

/** The larger size is this many times the smaller one. */
const PARSE_GROWTH_FACTOR = 4;
/** Linear work makes the ratio about the factor, or less when a fixed cost
 * per read weighs in; quadratic work about its square. The bound sits twice
 * the factor from each. */
const PARSE_GROWTH_BOUND = 8;
/** Rounds of one read of each size, alternating which goes first. */
const PARSE_GROWTH_ROUNDS = 9;

/**
 * Asserts that goccia:ast's `parse(text, parseOptions)` of `shape` at
 * `smallDepth * PARSE_GROWTH_FACTOR` levels takes at most PARSE_GROWTH_BOUND
 * times as long as at `smallDepth` levels, comparing the fastest read of each
 * size over PARSE_GROWTH_ROUNDS alternating rounds in one process. Prints the
 * times it measured when it passes. `timeout` only guards against a hang: it
 * should let a quadratic read finish its rounds, so that a regression fails
 * on its ratio. `bin` names another loader binary.
 */
export function expectParseGrowsLinearly(
  label: string,
  tmp: string,
  shape: NestedText,
  smallDepth: number,
  parseOptions: Record<string, unknown>,
  opts: { timeout: number; bin?: string },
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
  const times = `fastest of ${rounds.length} rounds: ${depths[0]} levels ${small.toFixed(1)} ms, ` +
    `${depths[1]} levels ${large.toFixed(1)} ms`;
  const each = `each round's ${depths[0]}- and ${depths[1]}-level read in ms: ` +
    JSON.stringify(rounds.map((round) => round.map((ms) => Math.round(ms * 10) / 10)));
  // A clock that did not move between the reads would give 0 or NaN and pass.
  if (!(small > 0 && large > small))
    throw new Error(`${label}: the clock did not tell the two sizes apart; ${times}; ${each}`);
  if (!(ratio <= PARSE_GROWTH_BOUND))
    throw new Error(`${label} must take time linear in its size: ${depths[1]} levels took ${ratio.toFixed(1)} ` +
      `times as long as ${depths[0]}, over the bound of ${PARSE_GROWTH_BOUND}; ${times}; ${each}`);
  console.log(`  ${label}: ${depths[1]} levels took ${ratio.toFixed(2)} times as long as ${depths[0]} ` +
    `(bound ${PARSE_GROWTH_BOUND}); ${times}`);
}
