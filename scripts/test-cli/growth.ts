/**
 * Whether some work grows too fast with its input, judged by times taken
 * inside one process.
 *
 * A check that times one run against a fixed number of milliseconds fails
 * whenever the machine holds that run up (#3168; docs/testing.md has the
 * rule). So the check times two sizes in one process instead, in rounds that
 * alternate which goes first. Alternating keeps both sizes under the same
 * conditions: timing each size in a stretch of its own is what #2979 failed
 * on. The smaller size is worked FACTOR times in a row for each run of the
 * larger, so that on linear work both take about as long. A busy machine holds
 * a long stretch of work up more surely than a short one, which can fit
 * between two others: on the macOS Intel runner, with one read of each size
 * four times apart, the fastest larger read took up to 7.7 times as long as
 * the fastest smaller one during a whole run of the CLI checks, where the
 * usual ratio was about 4.
 *
 * Two readings of the rounds say how much longer the larger size took: the
 * fastest larger stretch against the fastest smaller one, and the median of
 * the ratios inside the rounds. A held-up machine can move either one either
 * way. It only adds time, so the fastest of several is the nearest to the work
 * itself, but it can leave one stretch of one size alone and none of the
 * other: then linear work reads as too slow (#3833) or a regression as linear.
 * The median looks at every round, but is off when most of them were held up
 * unevenly. So a check passes only when both readings are within its bound.
 * While they are not, it runs its program again and reads all the rounds
 * together, in GROWTH_RUNS processes at most. That is not a retry: the rounds
 * already taken stay in, and with more of them both readings tend to come
 * nearer to the work itself, on linear work and on a regression alike.
 *
 * It catches growth near the square of the size, not every growth faster
 * than linear: with sizes eight times apart, work that grows as n^k gives a
 * ratio of about 8^(k-1), so a bound b lets growth below k = 1 + log8(b)
 * pass (about n^1.67 for a bound of 4, n^1.5 for 2.8). Only the work is
 * timed: the program prepares both sizes' inputs before the clock starts,
 * so a cost the check is not about (building a source text, making the keys
 * of a table) cannot hide a regression in the work or stand in for it.
 */

import { readFileSync, writeFileSync } from "fs";
import { join, resolve } from "path";

import { normalizeLineEndings, runLoaderJson } from "./assertions";
import { TEST262RUNNER } from "./binaries";
import { spawnSync } from "./spawn";

/** The larger size is this many times the smaller one. One run of the
 * larger against FACTOR runs of the smaller comes to about 1 for linear
 * work, less when a cost that does not grow with the size weighs in, and
 * about FACTOR for quadratic work, less such a cost there too. */
export const GROWTH_FACTOR = 8;
/** Rounds one process times, each one stretch of each size, alternating which
 * goes first. */
export const GROWTH_ROUNDS = 9;
/** The most processes one check times: it starts another only while a reading
 * of all the rounds so far is over its bound. */
export const GROWTH_RUNS = 8;

/** The times one round measured, in ms: GROWTH_FACTOR runs of the smaller
 * size, and one run of the larger. */
export type GrowthRound = [small: number, large: number];

/** What a check judges by: every round it took, the fastest stretch of each
 * size among them, and the larger size's time as a multiple of the smaller's,
 * read from those two stretches and as the median of the rounds' own ratios. */
export interface Growth {
  rounds: GrowthRound[];
  small: number;
  large: number;
  fastestRatio: number;
  medianRatio: number;
  withinBound: boolean;
}

/** Calls `run` for the rounds of one process until both readings of all the
 * rounds are within `bound`, or GROWTH_RUNS processes have been timed. */
export function measureGrowth(bound: number, run: () => GrowthRound[]): Growth {
  const rounds: GrowthRound[] = [];
  for (let runs = 1; ; runs++) {
    rounds.push(...run());
    const small = Math.min(...rounds.map((round) => round[0]));
    const large = Math.min(...rounds.map((round) => round[1]));
    const fastestRatio = large / small;
    const ratios = rounds.map((round) => round[1] / round[0]).sort((a, b) => a - b);
    const medianRatio = (ratios[(ratios.length - 1) >> 1] + ratios[ratios.length >> 1]) / 2;
    const withinBound = fastestRatio <= bound && medianRatio <= bound;
    if (withinBound || runs === GROWTH_RUNS) return { rounds, small, large, fastestRatio, medianRatio, withinBound };
  }
}

/** A program run on GocciaTest262Runner's host, as a module from `dir`, in
 * runLoaderJson's shape: what it printed is the output. */
function runOnTest262Host(path: string, dir: string, args: string[], timeout: number):
  { exitCode: number; json: { ok: boolean; output: string; error: string }; stderr: string } {
  const proc = spawnSync([resolve(TEST262RUNNER), "--eval-host", "--source-type=module", ...args], {
    stdin: new TextEncoder().encode(readFileSync(path, "utf8")),
    stdout: "pipe",
    stderr: "pipe",
    cwd: dir,
    timeout,
  });
  const stderr = proc.stderr.toString();
  const exitCode = proc.exitCode ?? -1;
  return { exitCode, json: { ok: exitCode === 0, output: proc.stdout.toString(), error: stderr }, stderr };
}

/** The work a growth check times, as the text of a module. */
export interface GrowthWork {
  /** Module text that defines `prepare(size)`, which makes the input of one
   * size before the clock starts, and `work(input)`, the work the check
   * times. Its imports come first; the program adds `inputs`, `read` and
   * `rounds` after it, so it declares none of those names. */
  source: string;
  /** What a size counts, for the messages: "levels", "keys". */
  unit: string;
  /** What one run of the work is called, for the messages: "read". */
  run: string;
  /** The same, for several runs: "reads". */
  runs: string;
  /** Loader arguments the module needs, such as "--experimental-ast". */
  args?: string[];
  /** `work` returns a promise, which the timing awaits, as an `import()` of
   * a module does. */
  async?: boolean;
}

/**
 * The program a growth check runs: it prepares the inputs of `smallSize` and
 * `smallSize * GROWTH_FACTOR`, works the smaller once untimed, so the first
 * round does not pay for what the first run of a process sets up, then
 * prints `rounds` rounds as JSON, each the time in ms of GROWTH_FACTOR runs
 * of the smaller size and of one run of the larger.
 */
export function growthProgram(work: GrowthWork, smallSize: number, rounds = GROWTH_ROUNDS): string {
  const sizes = [smallSize, smallSize * GROWTH_FACTOR];
  if (work.async) return `${work.source}
const inputs = ${JSON.stringify(sizes)}.map((size) => prepare(size));
const read = async (index, times) => {
  const start = performance.now();
  for (const _ of Array.from({ length: times })) await work(inputs[index]);
  return performance.now() - start;
};
await read(0, 1);
const rounds = [];
for (const round of Array.from({ length: ${rounds} }, (_, i) => i)) {
  if (round % 2 === 0) {
    const small = await read(0, ${GROWTH_FACTOR});
    rounds.push([small, await read(1, 1)]);
  } else {
    const large = await read(1, 1);
    rounds.push([await read(0, ${GROWTH_FACTOR}), large]);
  }
}
console.log(JSON.stringify(rounds));
`;
  return `${work.source}
const inputs = ${JSON.stringify(sizes)}.map((size) => prepare(size));
const read = (index, times) => {
  const start = performance.now();
  for (const _ of Array.from({ length: times })) work(inputs[index]);
  return performance.now() - start;
};
read(0, 1);
const rounds = Array.from({ length: ${rounds} }, (_, round) => {
  if (round % 2 === 0) {
    const small = read(0, ${GROWTH_FACTOR});
    return [small, read(1, 1)];
  }
  const large = read(1, 1);
  return [read(0, ${GROWTH_FACTOR}), large];
});
console.log(JSON.stringify(rounds));
`;
}

/** The line a check prints when `growth` is within `bound`. Throws one that
 * says what was read when it is not, or when the clock did not move. */
export function growthVerdict(
  label: string,
  work: Pick<GrowthWork, "unit" | "run" | "runs">,
  smallSize: number,
  bound: number,
  { rounds, small, large, fastestRatio, medianRatio, withinBound }: Growth,
): string {
  const sizes = [smallSize, smallSize * GROWTH_FACTOR];
  const smaller = `${GROWTH_FACTOR} ${work.runs} of ${sizes[0]} ${work.unit}`;
  const larger = `one of ${sizes[1]} ${work.unit}`;
  // Two decimals below 10 ms, so a stretch of a millisecond still shows its spread.
  const ms = (time: number) => (time < 10 ? time.toFixed(2) : time.toFixed(1));
  const read = `one ${work.run} of ${sizes[1]} ${work.unit} took ${fastestRatio.toFixed(2)} times as long as ${smaller} ` +
    `by the fastest of each and ${medianRatio.toFixed(2)} times by the median round`;
  const times = `fastest of ${rounds.length} rounds: ${smaller} ${ms(small)} ms, ${larger} ${ms(large)} ms`;
  const each = `each round's ${smaller} and ${larger} in ms: ` +
    JSON.stringify(rounds.map((round) => round.map((time) => Number(ms(time)))));
  // A clock that did not move for the larger size would give 0 and pass.
  if (!(small > 0 && large > 0))
    throw new Error(`${label}: the clock did not measure the ${work.runs}; ${times}; ${each}`);
  if (!withinBound)
    throw new Error(`${label} grew too fast with the size: ${read}, over the bound of ${bound}; ${times}; ${each}`);
  return `${label}: ${read} (bound ${bound}); ${times}${rounds.length > GROWTH_ROUNDS ? `; ${each}` : ""}`;
}

/**
 * Runs a timing program through the loader, or with `test262Host` the program
 * at its path as a module on GocciaTest262Runner's host from its directory,
 * and returns the rounds it printed as JSON, each a pair of times in ms.
 * `runs` names what was timed, for the errors, which carry the loader's error
 * and stderr or the output that was not JSON. Shared by expectGrowsLinearly and checks that time two ways of doing
 * one piece of work in the same alternating rounds.
 */
export function readTimedRounds(
  runs: string,
  args: string[],
  opts: { timeout: number; bin?: string; test262Host?: { path: string; dir: string } },
): GrowthRound[] {
  const res = opts.test262Host
    ? runOnTest262Host(opts.test262Host.path, opts.test262Host.dir, args, opts.timeout)
    : runLoaderJson("", args, { timeout: opts.timeout, bin: opts.bin });
  if (res.exitCode !== 0 || res.json.ok !== true)
    throw new Error(`the timed ${runs} should run, got exit ${res.exitCode} ${JSON.stringify(res.json.error)}; ` +
      `stderr ${JSON.stringify(res.stderr)}`);
  try {
    return JSON.parse(normalizeLineEndings(res.json.output));
  } catch (error) {
    throw new Error(`the timed ${runs} should print their rounds as JSON, got ${JSON.stringify(res.json.output)}`,
      { cause: error });
  }
}

/**
 * Asserts that one run of `work` at `smallSize * GROWTH_FACTOR` takes at
 * most `bound` times as long as GROWTH_FACTOR runs at `smallSize`, by both
 * readings of the rounds `measureGrowth` takes: GROWTH_ROUNDS alternating
 * rounds in one process, and as many again in another while a reading is over
 * the bound. Prints what it read when it passes, and every round when it
 * needed more than one process. `bound` sits between the largest ratio the
 * current engine gave and the smallest the regression the check guards
 * against gave, near the middle of the two as a ratio, both measured on the
 * macOS Intel runner (for the parse checks they were closer there than on an
 * arm64 Mac). Those ratios were read from the fastest of each size alone:
 * measure a new bound's by both readings.
 * `timeout` only guards each process against a hang: it should let the
 * regression finish its rounds, so that it fails on its ratio. `bin` names
 * another loader binary. `test262Host` runs the program as a module on
 * GocciaTest262Runner's host (`--eval-host`), whose profile is unrestricted,
 * so that its sources go through the pre-parser the loader's restricted
 * profile leaves out; its imports resolve against `tmp`, and `work.args` go to
 * the runner.
 */
export function expectGrowsLinearly(
  label: string,
  tmp: string,
  work: GrowthWork,
  smallSize: number,
  opts: { bound: number; timeout: number; bin?: string; test262Host?: boolean },
): void {
  const sizes = [smallSize, smallSize * GROWTH_FACTOR];
  const path = join(tmp, "growth.js");
  writeFileSync(path, growthProgram(work, smallSize));
  const growth = measureGrowth(opts.bound, () => {
    try {
      return opts.test262Host
        ? readTimedRounds(work.runs, work.args ?? [], { timeout: opts.timeout, test262Host: { path, dir: tmp } })
        : readTimedRounds(work.runs, [...(work.args ?? []), path], { timeout: opts.timeout, bin: opts.bin });
    } catch (error) {
      // Work that grows with the square of its size may not finish its rounds
      // before the timeout.
      throw new Error(`${label} (${sizes[0]} and ${sizes[1]} ${work.unit} in ${GROWTH_ROUNDS} rounds): ` +
        `${error instanceof Error ? error.message : String(error)}`, { cause: error });
    }
  });
  console.log(`  ${growthVerdict(label, work, smallSize, opts.bound, growth)}`);
}

/** The text `before`, then `open` repeated `depth` times, `inner`, `close`
 * repeated `depth` times, and `after`. */
export interface NestedText {
  before: string;
  open: string;
  inner: string;
  close: string;
  after: string;
}

/** goccia:ast's `parse(text, parseOptions)` of `shape` nested `depth` levels
 * deep, as the work of a growth check; the text is built before the clock
 * starts. */
export function parseWork(shape: NestedText, parseOptions: Record<string, unknown>): GrowthWork {
  return {
    source: `import { parse } from "goccia:ast";
const shape = ${JSON.stringify(shape)};
const options = ${JSON.stringify(parseOptions)};
const prepare = (depth) =>
  shape.before + shape.open.repeat(depth) + shape.inner + shape.close.repeat(depth) + shape.after;
const work = (text) => parse(text, options);`,
    unit: "levels",
    run: "read",
    runs: "reads",
    args: ["--experimental-ast"],
  };
}
