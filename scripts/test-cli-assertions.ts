#!/usr/bin/env bun
/**
 * test-cli-assertions.ts
 *
 * Unit tests for scripts/test-cli/assertions.ts — the shared output-matching
 * helpers used by every scripts/test-cli*.ts harness.
 *
 * `containsLine` is the reason this file exists. It used to be implemented as
 * `s.includes("\n" + value + "\n")`, which cannot match the first line of a
 * capture (no preceding newline) nor the last line of a capture that lacks a
 * trailing newline. Harness authors compensated with local wrappers that
 * prepended "\n" to the capture, which hid the defect instead of fixing it.
 * These cases pin both halves of the contract: every line matches, including
 * the boundaries, and the match stays whole-line ("ok" never matches "not ok").
 *
 * It also tests how scripts/test-cli/growth.ts judges a growth check's rounds,
 * on rounds recorded on held-up machines and on made-up ones: no machine can
 * be held up on demand here. The same goes for scripts/test-cli/pauses.ts,
 * which tells a slow program from a check that stood still.
 *
 * Run: bun run scripts/test-cli-assertions.ts
 */

import { readFileSync } from "fs";
import { join } from "path";
import { containsLine, normalizeLineEndings, sourceInputs } from "./test-cli/assertions";
import { GROWTH_RUNS, type GrowthRound, growthVerdict, measureGrowth } from "./test-cli/growth";
import { type AbortRound, judgeAbortRound, PauseWatch } from "./test-cli/pauses";
import { clean, mkdtemp } from "./test-cli/tmpdir";

let passed = 0;

function assert(condition: unknown, message: string): void {
  if (!condition) throw new Error(`Assertion failed: ${message}`);
  passed++;
}

function assertEqual<T>(actual: T, expected: T, message: string): void {
  if (actual !== expected)
    throw new Error(
      `Assertion failed: ${message}\n  expected: ${JSON.stringify(expected)}\n  actual:   ${JSON.stringify(actual)}`,
    );
  passed++;
}

// -- Line position: first, middle, last ------------------------------------------

console.log("containsLine() matches every line position...");
{
  const capture = "first\nmiddle\nlast\n";

  // The regression the helper was fixed for: the first line has no preceding
  // newline, so the old `\n<value>\n` search could never match it.
  assert(containsLine(capture, "first"), "first line matches");
  assert(containsLine(capture, "middle"), "middle line matches");
  assert(containsLine(capture, "last"), "last line matches");
  assert(!containsLine(capture, "absent"), "absent value does not match");
}

console.log("containsLine() matches the last line without a trailing newline...");
{
  // The other half of the old defect: with no trailing newline there is no
  // closing `\n` for the final line to anchor against.
  const capture = "first\nmiddle\nlast";

  assert(containsLine(capture, "first"), "first line matches (no trailing LF)");
  assert(containsLine(capture, "middle"), "middle line matches (no trailing LF)");
  assert(containsLine(capture, "last"), "last line matches (no trailing LF)");
}

console.log("containsLine() handles single-line captures...");
{
  // A single-line capture is simultaneously the first and the last line — the
  // old implementation could not match it in either form.
  assert(containsLine("only\n", "only"), "single line with trailing LF");
  assert(containsLine("only", "only"), "single line without trailing LF");
  assert(!containsLine("only\n", "onl"), "single line is not matched by a prefix");
}

console.log("containsLine() handles empty captures...");
{
  assertEqual(containsLine("", "anything"), false, "empty capture matches nothing");
  assertEqual(containsLine("", ""), false, "empty capture has no empty line either");
}

console.log("containsLine() treats a trailing terminator as a terminator...");
{
  // "a\n" is one line, not a line plus a following empty line. "a\n\n" is a
  // line followed by a genuinely blank line.
  assertEqual(containsLine("a\n", ""), false, "trailing LF does not create a blank line");
  assertEqual(containsLine("a\n\n", ""), true, "a real blank line matches the empty needle");
  assertEqual(containsLine("a\n\nb\n", ""), true, "an interior blank line matches");
  assertEqual(containsLine("a\r\n", ""), false, "trailing CRLF does not create a blank line");
}

// -- Whole-line matching, not substring matching ---------------------------------

console.log("containsLine() matches whole lines, never substrings...");
{
  // The point of the helper: a TAP-shaped "not ok" line must not satisfy an
  // assertion that the output contains "ok".
  const tap = "not ok 1 - fails\nnot ok 2 - fails\n";
  assertEqual(containsLine(tap, "ok"), false, '"ok" does not match "not ok 1 - fails"');
  assertEqual(containsLine("ok\nnot ok\n", "ok"), true, '"ok" matches its own line');

  assertEqual(containsLine("prefix-value\n", "value"), false, "suffix of a line does not match");
  assertEqual(containsLine("value-suffix\n", "value"), false, "prefix of a line does not match");
  assertEqual(containsLine("  value\n", "value"), false, "leading whitespace is significant");
  assertEqual(containsLine("value \n", "value"), false, "trailing whitespace is significant");

  // A multi-line needle can never be a single line, so it never matches.
  assertEqual(containsLine("a\nb\n", "a\nb"), false, "a multi-line needle matches no single line");
}

// -- CRLF tolerance ---------------------------------------------------------------

console.log("containsLine() tolerates CRLF captures...");
{
  // Pascal's WriteLn emits \r\n on Windows; the harnesses compare against LF
  // needles, so CRLF captures must match identically.
  const crlf = "first\r\nmiddle\r\nlast\r\n";
  assert(containsLine(crlf, "first"), "CRLF first line matches");
  assert(containsLine(crlf, "middle"), "CRLF middle line matches");
  assert(containsLine(crlf, "last"), "CRLF last line matches");
  assert(containsLine("first\r\nlast", "last"), "CRLF capture without trailing terminator");
  assert(containsLine("only\r", "only"), "capture ending in a bare CR");

  // Mixed endings occur when a Windows-built binary's output is concatenated
  // with harness-generated text.
  assert(containsLine("first\r\nmiddle\nlast\r\n", "middle"), "mixed CRLF/LF capture");

  // CRLF tolerance must not become substring tolerance.
  assertEqual(containsLine("not ok\r\n", "ok"), false, "CRLF capture is still whole-line");
}

// -- normalizeLineEndings() -------------------------------------------------------

console.log("normalizeLineEndings() folds captures to LF...");
{
  assertEqual(normalizeLineEndings("a\r\nb\r\n"), "a\nb\n", "CRLF string folds to LF");
  assertEqual(normalizeLineEndings("a\nb\n"), "a\nb\n", "LF string is unchanged");
  assertEqual(normalizeLineEndings(["a", "b"]), "a\nb\n", "array joins with a trailing LF");
  assertEqual(normalizeLineEndings([]), "", "empty array yields an empty string");
  assertEqual(normalizeLineEndings([""]), "\n", "one empty line yields one LF");
  assertEqual(normalizeLineEndings(["a", ""]), "a\n\n", "an empty last line keeps its LF");

  // The two helpers compose: a normalized capture matches the same lines.
  assert(
    containsLine(normalizeLineEndings(["first", "middle", "last"]), "first"),
    "normalized array capture matches its first line",
  );
  assert(
    containsLine(normalizeLineEndings(["first", "middle", "last"]), "last"),
    "normalized array capture matches its last line",
  );
}

// -- sourceInputs() ---------------------------------------------------------------

console.log("sourceInputs() hands one source over on stdin, as .js and as .ts...");
{
  const dir = mkdtemp("goccia-source-inputs-");
  try {
    const source = "let x = 1;\n";
    const inputs = sourceInputs(dir, source);

    assertEqual(
      inputs.map((input) => input.where).join(","),
      "stdin,case.js,case.ts",
      "three inputs, standard input first",
    );
    assertEqual(inputs[0].stdin, source, "standard input carries the source");
    assertEqual(inputs[0].args.length, 0, "standard input names no file");
    for (const { where, stdin, args } of inputs.slice(1)) {
      assertEqual(stdin, "", `${where} leaves standard input empty`);
      assertEqual(args.join(","), join(dir, where), `${where} is named by its path in the directory`);
      assertEqual(readFileSync(args[0], "utf8"), source, `${where} holds the source`);
    }

    // One directory serves a list of sources: each call replaces both files.
    const replaced = "let y = 2;\n";
    for (const { where, args } of sourceInputs(dir, replaced).slice(1))
      assertEqual(readFileSync(args[0], "utf8"), replaced, `a second source replaces ${where}`);
  } finally {
    clean(dir);
  }
}

// -- measureGrowth() --------------------------------------------------------------

/** What measureGrowth makes of processes that print these rounds in turn, and how many of them it started. */
function growthOf(bound: number, processes: GrowthRound[][]) {
  let started = 0;
  const growth = measureGrowth(bound, () => {
    assert(started < processes.length, `no more than ${processes.length} processes start`);
    return processes[started++];
  });
  return { ...growth, started };
}

console.log("measureGrowth() stops at the first process that is within the bound by both readings...");
{
  const { started, small, large, fastestRatio, medianRatio, withinBound } = growthOf(2.5, [[[44, 90], [40, 60], [41, 50]]]);
  assertEqual(started, 1, "one process is enough");
  assertEqual(withinBound, true, "both readings are within the bound");
  assertEqual([small, large, fastestRatio].join(), [40, 50, 50 / 40].join(), "the fastest of each size, from two rounds");
  assertEqual(medianRatio, 60 / 40, "the median of the rounds' own ratios");
  assertEqual(growthOf(2.5, [[[10, 20], [10, 30]]]).medianRatio, 2.5, "an even number of rounds has two in the middle");
  assertEqual(growthOf(3, [[[10, 20], [10, 100], [10, 30]]]).medianRatio, 3, "the ratios are sorted as numbers");
  assertEqual(growthOf(2.5, [[[10, 25], [20, 25]]]).started, 1, "a reading at the bound is within it");
}

console.log("measureGrowth() times linear work again after a held-up process...");
{
  // The check that failed on linear work in a full CI run on the macOS Intel runner (#3833): the machine left one
  // smaller stretch alone and no larger one.
  const heldUp: GrowthRound[] = [[43.5, 318.4], [210.4, 229.4], [88.1, 236.4], [134.7, 217.4], [171.9, 291.9],
    [157.5, 255.8], [155.3, 172.4], [112.8, 219.4], [68.2, 138.2]];
  const quieter: GrowthRound[] = [[130.2, 140.9], [45.1, 44.8]]; // made up
  const { started, rounds, small, large, withinBound } = growthOf(2.5, [heldUp, quieter]);
  assertEqual(started, 2, "the held-up process is over the bound, the two together are not");
  assertEqual(withinBound, true, "linear work passes");
  assertEqual(rounds.length, heldUp.length + quieter.length, "every round is kept");
  assertEqual([small, large].join(), "43.5,44.8", "the fastest smaller stretch is from the first process, the larger from the second");
}

console.log("measureGrowth() fails a regression in held-up processes...");
{
  // Two processes in a row of a parser that reads nested loop heads again at every level, 4 to 5 times as long at the
  // larger size, on a machine kept busy in waves: it left one larger stretch of the first alone and no smaller one.
  const lucky: GrowthRound[] = [[58, 161.4], [45.2, 143.9], [51.4, 238.5], [72.2, 326.4], [60.4, 242.8], [56.2, 311.7],
    [76, 310.1], [63.9, 280.5], [70, 98.3]];
  const usual: GrowthRound[] = [[12, 59.2], [12.5, 58.6], [17, 55.7], [12.4, 59.9], [11.2, 58.1], [12.4, 59.2],
    [14.4, 198.5], [69.3, 247.8], [60.6, 254.6]];
  assert(measureGrowth(Infinity, () => lucky).fastestRatio < 2.5, "the fastest of each size in the first process are within the bound");
  const processes = Array.from({ length: GROWTH_RUNS }, (_, i) => (i % 2 === 0 ? lucky : usual));
  const { started, fastestRatio, medianRatio, withinBound } = growthOf(2.5, processes);
  assertEqual(started, GROWTH_RUNS, "it is timed to the last process");
  assertEqual(withinBound, false, "a regression fails");
  assertEqual(fastestRatio, 55.7 / 11.2, "the fastest of all the processes are compared");
  assertEqual(medianRatio, (280.5 / 63.9 + 326.4 / 72.2) / 2, "the median is of all the rounds, between those of the two processes");
}

console.log("measureGrowth() fails when either reading stays over the bound...");
{
  const same = (rounds: GrowthRound[]) => Array.from({ length: GROWTH_RUNS }, () => rounds);
  assertEqual(growthOf(2.5, same([[10, 30], [40, 30], [40, 30]])).withinBound, false, "the fastest alone is over it");
  assertEqual(growthOf(2.5, same([[10, 30], [10, 30], [10, 20]])).withinBound, false, "the median alone is over it");
}

console.log("growthVerdict() passes a check, or throws what it read...");
{
  const verdict = (processes: GrowthRound[][]) => {
    try {
      return growthVerdict("a nest", { unit: "levels", run: "read", runs: "reads" }, 50, 2.5, growthOf(2.5, processes));
    } catch (error) {
      return `threw ${(error as Error).message}`;
    }
  };
  const same = (rounds: GrowthRound[]) => Array.from({ length: GROWTH_RUNS }, () => rounds);
  assertEqual(verdict([[[10, 20], [12, 18]]]),
    "a nest: one read of 400 levels took 1.80 times as long as 8 reads of 50 levels by the fastest of each and 1.75 times " +
    "by the median round (bound 2.5); fastest of 2 rounds: 8 reads of 50 levels 10.0 ms, one of 400 levels 18.0 ms",
    "a check within its bound says what it read");
  const failed = verdict(same([[10, 40]]));
  assert(failed.startsWith("threw a nest grew too fast with the size: one read of 400 levels took 4.00 times as long"),
    `a check over its bound throws its readings, got ${failed}`);
  assert(failed.endsWith("in ms: " + JSON.stringify(same([[10, 40]]).flat())), `and every round, got ${failed}`);
  const over: GrowthRound[] = Array.from({ length: 9 }, () => [10, 40]);
  const within: GrowthRound[] = Array.from({ length: 10 }, () => [10, 10]);
  const second = verdict([over, within]);
  assert(second.startsWith("a nest: one read of 400 levels took 1.00 times as long"), `a second process can pass a check, got ${second}`);
  assert(second.endsWith("in ms: " + JSON.stringify([...over, ...within])), `and the check then says every round, got ${second}`);
  for (const stopped of [[[10, 0]], [[0, 0]]] as GrowthRound[][])
    assert(verdict(same(stopped)).startsWith("threw a nest: the clock did not measure the reads"), "a clock that did not move throws");
}

console.log("PauseWatch adds up when its process stood still...");
{
  let now = 1000;
  const watch = new PauseWatch(() => now);
  watch.stop(); // the ticks below are the only ones
  const tickAfter = (ms: number) => {
    now += ms;
    watch.tick();
  };
  tickAfter(10);
  tickAfter(26); // a late timer of Windows
  assertEqual(watch.between(1000, now), 0, "a timer that is a little late is no pause");
  tickAfter(510); // due at 1046, ran at 1546
  tickAfter(10);
  assertEqual(watch.between(1000, now), 500, "a pause is the time from the tick that was due to the one that ran");
  assertEqual(watch.between(1000, Infinity), 500, "a connection that never closed counts all of it");
  assertEqual(watch.between(1100, 1200), 100, "only the part between the two times counts");
  assertEqual(watch.between(1550, now), 0, "a pause before the first time does not count");
  now += 310; // no tick yet
  assertEqual(watch.between(1000, now), 800, "a pause that has just ended counts before the next tick");
}

console.log("judgeAbortRound() tells a held slot from a check that stood still...");
{
  const judge = (round: AbortRound) => judgeAbortRound(round, 1500, 2000);
  assertEqual(judge({ closed: 63, answered: 76, paused: 0 }), "passed", "a usual round passes");
  assertEqual(judge({ closed: 2426, answered: 2425, paused: 0 }), "held", "the round of #4056 fails when the check ran all the while");
  assertEqual(judge({ closed: 2426, answered: 2425, paused: 2300 }), "late", "and is repeated when it stood still");
  assertEqual(judge({ closed: 2426, answered: 2425, paused: 849 }), "held", "a pause too short for the excess does not excuse it");
  assertEqual(judge({ closed: 2426, answered: 100, paused: 2426 }), "late", "a pause never passes a round whose close came late");
  assertEqual(judge({ closed: 100, answered: 2300, paused: 0 }), "late", "only a late answer is repeated");
  assertEqual(judge({ closed: Infinity, answered: 100, paused: 5000 }), "held", "a connection that never closed fails whatever the pause");
}

console.log(`\ntest-cli assertions: ${passed} assertions passed.`);
