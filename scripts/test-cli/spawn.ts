/**
 * How the scripts/test-cli*.ts harnesses start a child process and read what
 * it wrote, and how a failed check says what its runs returned.
 *
 * spawnSync() takes Bun.spawnSync()'s command array and options, except
 * `stdio` and `maxBuffer`, and returns what it returns, with one difference:
 * a stream the caller reads ("pipe", the default) goes to a file, which is
 * read once the child has exited. Through Bun.spawnSync() a child's exit code
 * can arrive without its output: Bun 1.3.14 closes the pipes of a synchronous
 * child when it handles the exit, without reading them a last time (the
 * `is_sync` branch of the exit handler in its
 * src/runtime/api/bun/subprocess.zig), so what is still in a pipe then is
 * dropped and the run returns the child's own exit code with an empty stream.
 * Counting runs on GitHub's macOS runners returned a child's exit code with an
 * empty stream through pipes with 6 and with 12 processes spawning at once,
 * never with 1 or 3 and never through files (the counts are in issue #2945).
 * They show the loss, not that this close is its cause. It is reported
 * upstream as oven-sh/bun#46142, whose answer says oven-sh/bun#33832 removed
 * that close in Bun 1.4.0. A file has no reader that can be closed early.
 *
 * Every run is also noted in a short journal: its command line, exit code,
 * signal, the byte counts of both streams and stderr's text. A check that
 * fails gets the last runs printed with it, so an empty stream shows as
 * "stdout 0 bytes" next to the exit code rather than as a blank after a colon:
 *
 * - SectionRunner (sections.ts) adds the runs of a failed section to its
 *   message.
 * - A check that collects its own failures adds describeRunsSince(mark), or
 *   describeUnreportedRunsSince() for the runs no report has printed yet.
 * - A check that ends with a failing exit code gets the runs after its last
 *   such report printed on stderr as it exits: its last runs when it made no
 *   report, and none once it has said runsReported().
 *
 * Two other ways to start a child keep their pipes and only note the run:
 * a helper that starts a child with Bun.spawn() reads the streams itself and
 * calls recordSpawned(), and a shell line goes through the `$` exported here,
 * which is Bun's with the note added.
 * scripts/test-cli-spawn.ts tests this module.
 */

import { $ as bunShell } from "bun";
import { readFileSync, rmSync } from "node:fs";
import { join } from "node:path";
import { clean, mkdtemp } from "./tmpdir";

/** What one run returned. */
export type RunFacts = {
  /** The command line, program first; for a shell line, the line as written. */
  command: readonly string[];
  /** True for a line run through `$`, which reports no signal: one shows as exit code 128 plus its number. */
  shellLine: boolean;
  /** null when a signal ended the child. */
  exitCode: number | null;
  /** The signal that ended the child, or null. */
  signalCode: string | null;
  /** True when the run's own time limit ended it. */
  timedOut: boolean;
  /** Bytes the stream held, or null when the caller did not read it. */
  stdoutBytes: number | null;
  stderrBytes: number | null;
  /** stderr as text, cut to STDERR_LIMIT characters; null when not read. */
  stderr: string | null;
};

type BunSyncOptions = NonNullable<Parameters<typeof Bun.spawnSync>[1]>;
type BunSyncResult = ReturnType<typeof Bun.spawnSync>;

/**
 * Bun.spawnSync()'s result and the run's facts. A stream the caller reads is
 * a buffer. The type says so of both streams: one the caller does not read
 * ("inherit", "ignore", a file) is whatever Bun returns for it.
 */
export type SpawnSyncResult = Omit<BunSyncResult, "stdout" | "stderr"> & {
  stdout: Buffer;
  stderr: Buffer;
  run: RunFacts;
};

/** Runs a failure report prints, and so the runs the journal keeps. */
const REPORTED_RUNS = 3;
/** Characters of stderr and of a command line a report prints. */
const STDERR_LIMIT = 2000;
const COMMAND_LIMIT = 400;

const journal: RunFacts[] = [];
let recorded = 0;
/** How many of the noted runs a report has covered: describeRunsSince() and runsReported() move it. */
let reportedUpTo = 0;
let captureDirectory: string | undefined;
let captureCount = 0;

/** The path of a capture file, in the directory this process keeps them in, made on first use. */
function captureFile(suffix: string): string {
  captureDirectory ??= mkdtemp("goccia-spawn-");
  return join(captureDirectory, `${captureCount}.${suffix}`);
}

/** A capture file's bytes; the file is removed. */
function takeCapture(path: string): Buffer {
  try {
    return readFileSync(path);
  } finally {
    // Windows refuses to remove a file a surviving grandchild still has open.
    // The exit handler tries again with the whole directory; a file still held
    // then stays behind in the temporary directory.
    try {
      rmSync(path, { force: true });
    } catch {}
  }
}

const reads = (stream: unknown): boolean => stream === undefined || stream === "pipe";

/**
 * Bun.spawnSync(command, options), with every stream the caller reads sent
 * to a file and read after the child has exited. `stdout` and `stderr` of the
 * result are buffers when read and whatever Bun returns otherwise ("inherit",
 * "ignore", a file). `maxBuffer` is refused: a stream that goes to a file is
 * kept whole. With `noted` false the run stays out of the journal: for a probe
 * a helper repeats while the run under test goes on, such as a memory sample.
 */
export function spawnSync(command: string[], options: BunSyncOptions = {}, noted = true): SpawnSyncResult {
  if ("stdio" in options) throw new Error("spawnSync: name the streams as stdin, stdout and stderr, not as stdio");
  if ("maxBuffer" in options) throw new Error("spawnSync: maxBuffer is not supported, a stream the caller reads is kept whole");
  captureCount++;
  const stdoutPath = reads(options.stdout) ? captureFile("out") : undefined;
  const stderrPath = reads(options.stderr) ? captureFile("err") : undefined;
  let proc: BunSyncResult;
  let stdout: Buffer | undefined;
  let stderr: Buffer | undefined;
  let readError: unknown;
  try {
    proc = Bun.spawnSync(command, {
      ...options,
      ...(stdoutPath !== undefined && { stdout: Bun.file(stdoutPath) }),
      ...(stderrPath !== undefined && { stderr: Bun.file(stderrPath) }),
    } as BunSyncOptions);
  } finally {
    // After a spawn that threw, the files may not exist: nothing is read.
    for (const path of [stdoutPath, stderrPath]) {
      if (path === undefined) continue;
      let bytes: Buffer | undefined;
      try {
        bytes = takeCapture(path);
      } catch (error) {
        readError ??= error;
      }
      if (path === stdoutPath) stdout = bytes;
      else stderr = bytes;
    }
  }
  const signalCode = (proc as { signalCode?: string }).signalCode ?? null;
  if ((stdoutPath !== undefined && stdout === undefined) || (stderrPath !== undefined && stderr === undefined))
    throw new Error(
      `spawnSync: the output of ${commandLine(command)} could not be read back ` +
        `(exit code ${proc.exitCode}, signal ${signalCode ?? "none"})`,
      { cause: readError },
    );
  const facts: RunFacts = {
    command,
    shellLine: false,
    exitCode: proc.exitCode,
    signalCode,
    timedOut: (proc as { exitedDueToTimeout?: boolean }).exitedDueToTimeout === true,
    stdoutBytes: stdout === undefined ? null : stdout.length,
    stderrBytes: stderr === undefined ? null : stderr.length,
    stderr: stderr === undefined ? null : stderr.toString(),
  };
  const run = noted ? recordRun(facts) : keptFacts(facts);
  return {
    ...proc,
    stdout: stdout ?? (proc.stdout as Buffer),
    stderr: stderr ?? (proc.stderr as Buffer),
    run,
  } as SpawnSyncResult;
}

/** A run's facts as the journal keeps them: its own copy of the command line, stderr cut to its limit. */
function keptFacts(facts: RunFacts): RunFacts {
  return {
    ...facts,
    command: [...facts.command],
    stderr: facts.stderr === null ? null : bounded(facts.stderr, STDERR_LIMIT),
  };
}

/** Notes a run in the journal and returns the facts as kept. */
function recordRun(facts: RunFacts): RunFacts {
  const kept = keptFacts(facts);
  journal.push(kept);
  if (journal.length > REPORTED_RUNS) journal.shift();
  recorded++;
  return kept;
}

/**
 * Notes a child that a helper started with Bun.spawn(), once its exit is
 * known. `stdout` and `stderr` are what the helper read of each stream (a
 * text counts as its UTF-8 bytes), or null for a stream it did not read.
 */
export function recordSpawned(
  command: readonly string[],
  child: { exitCode: number | null; signalCode: string | null },
  stdout: string | Uint8Array | null,
  stderr: string | Uint8Array | null,
): RunFacts {
  const size = (stream: string | Uint8Array | null): number | null =>
    stream === null ? null : typeof stream === "string" ? Buffer.byteLength(stream) : stream.length;
  return recordRun({
    command,
    shellLine: false,
    exitCode: child.exitCode,
    signalCode: child.signalCode,
    timedOut: false,
    stdoutBytes: size(stdout),
    stderrBytes: size(stderr),
    stderr: stderr === null ? null : typeof stderr === "string" ? stderr : Buffer.from(stderr).toString(),
  });
}

type ShellResult = { exitCode: number; stdout: Uint8Array; stderr: Uint8Array };

const isShellResult = (value: unknown): value is ShellResult =>
  typeof value === "object" && value !== null && typeof (value as ShellResult).exitCode === "number" &&
  (value as ShellResult).stdout instanceof Uint8Array && (value as ShellResult).stderr instanceof Uint8Array;

/** A shell line as written, each interpolated value in its place. */
function shellText(strings: readonly string[], values: readonly unknown[]): string {
  const shown = (value: unknown): string =>
    typeof value === "string" ? value
    : Array.isArray(value) ? value.map(shown).join(" ")
    : typeof (value as { raw?: unknown } | null)?.raw === "string" ? (value as { raw: string }).raw
    : String(value);
  return strings.map((text, index) => (index < values.length ? text + shown(values[index]) : text)).join("");
}

/**
 * Bun's `$`, with the line's result noted in the journal when it settles: the
 * line as written, its exit code, the byte counts of what it captured and
 * stderr's text. A line that redirects stderr (`2>&1`) captures none of it.
 * The result of a line that throws on a failing exit code is noted too.
 */
export function $(...template: Parameters<typeof bunShell>): ReturnType<typeof bunShell> {
  const [strings, ...values] = template;
  const promise = bunShell(...template);
  const line = shellText(strings, values);
  const then = promise.then;
  let noted = false;
  const note = (result: unknown): void => {
    if (noted || !isShellResult(result)) return;
    noted = true;
    recordRun({
      command: [line],
      shellLine: true,
      exitCode: result.exitCode,
      signalCode: null,
      timedOut: false,
      stdoutBytes: result.stdout.length,
      stderrBytes: result.stderr.length,
      stderr: Buffer.from(result.stderr).toString(),
    });
  };
  // Every way to take a line's result (await, text(), lines()) goes through then().
  promise.then = function (this: typeof promise, onFulfilled, onRejected) {
    return then.call(
      this,
      (output) => {
        note(output);
        return onFulfilled ? onFulfilled(output) : output;
      },
      (error) => {
        note(error);
        if (onRejected) return onRejected(error);
        throw error;
      },
    );
  } as typeof promise.then;
  return promise;
}

/** Leaves the middle out of a text longer than `limit` UTF-16 units and says how many characters that is. */
function bounded(text: string, limit: number): string {
  if (text.length <= limit) return text;
  const half = Math.floor(limit / 2);
  // A cut falls between characters, never between the two halves of a surrogate pair.
  const startsLowSurrogate = (index: number): boolean => (text.charCodeAt(index) & 0xfc00) === 0xdc00;
  const headEnd = startsLowSurrogate(half) ? half - 1 : half;
  const tailStart = startsLowSurrogate(text.length - half) ? text.length - half + 1 : text.length - half;
  // The two halves of a surrogate pair are one character.
  let leftOut = 0;
  for (let index = headEnd; index < tailStart; index++) if (!startsLowSurrogate(index)) leftOut++;
  return `${text.slice(0, headEnd)}\n... ${leftOut} characters left out ...\n${text.slice(tailStart)}`;
}

function commandLine(command: readonly string[], shellLine = false): string {
  const line = shellLine
    ? `$ ${command.join(" ")}`
    : command.map((part) => (/^[\w@%+=:,./-]+$/.test(part) ? part : JSON.stringify(part))).join(" ");
  return bounded(line, COMMAND_LIMIT).replace(/\r?\n/g, " ");
}

const byteCount = (bytes: number | null): string => (bytes === null ? "not read" : `${bytes} byte${bytes === 1 ? "" : "s"}`);

/**
 * What a run returned, for a failure message: its exit code, its signal, the
 * byte counts of both streams and the command line on the first line, then
 * stderr's text: the journal's copy, which is cut to its limit, or `stderr`
 * when the caller holds the whole text and passes it.
 */
export function describeRun(run: RunFacts, stderr: string | null = run.stderr): string {
  const exit = run.exitCode === null ? "no exit code" : `exit ${run.exitCode}`;
  const signal = run.shellLine ? "a shell line reports no signal" : run.signalCode === null ? "no signal" : `signal ${run.signalCode}`;
  const head = `${exit}, ${signal}${run.timedOut ? " (timed out)" : ""}, stdout ${byteCount(run.stdoutBytes)}, ` +
    `stderr ${byteCount(run.stderrBytes)}: ${commandLine(run.command, run.shellLine)}`;
  if (stderr === null) return head;
  if (stderr === "") return `${head}\n  stderr: (empty)`;
  return `${head}\n  stderr:\n${stderr.replace(/\r?\n$/, "").split(/\r?\n/).map((line) => `    ${line}`).join("\n")}`;
}

/** A place in the journal, for describeRunsSince(). */
export function runMark(): number {
  return recorded;
}

/**
 * The runs noted since `mark`, at most the last REPORTED_RUNS of them, as
 * text to append to a failure message; empty when there are none. The title
 * says how many there were when not all are printed. The report at exit
 * leaves out the runs noted up to this call.
 */
export function describeRunsSince(mark: number): string {
  reportedUpTo = recorded;
  return describeLastRuns(recorded - mark, "before this");
}

/**
 * As describeRunsSince(), without the runs an earlier report already covered:
 * for a check that prints each failure as it finds it, and for a caller whose
 * callee may have reported its own runs.
 */
export function describeUnreportedRunsSince(mark = 0): string {
  return describeRunsSince(Math.max(mark, reportedUpTo));
}

/** Says that the check has printed its own report of every run so far, so none follows at exit. */
export function runsReported(): void {
  reportedUpTo = recorded;
}

/** The last runs of `total`, titled "The last 3 of the 12 runs <which> returned, oldest first:". */
function describeLastRuns(total: number, which: string): string {
  const count = Math.min(total, REPORTED_RUNS, journal.length);
  if (count <= 0) return "";
  const runs = journal.slice(journal.length - count);
  const title =
    total === 1 ? `The run ${which} returned:`
    : count === total ? `The ${count} runs ${which} returned, oldest first:`
    : `The last ${count} of the ${total} runs ${which} returned, oldest first:`;
  return `\n${title}\n${runs.map((run) => `  - ${describeRun(run).replace(/\n/g, "\n    ")}`).join("\n")}`;
}

process.on("exit", (code) => {
  if (code !== 0) {
    const report = describeLastRuns(
      recorded - reportedUpTo,
      reportedUpTo === 0 ? "this script made" : "this script made since its last report",
    );
    if (report !== "") console.error(report);
  }
  if (captureDirectory !== undefined) {
    try {
      clean(captureDirectory);
    } catch {}
  }
});
