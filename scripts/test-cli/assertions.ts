/**
 * Shared output-matching helpers for the scripts/test-cli*.ts harnesses.
 *
 * Pascal's WriteLn writes \r\n on Windows, so every matcher here has to treat
 * CRLF and LF captures identically.
 */

import { writeFileSync } from "fs";
import { join } from "path";

import { RUNNER } from "./binaries";
import { describeRun, spawnSync } from "./spawn";

/**
 * Returns true when `value` appears on its own line in `s`, CRLF-tolerant.
 *
 * Whole-line, not substring: `containsLine(out, "ok")` must not match a line
 * reading `not ok`. Every line counts, including the first and the last —
 * a capture is split into lines rather than searched for `\n<value>\n`, which
 * can never match a boundary line.
 *
 * A single trailing line terminator is a terminator, not a following empty
 * line, so `containsLine("a\n", "")` is false while `containsLine("a\n\n", "")`
 * is true. An empty capture has no lines at all.
 */
export const containsLine = (s: string, value: string): boolean => {
  if (s.length === 0) return false;
  const lines = s.split(/\r?\n/);
  // Drop the empty segment produced by a trailing terminator (not a line).
  if (lines[lines.length - 1] === "") lines.pop();
  // A capture ending in a bare CR (no LF) still ends that line there.
  return lines.some((line) => line.replace(/\r$/, "") === value);
};

/** Whether `runLoaderJson` can apply `memoryCapMiB` here (Linux only). */
export const canCapMemory = process.platform === "linux";

export function runLoaderJson(
  source: string,
  extraArgs?: string[],
  opts?: {
    bin?: string;
    timeout?: number;
    env?: Record<string, string | undefined>;
    /** Address-space cap in MiB for the child on Linux (`ulimit -v`), so a
     * regression that lets a huge-array case allocate cannot exhaust the host. */
    memoryCapMiB?: number;
  },
): { exitCode: number; json: any; stderr: string } {
  const hasOutputFlag = extraArgs?.some((a) => a.startsWith("--output="));
  const spawnOpts: {
    stdin: Uint8Array;
    stdout: "pipe";
    stderr: "pipe";
    timeout?: number;
    env?: Record<string, string | undefined>;
  } = {
    stdin: new TextEncoder().encode(source),
    stdout: "pipe",
    stderr: "pipe",
  };
  if (opts?.timeout != null) spawnOpts.timeout = opts.timeout;
  if (opts?.env != null) spawnOpts.env = opts.env;
  const command = [
    opts?.bin ?? RUNNER,
    ...(hasOutputFlag ? [] : ["--output=json"]),
    ...(extraArgs ?? []),
  ];
  const capped =
    opts?.memoryCapMiB != null && process.platform === "linux"
      ? ["sh", "-c", `ulimit -v ${opts.memoryCapMiB * 1024} && exec "$@"`, "sh", ...command]
      : command;
  const proc = spawnSync(capped, spawnOpts);
  const stdout = proc.stdout.toString();
  const stderr = proc.stderr.toString();
  // A killed process has no exit code. With `timeout` set this is the signal
  // that the loader never terminated — report that directly instead of letting
  // it surface as an unparseable-JSON failure.
  if (proc.exitCode === null)
    throw new Error(
      `runLoaderJson: loader did not exit${
        opts?.timeout != null ? ` within ${opts.timeout}ms` : ""
      } (timed out)\n${describeRun(proc.run, stderr)}`,
    );
  let json: any;
  try {
    json = JSON.parse(stdout);
  } catch (e: any) {
    // The run's facts first: an empty stdout shows as "stdout 0 bytes".
    throw new Error(`runLoaderJson: failed to parse JSON: ${e.message}\n${describeRun(proc.run, stderr)}\nstdout: ${stdout}`);
  }
  return { exitCode: proc.exitCode, json, stderr };
}

/**
 * Runs the loader on `source` in its human-readable output mode and returns
 * the exit code and what it printed on both streams, stdout then stderr, with
 * CRLF read as LF. For checks of the text a person reads, such as the
 * `Suggestion:` line of an error, which `--output=json` does not carry.
 * `opts.bin` names another loader binary, `opts.timeout` bounds the run in
 * milliseconds; a killed process throws, as {@link runLoaderJson} does.
 */
export function runLoaderText(
  source: string,
  extraArgs?: string[],
  opts?: { bin?: string; timeout?: number },
): { exitCode: number; text: string } {
  const spawnOpts: {
    stdin: Uint8Array;
    stdout: "pipe";
    stderr: "pipe";
    timeout?: number;
  } = {
    stdin: new TextEncoder().encode(source),
    stdout: "pipe",
    stderr: "pipe",
  };
  if (opts?.timeout != null) spawnOpts.timeout = opts.timeout;
  const proc = spawnSync([opts?.bin ?? RUNNER, ...(extraArgs ?? []), "-"], spawnOpts);
  if (proc.exitCode === null)
    throw new Error(
      `runLoaderText: loader did not exit${
        opts?.timeout != null ? ` within ${opts.timeout}ms` : ""
      } (timed out)\n${describeRun(proc.run)}`,
    );
  return {
    exitCode: proc.exitCode,
    text: normalizeLineEndings(proc.stdout.toString() + proc.stderr.toString()),
  };
}

/**
 * Asserts the loader rejects `source` with a positioned SyntaxError.
 *
 * `opts.timeout` bounds the run — required for sources that must be proven to
 * terminate, where a regression hangs the process instead of failing an
 * assertion. `opts.messageIncludes` pins the diagnostic so an unrelated syntax
 * error cannot satisfy the assertion, and `opts.message` pins the whole
 * message, for a diagnostic whose text starts another one's ("Expected
 * variable name" and "Expected variable name in for-init"). `opts.line` and
 * `opts.column` pin the
 * reported source position for errors whose position is itself the thing under
 * test, and `opts.fileName` pins `error.fileName` (such as `<stdin>` or an
 * imported module path).
 */
export function assertSyntaxError(
  source: string,
  desc: string,
  extraArgs?: string[],
  opts?: {
    timeout?: number;
    messageIncludes?: string;
    message?: string;
    line?: number;
    column?: number;
    fileName?: string;
  },
): void {
  const { exitCode, json } = runLoaderJson(source, extraArgs, opts);
  if (exitCode !== 1)
    throw new Error(`${desc} should exit 1, but exited ${exitCode}`);
  if (json.ok !== false || json.error?.type !== "SyntaxError")
    throw new Error(
      `${desc} should be SyntaxError, got ok=${json.ok} type=${json.error?.type}`,
    );
  if (
    typeof json.error.line !== "number" ||
    typeof json.error.column !== "number"
  )
    throw new Error(
      `${desc} should include numeric line and column, got line=${json.error.line} column=${json.error.column}`,
    );
  if (
    opts?.messageIncludes != null &&
    !String(json.error.message).includes(opts.messageIncludes)
  )
    throw new Error(
      `${desc} should mention ${JSON.stringify(opts.messageIncludes)}, got ${JSON.stringify(json.error.message)}`,
    );
  if (opts?.message != null && json.error.message !== opts.message)
    throw new Error(
      `${desc} should have the message ${JSON.stringify(opts.message)}, got ${JSON.stringify(json.error.message)}`,
    );
  if (opts?.line != null && json.error.line !== opts.line)
    throw new Error(
      `${desc} should be reported on line ${opts.line}, got line ${json.error.line}`,
    );
  if (opts?.column != null && json.error.column !== opts.column)
    throw new Error(
      `${desc} should be reported at column ${opts.column}, got ${json.error.line}:${json.error.column}`,
    );
  if (opts?.fileName != null && json.error.fileName !== opts.fileName)
    throw new Error(
      `${desc} should report fileName ${JSON.stringify(opts.fileName)}, got ${JSON.stringify(json.error.fileName)}`,
    );
}

/**
 * The three ways a harness hands one `source` to the loader: on standard
 * input, and as the files `case.js` and `case.ts`, which this writes into
 * `dir`. Each entry holds the `stdin` text and the `args` that name the file,
 * for {@link runLoaderJson} or {@link assertSyntaxError}, and `where` names
 * the input in a failure message. A later call with the same `dir` replaces
 * the two files, so one directory serves a whole list of sources.
 */
export function sourceInputs(
  dir: string,
  source: string,
): { where: string; stdin: string; args: string[] }[] {
  const viaFile = ["case.js", "case.ts"].map((name) => {
    const path = join(dir, name);
    writeFileSync(path, source);
    return { where: name, stdin: "", args: [path] };
  });
  return [{ where: "stdin", stdin: source, args: [] }, ...viaFile];
}

/**
 * Normalizes captured output to LF line endings. Accepts a raw string or
 * an array of lines (each line, empty ones included, ends with `\n`), so
 * callers can pass either the raw stdout or a JSON `output` array uniformly.
 */
export function normalizeLineEndings(output: unknown): string {
  if (Array.isArray(output))
    return output.length > 0 ? `${output.join("\n")}\n` : "";
  return String(output).replace(/\r\n/g, "\n");
}
