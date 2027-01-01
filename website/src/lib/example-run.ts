/**
 * Runs an example of the Examples page in the visitor's browser: its commands
 * one after another, each on the files the one before has left. A program that
 * waits for others, such as a server, runs again from its start with every new
 * event, on all events so far (`Replay`); `example-connections.ts` makes
 * requests and WebSockets of them. The browser loads this for a visitor who
 * presses Run. No DOM here, so that the tests run it on a real module.
 */

import type { ShownExample } from "@/lib/example-folders";
import type { OutputLine } from "@/lib/home";
import type { PageRunResult } from "@/lib/sandbox-engine";
import type { SandboxRunRequest } from "@/lib/wasm-worker-protocol";
import { linesOf, words } from "../../../scripts/lib/example-commands";

/** The text of each file, by its path in the example's folder. */
export type Files = Record<string, string>;

/** What one command printed, and what it told the page. */
export type Printed = {
  lines: OutputLine[];
  exitCode: number;
  messages: unknown[];
};

/** Runs a request; null when the visitor went on to something else. */
export type Execute = (
  request: SandboxRunRequest,
) => Promise<PageRunResult | null>;

/** The file with the events a program has had so far. */
const EVENTS_FILE = "events.json";
/** Starts a line that is for the page and not for the visitor. */
const MESSAGE = "@page ";
const ALLOW_NET = "--allow-net=";
/** What a replayed program may print: it says again all it has said since it
 *  started, in Base64. */
const REPLAY_OUTPUT_LIMIT = 1024 * 1024;

/** The request for a command as a visitor types it in the example's folder. */
export function requestOf(command: string, files: Files): SandboxRunRequest {
  const [program, ...args] = words(command);
  if (program !== "GocciaRunner" && program !== "GocciaTestRunner")
    throw new Error(
      "this page can run only `GocciaRunner`, `GocciaTestRunner` and `cat`",
    );
  if (args.includes("--allow-net"))
    throw new Error(
      "here, `--allow-net` needs the names of the hosts, such as `--allow-net=esm.sh`",
    );
  return {
    kind: "sandbox",
    program,
    args,
    files,
    allowNet: args
      .filter((arg) => arg.startsWith(ALLOW_NET))
      .flatMap((arg) => arg.slice(ALLOW_NET.length).split(",")),
    hasFreeDownloads: true,
  };
}

/** What `cat` prints of the files. */
function cat(names: string[], files: Files): PageRunResult {
  const textOf = (name: string) => files[name.replace(/^\.\//, "")];
  const missing = names.filter((name) => textOf(name) === undefined);
  return {
    stdout: names.map((name) => textOf(name) ?? "").join(""),
    stderr: missing.map((name) => `cat: ${name}: No such file\n`).join(""),
    exitCode: missing.length > 0 ? 1 : 0,
    files,
  };
}

/** What a line tells the page; undefined for one that is for the visitor. */
function saidIn(line: string): unknown {
  if (!line.startsWith(MESSAGE)) return undefined;
  try {
    return JSON.parse(line.slice(MESSAGE.length));
  } catch {
    return undefined;
  }
}

function printedOf(result: PageRunResult): Printed {
  const { stdout, stderr, exitCode, isStopped } = result;
  const lines = linesOf(stdout).map((text) => ({ text, said: saidIn(text) }));
  // One that the page ended can stop in the middle of what it tells the page.
  const last = lines.at(-1);
  if (isStopped && last?.text.startsWith(MESSAGE) && last.said === undefined)
    lines.pop();
  // What `--copy-rw` wrote back is a line on standard error.
  const errors = linesOf(stderr).filter(
    (line) => line !== "" && !line.startsWith("write-back: "),
  );
  return {
    lines: [
      ...lines
        .filter(({ said }) => said === undefined)
        .map(({ text }) => ({ text })),
      ...errors.map((text) => ({ text, tone: "failed" as const })),
    ],
    exitCode,
    messages: lines
      .map(({ said }) => said)
      .filter((said) => said !== undefined),
  };
}

/** A program that waits for others, run again on all their events so far each
 *  time there is a new one. It is given `--deterministic`, so that it says the
 *  same again up to there. Events that come while it runs go in together. */
export class Replay {
  private readonly events: object[] = [];
  private isRunning = false;

  constructor(
    private readonly run: (events: object[]) => Promise<Printed | null>,
    /** Called after each run, with what it printed from its start and how many
     *  events it had. */
    private readonly onPrinted: (printed: Printed, seen: number) => void,
    private readonly onFailed: (error: unknown) => void,
  ) {}

  async send(...events: object[]): Promise<void> {
    this.events.push(...events);
    if (this.isRunning) return;
    this.isRunning = true;
    try {
      let seen: number;
      do {
        seen = this.events.length;
        const printed = await this.run(this.events.slice());
        if (!printed) return;
        this.onPrinted(printed, seen);
      } while (seen < this.events.length);
    } catch (error) {
      this.onFailed(error);
    } finally {
      this.isRunning = false;
    }
  }
}

/** Runs the first command, whose program waits for events, on `events`. */
export async function replayOnce(
  { runs }: Pick<ShownExample, "runs">,
  files: Files,
  events: object[],
  execute: Execute,
): Promise<Printed | null> {
  const request = requestOf(runs[0].command, {
    ...files,
    [EVENTS_FILE]: JSON.stringify(events),
  });
  request.args.push("--deterministic");
  request.outputLimit = REPLAY_OUTPUT_LIMIT;
  const result = await execute(request);
  return result && printedOf(result);
}

/** Runs the commands in order, and returns the files they leave. It stops
 *  after one that the page had to end, or that fails where the recorded one did
 *  not; null when the visitor
 *  went on to something else. */
export async function runCommands(
  { runs }: Pick<ShownExample, "runs">,
  files: Files,
  execute: Execute,
  onPrinted: (index: number, printed: Printed) => void,
): Promise<Files | null> {
  let current = files;
  for (const [index, { command, exitCode = 0 }] of runs.entries()) {
    const [program, ...names] = words(command);
    const result =
      program === "cat"
        ? cat(names, current)
        : await execute(requestOf(command, current));
    if (!result) return null;
    const printed = printedOf(result);
    onPrinted(index, printed);
    current = result.files ?? current;
    if (result.isStopped) break;
    if (printed.exitCode !== 0 && printed.exitCode !== exitCode) break;
  }
  return current;
}
