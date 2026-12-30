/** The names of the engine's `--compat-*` options, without the prefix: the
 *  JavaScript forms GocciaScript leaves out unless its host switches them on. */
export const COMPAT_NAMES = [
  "annex-b",
  "arguments-object",
  "asi",
  "for-in-loop",
  "function",
  "label",
  "loose-equality",
  "non-strict-mode",
  "traditional-for-loop",
  "var",
  "while-loops",
] as const;
export type CompatName = (typeof COMPAT_NAMES)[number];

/** A function a program gives a script. It gets copies of the script's
 *  arguments, and the script gets a copy of what it returns, or an error with
 *  the name and message of the one it throws. When it returns a promise, so it
 *  does in the script. */
// biome-ignore lint/suspicious/noExplicitAny: a program types its own parameters
export type HostFunction = (...args: any[]) => unknown;

/** What a host lets a script do. Every entry point takes these. */
export type Limits = {
  /** The most time a script may run, in milliseconds: at most 2,147,481,647.
   *  Default 5000. */
  timeoutMs?: number;
  /** The engine's heap limit in bytes. Default 64 MiB. */
  maxMemory?: number;
  /** The most bytes kept of standard output, and of standard error. The rest
   *  is dropped, and the result says so. Default 1 MiB. */
  maxOutput?: number;
  /** The most bytes the script's files may hold together. Default 64 MiB. */
  maxFileBytes?: number;
  /** The most files and directories a script may have. Default 20,000. */
  maxFiles?: number;
  /** Where `fetch` may go, in the engine's `--allow-net` form:
   *  `api.example.com`, `api.example.com:8443`, `*.example.com`, an IP address
   *  or a CIDR range, each optionally after the methods it allows
   *  (`GET+HEAD api.example.com`). A private address must be listed as an
   *  address or range. Without it a script has no network. */
  allowNet?: readonly string[];
  /** Functions of your own the script gets as globals, by name. */
  functions?: Readonly<Record<string, HostFunction>>;
  /** Functions of your own the script can import, by module and name:
   *  `{ "app:files": { list } }` for `import { list } from "app:files"`. */
  modules?: Readonly<Record<string, Readonly<Record<string, HostFunction>>>>;
  /** JavaScript forms to switch on, by the engine's `--compat-*` names. */
  compat?: readonly CompatName[];
  /** Gives the script `setTimeout`, `setInterval` and their `clear` functions
   *  on a virtual clock: a wait takes no real time, and `Date` moves on as if
   *  it had. Not for a script that waits for a server. Default off. */
  virtualTimers?: boolean;
};

export type RunOptions = Limits & {
  /** The files the script starts with, by path. A relative path starts at
   *  `cwd`, and a path that ends in `/` is an empty directory. When two name
   *  the same file, the later one counts. The script
   *  changes its own copy; `RunResult.files` has the changes. */
  files?: Readonly<Record<string, string | Uint8Array>>;
  /** Where the script's relative file paths start. Default `/`. */
  cwd?: string;
  /** What the script reads from `/dev/stdin`. */
  stdin?: string | Uint8Array;
  /** `false` leaves `RunResult.value` out. Reading a script's value can take
   *  time and run its getters, and a value that cannot be read, as a getter
   *  threw or as it is larger than `maxMemory`, fails the run. Default
   *  `true`. */
  value?: boolean;
  /** Stops the run. The promise still resolves, with `aborted` set. */
  signal?: AbortSignal;
};

export type RunSourceOptions = RunOptions & {
  /** The path the source runs at: error messages name it, and its relative
   *  imports start there. A relative path starts at `cwd`. Default
   *  `script.ts`. */
  path?: string;
};

/** What a run left behind. A script that fails, or is stopped, still has a
 *  result. `run` rejects with a `TypeError` for an option that is wrong, and
 *  when the engine cannot start. */
export type RunResult = {
  /** 0 when the script finished, another number when it failed. */
  exitCode: number;
  stdout: string;
  stderr: string;
  /** Whether `stdout` or `stderr` went past `maxOutput`. */
  truncated: boolean;
  /** Whether `signal` stopped the run. */
  aborted: boolean;
  /** A copy of the script's last value: 42 for `6 * 7`. For a promise it is
   *  what the promise was fulfilled with. What cannot be copied, such as a
   *  function, is `undefined`, and so is the value of a script that failed or
   *  ran with `value: false`. */
  value: unknown;
  /** The files the script wrote, by absolute path, in the form
   *  `RunOptions.files` takes: a path that ends in `/` is a new
   *  directory. A script that failed or ran out of time keeps its files too. */
  files: Record<string, Uint8Array>;
  /** The files and directories the script removed, by absolute path. To apply
   *  a result, remove these first. */
  deleted: string[];
};
