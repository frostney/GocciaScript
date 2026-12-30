/**
 * One sandboxed run as `GocciaRunner.wasm` takes it: from the public options
 * to its command line and the files its host offers, and from what it left
 * behind to the public result. The engine's sandbox mode does the isolating
 * (docs/build-system.md#gocciarunner-sandbox-mode); its JSON diff brings the
 * script's files back however the run ended. No Node or DOM imports.
 */

import { parseNetScope } from "../../../scripts/lib/fetch-device-net.mjs";
import { hostFunctionsOf } from "./host-functions";
import { COMPAT_NAMES, type RunOptions, type RunResult } from "./types";
import { createValueReader, fromBytes } from "./value-copy";
import type { WasiOutput } from "./wasi-shim";

const MIB = 1024 * 1024;
/** The directory the host offers the module, and what is in it. */
const HOST_DIRECTORY = "/host";
const FILES = "files";
const STDIN = "stdin";
const DIFF = "diff.json";

/** What the worker needs to run the module once. */
export type RunRequest = {
  args: string[];
  files: Record<string, Uint8Array>;
  hostDirectory: string;
  outputLimit: number;
  hostFileLimit: number;
  /** Where the script's requests may go: nowhere when empty. */
  allowNet: string[];
  /** The host device's answer to its first question. */
  hostNames: string;
  /** Whether the script gets functions of the program's. */
  hasFunctions: boolean;
};

/** What the worker answers. */
export type RunOutput = Pick<WasiOutput, "stdout" | "stderr"> & {
  truncated: boolean;
  exitCode: number | null;
  diff: Uint8Array | null;
  /** What the host adds to standard error, such as why the module trapped. */
  note: string | null;
  /** The script's value, in a copy's form. */
  value: Uint8Array | null;
  /** Why the script cannot have one of the functions: it did not run. */
  refusal: string | null;
};

const encoder = new TextEncoder();
const bytesOf = (value: string | Uint8Array) =>
  typeof value === "string" ? encoder.encode(value) : value;

/** `path` from `base`, absolute and without `.`, `..` or empty names. A final
 *  `/` stays. */
export function resolvePath(base: string, path: string): string {
  if (path.includes("\0")) throw new TypeError("a path contains a NUL byte");
  const names: string[] = [];
  for (const name of (path.startsWith("/") ? path : `${base}/${path}`).split(
    "/",
  )) {
    if (name === "..") names.pop();
    else if (name !== "" && name !== ".") names.push(name);
  }
  const resolved = `/${names.join("/")}`;
  return path.endsWith("/") && names.length > 0 ? `${resolved}/` : resolved;
}

function positive(name: string, value: number | undefined, fallback: number) {
  if (value === undefined) return fallback;
  if (!Number.isSafeInteger(value) || value <= 0)
    throw new TypeError(`${name} must be a positive whole number`);
  return value;
}

/** The host's `allowNet`, checked against the engine's scope grammar, its names
 *  in the ASCII form a URL has them in. */
export function checkedAllowNet(allowNet: readonly string[] = []): string[] {
  return allowNet.map((scope) => {
    try {
      const ascii = scope.replace(
        /[^\s*:/@?#%\\]*[^\0-\x7f][^\s*:/@?#%\\]*/g,
        (name) => new URL(`http://${name}`).hostname,
      );
      if (!ascii.includes(",") && parseNetScope(ascii)) return ascii;
    } catch {
      // not a string, or not a name
    }
    throw new TypeError(
      `allowNet: ${JSON.stringify(scope)} is not a host, address or range such as "api.example.com"`,
    );
  });
}

/** Refuses a map in which a directory's path has contents, or is a file's too. */
function checkFiles(files: Record<string, Uint8Array>): void {
  for (const [path, contents] of Object.entries(files)) {
    if (path.endsWith("/") && contents.length > 0)
      throw new TypeError(
        `files: ${JSON.stringify(path.slice(FILES.length))} is a directory and cannot have contents`,
      );
    for (
      let end = path.lastIndexOf("/");
      end > 0;
      end = path.lastIndexOf("/", end - 1)
    ) {
      const parent = path.slice(0, end);
      if (Object.hasOwn(files, parent))
        throw new TypeError(
          `files: ${JSON.stringify(parent.slice(FILES.length))} is both a file and a directory`,
        );
    }
  }
}

/** How long past its time limit a run may take to end by itself: the engine
 *  stops the script at the limit, and then writes out what it left. */
export const GRACE_MS = 2000;
/** The longest delay a JavaScript timer takes. */
const MAX_TIMER_MS = 2 ** 31 - 1;
/** The host's timer for a run holds its time limit and the grace. */
const MAX_TIMEOUT_MS = MAX_TIMER_MS - GRACE_MS;

/** The time limit of a run: 5 seconds when its host names none. */
export function timeoutOf(options: RunOptions): number {
  const timeoutMs = positive("timeoutMs", options.timeoutMs, 5000);
  if (timeoutMs > MAX_TIMEOUT_MS)
    throw new TypeError(`timeoutMs must be at most ${MAX_TIMEOUT_MS}`);
  return timeoutMs;
}

/** The request for a run of the file at `entry`. */
export function toRequest(entry: string, options: RunOptions): RunRequest {
  const cwd = resolvePath("/", `${options.cwd ?? "/"}/`);
  const files: Record<string, Uint8Array> = {
    [FILES + cwd]: new Uint8Array(0),
    [STDIN]: bytesOf(options.stdin ?? ""),
  };
  for (const [path, contents] of Object.entries(options.files ?? {}))
    files[FILES + resolvePath(cwd, path)] = bytesOf(contents);
  checkFiles(files);
  const compat = options.compat ?? [];
  for (const name of compat) {
    if (!COMPAT_NAMES.includes(name))
      throw new TypeError(
        `compat: ${JSON.stringify(name)} is not one of ${COMPAT_NAMES.join(", ")}`,
      );
  }
  const { virtualTimers = false } = options;
  if (typeof virtualTimers !== "boolean")
    throw new TypeError("virtualTimers must be true or false");
  const allowNet = checkedAllowNet(options.allowNet);
  const maxFileBytes = positive("maxFileBytes", options.maxFileBytes, 64 * MIB);
  const { functions, names } = hostFunctionsOf(options);
  return {
    hostDirectory: HOST_DIRECTORY,
    files,
    args: [
      "GocciaRunner",
      `--copy=${HOST_DIRECTORY}/${FILES}=/`,
      `--copy=${HOST_DIRECTORY}/${STDIN}=/dev/stdin`,
      `--entry=${resolvePath(cwd, entry)}`,
      `--cwd=${cwd === "/" ? cwd : cwd.slice(0, -1)}`,
      "--source-type=module",
      "--ignore-config-permissions",
      "--diff=json-contents",
      `--diff-file=${HOST_DIRECTORY}/${DIFF}`,
      `--timeout=${timeoutOf(options)}`,
      `--max-memory=${positive("maxMemory", options.maxMemory, 64 * MIB)}`,
      `--max-fs-bytes=${maxFileBytes}`,
      `--max-fs-nodes=${positive("maxFiles", options.maxFiles, 20_000)}`,
      ...compat.map((name) => `--compat-${name}`),
      ...(virtualTimers ? ["--virtual-timers"] : []),
      ...allowNet.map((scope) => `--allow-net=${scope}`),
    ],
    outputLimit: positive("maxOutput", options.maxOutput, MIB),
    // the diff holds the files in base64, beside their names
    hostFileLimit: maxFileBytes * 2 + 16 * MIB,
    allowNet,
    hostNames: `${options.value === false ? "" : "v"}${names}`,
    hasFunctions: functions.length > 0,
  };
}

/** What the worker answers, from what the module left behind. */
export function toOutput(
  result: WasiOutput & { exitCode: number | null; trap: Error | null },
  { value, refusal }: Pick<RunOutput, "value" | "refusal">,
): RunOutput {
  return {
    stdout: result.stdout,
    stderr: result.stderr,
    truncated: result.stdoutTruncated || result.stderrTruncated,
    exitCode: result.exitCode,
    diff: result.files[DIFF] ?? null,
    note: result.trap && `${result.trap.name}: ${result.trap.message}`,
    value,
    refusal,
  };
}

type Change = {
  kind: "create" | "modify" | "replace" | "mkdir" | "delete";
  path: string;
  contents?: string;
};

function decodeBase64(text: string): Uint8Array {
  const binary = atob(text);
  const bytes = new Uint8Array(binary.length);
  for (let i = 0; i < binary.length; i++) bytes[i] = binary.charCodeAt(i);
  return bytes;
}

function toValue(bytes: Uint8Array | null): unknown {
  try {
    return bytes ? createValueReader(fromBytes(bytes)).value() : undefined;
  } catch {
    // only a module that is no longer the engine sends anything else
    return undefined;
  }
}

/** The public result of a run. */
export function toResult(output: RunOutput, aborted: boolean): RunResult {
  const decoder = new TextDecoder();
  const files: Record<string, Uint8Array> = {};
  const deleted: string[] = [];
  let { exitCode, note } = output;
  try {
    const changes: Change[] = output.diff
      ? JSON.parse(decoder.decode(output.diff)).changes
      : [];
    for (const { kind, path, contents } of changes) {
      if (kind === "delete" || kind === "replace") deleted.push(path);
      if (contents !== undefined) files[path] = decodeBase64(contents);
      else if (kind === "mkdir" || kind === "replace")
        files[`${path}/`] = new Uint8Array(0);
    }
  } catch {
    // Cut off where the engine could not write the rest.
    exitCode ||= 1;
    note = "gocciascript: the script's files could not be read";
  }
  return {
    exitCode: exitCode ?? 1,
    stdout: decoder.decode(output.stdout),
    stderr: decoder.decode(output.stderr) + (note ? `${note}\n` : ""),
    truncated: output.truncated,
    aborted,
    value: aborted ? undefined : toValue(output.value),
    files,
    deleted,
  };
}
