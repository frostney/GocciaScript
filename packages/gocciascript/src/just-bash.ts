/**
 * `gocciascript/just-bash`: the `goccia` command for a just-bash shell.
 */

import type { Command, IFileSystem } from "just-bash";
import { type Limits, runFile } from "./main.package";
import { toRequest } from "./run-request";

export { guidance } from "./main.package";

const USAGE = `Usage: goccia <file>
       goccia -e <code>
       goccia < script.ts

Runs a JavaScript or TypeScript module. It takes no other arguments: the
script reads its input from files or, with a file or -e, from /dev/stdin.
`;

/** Where the script is when it is not a file: beside the caller's files, so
 *  its relative imports are the caller's. */
const EVAL_NAME = ".goccia-eval.ts";
/** What a shell's file system has that is not the caller's. */
const SYSTEM = /^\/(?:bin|usr|dev|proc)(?:\/|$)/;

const usageError = (message: string) => ({
  stdout: "",
  stderr: `goccia: ${message}\n${USAGE}`,
  exitCode: 2,
});

async function readFiles(fs: IFileSystem): Promise<Record<string, Uint8Array>> {
  const read = async (path: string): Promise<[string, Uint8Array][]> => {
    if (path === "/" || SYSTEM.test(path)) return [];
    // A link whose target is gone, or a file another command just removed.
    const stat = await fs.stat(path).catch(() => null);
    if (stat?.isDirectory) return [[`${path}/`, new Uint8Array(0)]];
    return stat?.isFile ? [[path, await fs.readFileBuffer(path)]] : [];
  };
  return Object.fromEntries(
    (await Promise.all(fs.getAllPaths().map(read))).flat(),
  );
}

/** The `goccia` command, for `customCommands` of a just-bash shell. A script
 *  sees the shell's files and changes them, whether it succeeds or not; it
 *  reaches the network only where `allowNet` says. */
export function goccia(limits: Limits = {}): Command {
  toRequest("/", limits); // a wrong option fails here, not in the first run
  // The object just-bash's defineCommand makes. Without that import, this file
  // loads where just-bash is not installed.
  return {
    name: "goccia",
    // The restricted boundary for extensions keeps a command from the worker
    // threads and timers a run needs.
    trusted: true,
    async execute(args, ctx) {
      if (args[0] === "--help")
        return { stdout: USAGE, stderr: "", exitCode: 0 };
      // A ByteString is a string with one character for each byte.
      const piped = Uint8Array.from(ctx.stdin as unknown as string, (char) =>
        char.charCodeAt(0),
      );
      let entry = ctx.fs.resolvePath(ctx.cwd, EVAL_NAME);
      const evalPath = entry;
      let source: string | Uint8Array | null = null;
      let stdin: Uint8Array | undefined = piped;
      if (args[0] === "-e") {
        if (args.length !== 2)
          return usageError(
            args.length === 1 ? "-e needs code" : "-e takes one argument",
          );
        source = args[1];
      } else if (args.length === 0 || (args.length === 1 && args[0] === "-")) {
        if (piped.length === 0) return usageError("no script");
        source = piped;
        stdin = undefined;
      } else {
        if (args[0].startsWith("-"))
          return usageError(`unknown option ${args[0]}`);
        if (args.length > 1)
          return usageError(`a script takes no arguments: ${args[1]}`);
        entry = ctx.fs.resolvePath(ctx.cwd, args[0]);
        const stat = await ctx.fs.stat(entry).catch(() => null);
        if (!stat?.isFile)
          return {
            stdout: "",
            stderr: `goccia: ${args[0]}: ${stat ? "Is a directory" : "No such file or directory"}\n`,
            exitCode: 1,
          };
      }
      const files: Record<string, string | Uint8Array> = await readFiles(
        ctx.fs,
      );
      if (source !== null) files[evalPath] = source;
      const result = await runFile(entry, {
        ...limits,
        files,
        cwd: ctx.fs.resolvePath(ctx.cwd, "."),
        stdin,
        value: false,
        signal: ctx.signal,
      });
      // just-bash refuses a stopped command its file system.
      if (!result.aborted) await applyChanges(ctx.fs, result);
      return {
        stdout: result.stdout,
        stderr: result.stderr,
        exitCode: result.aborted ? 130 : result.exitCode,
      };
    },
  };
}

async function applyChanges(
  fs: IFileSystem,
  { files, deleted }: { files: Record<string, Uint8Array>; deleted: string[] },
): Promise<void> {
  for (const path of deleted)
    if (!SYSTEM.test(path)) await fs.rm(path, { recursive: true, force: true });
  for (const [path, contents] of Object.entries(files)) {
    if (SYSTEM.test(path)) continue;
    if (path.endsWith("/")) {
      await fs.mkdir(path.slice(0, -1), { recursive: true });
      continue;
    }
    await fs.mkdir(path.slice(0, path.lastIndexOf("/")) || "/", {
      recursive: true,
    });
    await fs.writeFile(path, contents);
  }
}
