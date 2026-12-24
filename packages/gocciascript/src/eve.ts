/**
 * `gocciascript/eve`: a sandbox for eve agents, a just-bash shell with the
 * `goccia` command over a directory of the host for each session.
 */

import { AsyncLocalStorage } from "node:async_hooks";
import { createHash, randomUUID } from "node:crypto";
import {
  mkdir,
  mkdtemp,
  readdir,
  rename,
  rm,
  stat,
  utimes,
} from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { gunzipSync, gzipSync } from "node:zlib";
import {
  defineSandboxProvider,
  SANDBOX_AGENT_ENV,
  type SandboxConnection,
  type SandboxProvider,
  SandboxSessionGoneError,
} from "eve/sandbox/provider";
import type { BashOptions, Command, IFileSystem } from "just-bash";
import { onlyTo } from "../../../scripts/lib/fetch-device-net.mjs";
import { perform } from "../../../scripts/lib/fetch-device-perform.mjs";
import { goccia } from "./just-bash.package";
import { once } from "./once";
import { checkedAllowNet } from "./run-request";
import type { Limits } from "./types";

export { guidance } from "./just-bash.package";

export type GocciaSandboxOptions = Limits & {
  /** Where the sessions' files are kept, from the project's root. Default: a
   *  directory in eve's own cache or, where that cannot be written, in the
   *  system's directory for temporary files, which a new instance of a
   *  serverless function starts without. */
  directory?: string;
};

const WORKSPACE = "/workspace";
const HOME = "/home/agent";
const DIRECTORIES = [WORKSPACE, HOME, "/tmp"];
/** How long the files of a keyed tool call outlast its last call: eve never
 *  ends those sessions. */
const TOOL_SESSION_MS = 24 * 60 * 60 * 1000;
const TOOL_SESSION_PREFIX = "tool-";
const CURL_TIMEOUT_MS = 30_000;
const CURL_MAX_BYTES = 10 * 1024 * 1024;

const encoder = new TextEncoder();
const isMissing = (error: unknown) =>
  (error as NodeJS.ErrnoException)?.code === "ENOENT";

/** just-bash, which eve leaves out of a deployment unless the agent names it. */
const justBash = () =>
  import("just-bash").catch((cause: unknown) => {
    throw new Error(
      'gocciascript/eve needs the package just-bash, and it is not here. Install it and, for a deployment, name it in agent.ts: defineAgent({ build: { externalDependencies: ["just-bash"] } })',
      { cause },
    );
  });

/** The files under `root`, as a shell has them. `maxFileBytes` is the limit
 *  that counts; just-bash's own would refuse to read a file of 10 MiB. */
async function openFiles(root: string): Promise<IFileSystem> {
  const { ReadWriteFs } = await justBash();
  return new ReadWriteFs({ root, maxFileReadSize: Number.MAX_SAFE_INTEGER });
}

/** eve's file tools check a path with it, and just-bash has none. */
const realpath: Command = {
  name: "realpath",
  trusted: true,
  async execute(args, ctx) {
    const end = args.includes("-z") ? "\0" : "\n";
    let stdout = "";
    let stderr = "";
    const names = args.indexOf("--");
    for (const path of names >= 0
      ? args.slice(names + 1)
      : args.filter((arg) => !arg.startsWith("-"))) {
      try {
        const real = await ctx.fs.realpath(ctx.fs.resolvePath(ctx.cwd, path));
        stdout += real + end;
      } catch {
        stderr += `realpath: ${path}: No such file or directory\n`;
      }
    }
    return { stdout, stderr, exitCode: stderr ? 1 : 0 };
  },
};

/** curl's requests, under the rules a script's `fetch` has. */
function networkFor(
  allowNet: string[],
): NonNullable<BashOptions["fetch"]> | undefined {
  if (allowNet.length === 0) return undefined;
  const net = [onlyTo(allowNet)];
  // While a command runs, just-bash blocks timers in its asynchronous context.
  const outside = AsyncLocalStorage.snapshot();
  return async (url, options = {}) => {
    const { method = "GET", body = "" } = options;
    const response = await outside(
      perform,
      {
        version: 1,
        method: method.toUpperCase(),
        url,
        headers: [...new Headers(options.headers)],
        redirect: options.followRedirects === false ? "manual" : "follow",
        timeoutMs: options.timeoutMs ?? CURL_TIMEOUT_MS,
        maxResponseBytes: CURL_MAX_BYTES,
        net,
        body: typeof body === "string" ? encoder.encode(body) : body,
      },
      { signal: options.signal },
    ).catch((error: unknown) => {
      const { deniedScope } = error as { deniedScope?: string };
      throw deniedScope
        ? new Error(`the sandbox's network rules refuse ${deniedScope}`)
        : error;
    });
    return {
      status: response.status,
      statusText: response.statusText,
      headers: Object.fromEntries(response.headers),
      body: response.body,
      url: response.url,
    };
  };
}

const parentOf = (path: string) => path.slice(0, path.lastIndexOf("/")) || "/";

async function writeFiles(
  fs: IFileSystem,
  files: readonly { path: string; content: Uint8Array }[],
): Promise<void> {
  for (const { path, content } of files) {
    await fs.mkdir(parentOf(path), { recursive: true });
    await fs.writeFile(path, content);
  }
}

async function connect(
  root: string,
  options: GocciaSandboxOptions,
): Promise<SandboxConnection> {
  const { Bash } = await justBash();
  const fs = await openFiles(root);
  const bash = new Bash({
    fs,
    cwd: WORKSPACE,
    env: { ...SANDBOX_AGENT_ENV, HOME },
    customCommands: [realpath, goccia(options)],
    fetch: networkFor(checkedAllowNet(options.allowNet)),
  });
  return {
    async spawn({ command, workingDirectory, env, signal, stdin }) {
      const killed = new AbortController();
      const stop = signal
        ? AbortSignal.any([signal, killed.signal])
        : killed.signal;
      const input = stdin
        ? new TransformStream<Uint8Array, Uint8Array>()
        : null;
      const exec = async () => {
        // through a second stream, as a pipe ends when `stop` aborts
        const piped = input
          ? await new Response(
              input.readable.pipeThrough(new TransformStream(), {
                signal: stop,
              }),
            ).arrayBuffer()
          : null;
        return await bash.exec(command, {
          cwd: workingDirectory,
          env: { ...env },
          signal: stop,
          ...(piped && {
            stdin: Buffer.from(piped).toString("latin1"),
            stdinKind: "bytes" as const,
          }),
        });
      };
      const run = exec().catch((error: unknown) => ({
        stdout: "",
        stderr: `${error instanceof Error ? error.message : error}\n`,
        exitCode: stop.aborted ? 130 : 1,
      }));
      const stream = (name: "stdout" | "stderr") =>
        new ReadableStream<Uint8Array>({
          async start(controller) {
            const text = (await run)[name];
            if (text) controller.enqueue(encoder.encode(text));
            controller.close();
          },
        });
      return {
        ...(input && { stdin: input.writable }),
        stdout: stream("stdout"),
        stderr: stream("stderr"),
        wait: async () => ({ exitCode: (await run).exitCode }),
        kill: async () => killed.abort(),
      };
    },
    async readFile({ path }) {
      return (await fs.exists(path)) ? await fs.readFileBuffer(path) : null;
    },
    writeFiles: ({ files }) => writeFiles(fs, files),
    removePath: ({ path, force, recursive }) =>
      fs.rm(path, { force, recursive }),
    async stop() {},
  };
}

/** A new sandbox's directories, under `root`. */
async function createDirectories(root: string): Promise<void> {
  for (const path of DIRECTORIES)
    await mkdir(join(root, path), { recursive: true });
}

/** A sandbox's files as text for the deployment: eve ships what `prepare()`
 *  returns, and no directory it filled. */
async function pack(root: string): Promise<string> {
  const fs = await openFiles(root);
  const files: Record<string, string> = {};
  for (const path of fs.getAllPaths()) {
    if ((await fs.stat(path)).isFile)
      files[path] = Buffer.from(await fs.readFileBuffer(path)).toString(
        "base64",
      );
  }
  return gzipSync(JSON.stringify(files)).toString("base64");
}

async function unpack(packed: string, root: string): Promise<void> {
  const files: Record<string, string> = JSON.parse(
    gunzipSync(Buffer.from(packed, "base64")).toString("utf8"),
  );
  await writeFiles(
    await openFiles(root),
    Object.entries(files).map(([path, content]) => ({
      path,
      content: Buffer.from(content, "base64"),
    })),
  );
}

/** mkdtemp's directory is this user's alone, unlike one with a name others can
 *  guess. */
const temporaryDirectory = once(() => mkdtemp(join(tmpdir(), "gocciascript-")));

type HostContext = {
  storagePath: string;
  resolveProjectPath(path: string): string;
};

/** The directory that holds the sessions' own. */
async function sessionsDirectory(
  ctx: HostContext,
  directory: string | undefined,
): Promise<string> {
  if (directory !== undefined) {
    const path = ctx.resolveProjectPath(directory);
    await mkdir(path, { recursive: true });
    return path;
  }
  const path = join(ctx.storagePath, "goccia");
  try {
    await mkdir(path, { recursive: true });
    return path;
  } catch {
    // A deployed function's files are read-only.
    return await temporaryDirectory();
  }
}

/** Remove the keyed tool calls' sandboxes nobody used for a day. */
async function removeOldToolSessions(sessions: string): Promise<void> {
  for (const name of await readdir(sessions)) {
    if (!name.startsWith(TOOL_SESSION_PREFIX)) continue;
    const path = join(sessions, name);
    const used = await stat(path).catch(() => null);
    if (used && Date.now() - used.mtimeMs > TOOL_SESSION_MS)
      await rm(path, { recursive: true, force: true });
  }
}

/** The sandbox of a session, by its id: `kind` keeps the two sorts apart. */
const nameOf = (ctx: { session: { id: string }; kind: string }) =>
  (ctx.kind === "tool-session" ? TOOL_SESSION_PREFIX : "") +
  createHash("sha256").update(ctx.session.id).digest("hex").slice(0, 32);

export const GocciaSandbox: SandboxProvider<
  GocciaSandboxOptions,
  undefined,
  // biome-ignore lint/suspicious/noExplicitAny: eve infers its session type here
  any
> = defineSandboxProvider({
  name: "goccia",
  environment(options: GocciaSandboxOptions) {
    // A wrong option fails when the agent loads, not when a script first runs.
    goccia(options);
    return {
      toolSessions: true as const,
      async prepare(ctx) {
        if (ctx.isEmpty) return { files: null };
        const root = await mkdtemp(join(tmpdir(), "gocciascript-template-"));
        try {
          await createDirectories(root);
          await ctx.populate(await connect(root, options));
          return { files: await pack(root) };
        } finally {
          await rm(root, { recursive: true, force: true });
        }
      },
      async start(ctx, _open: undefined, template: { files: string | null }) {
        const sessions = await sessionsDirectory(ctx, options.directory);
        const name = nameOf(ctx);
        const root = join(sessions, name);
        if (ctx.kind === "tool-session") await removeOldToolSessions(sessions);
        const now = new Date();
        try {
          await utimes(root, now, now);
        } catch (error) {
          if (!isMissing(error)) throw error;
          // Filled under another name and then renamed, so that a session has
          // its whole sandbox or none, whoever else starts it now.
          const filling = `${root}.${randomUUID()}`;
          await createDirectories(filling);
          if (template.files !== null) await unpack(template.files, filling);
          await rename(filling, root).catch(async (failure) => {
            await rm(filling, { recursive: true, force: true });
            if (!(await stat(root).catch(() => null))) throw failure;
          });
        }
        return { connection: await connect(root, options), state: { name } };
      },
      async resume(ctx, _template, state) {
        const sessions = await sessionsDirectory(ctx, options.directory);
        const root = join(sessions, state.name);
        if (!(await stat(root).catch(() => null)))
          throw new SandboxSessionGoneError(
            `The sandbox "${state.name}" is gone.`,
          );
        return await connect(root, options);
      },
      async onSessionEnd(ctx) {
        const sessions = await sessionsDirectory(ctx, options.directory);
        await rm(join(sessions, nameOf(ctx)), { recursive: true, force: true });
      },
    };
  },
});
