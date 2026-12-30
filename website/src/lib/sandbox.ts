import type { CodeSample, OutputLine } from "@/lib/home";
import { LLM_CALL_TOKENS } from "@/lib/tool-call-comparison";
import type { SandboxRunRequest } from "@/lib/wasm-worker-protocol";

// The words, the code and the output of the Sandbox page, shared by the page
// and its Markdown alternate. Release 0.21.0 printed every output here, in a
// directory /work. `sandbox-samples.test.ts` runs the scripts again on the
// WebAssembly module of the current source.

export const SANDBOX_TITLE = "Run code you don’t trust";
export const SANDBOX_INTRO =
  "A model or a customer wrote the script. `GocciaRunner` runs it on copies of the files you name, stops it at the limits you set and shows you what it changed.";

export const SANDBOX_DESCRIPTION =
  "Run code that a model or a customer wrote, on copies of the files you name and with limits on files, network, time and memory.";

/** What one run printed, and the code it exited with. */
export type RunOutput = { stdout: string; stderr: string; exitCode: number };

export type SandboxFile = {
  name: string;
  language: "ts" | "json" | "text";
  text: string;
};

/** A value of the limit, with what the script prints under it. */
export type RunOption = {
  label: string;
  /** What follows the script's name on the command line. */
  args: readonly string[];
  output: RunOutput;
};

/** A script with its files, the first of which is run. */
export type RunSample = {
  id: string;
  files: readonly SandboxFile[];
  options: readonly [RunOption, ...RunOption[]];
  /** What the options are, when there are several. */
  choice?: string;
};

export type Limit = RunSample & {
  label: string;
  flags: readonly string[];
  text: string;
};

const printed = (stdout: string): RunOutput => ({
  stdout,
  stderr: "",
  exitCode: 0,
});
const failed = (stderr: string): RunOutput => ({
  stdout: "",
  stderr,
  exitCode: 1,
});

const BATCH: SandboxFile = {
  name: "batch.json",
  language: "json",
  text: `{
  "batch": [
    { "id": "t-101", "amount": 120 },
    { "id": "t-102", "amount": 95 },
    { "id": "t-103", "amount": 910 },
    { "id": "t-104", "amount": 140 }
  ]
}
`,
};

export const TASK: RunSample = {
  id: "task",
  files: [
    {
      name: "task.ts",
      language: "ts",
      text: `import fs from "fs";
import { batch } from "./batch.json";

const sum = batch.reduce((s: number, t) => s + t.amount, 0);
const limit = (2 * sum) / batch.length;
const odd = batch.filter((t) => t.amount > limit);

const report = odd.map((t) => t.id).join("\\n");
fs.writeFileSync("/report.txt", report);
console.log(\`\${batch.length} checked, \${odd.length} unusual\`);
`,
    },
    BATCH,
  ],
  options: [
    {
      label: "One file",
      args: ["--copy", "batch.json", "--diff=unified"],
      output: printed(`4 checked, 1 unusual
--- /report.txt
+++ /report.txt
@@ sandbox file changed @@
+t-103
`),
    },
  ],
};

export const LIMITS_TITLE = "You decide what it can reach";
export const LIMITS_TEXT =
  "Choose a limit and change it, or edit the script and run it right here.";
export const LIMITS_ALWAYS =
  "No option lets a script in the sandbox start a program or load a native library.";
export const LIMITS_MORE =
  "The docs have [every rule and option](/docs/permissions#sandbox-mode).";

export const LIMITS: readonly Limit[] = [
  {
    id: "files",
    label: "Files",
    flags: ["--copy"],
    text: "The script sees copies of the files you name, and none of your other files.",
    choice: "Files to copy in",
    files: [
      {
        name: "files.ts",
        language: "ts",
        text: `import fs from "fs";

console.log(fs.readdirSync("/"));
console.log(fs.existsSync("/etc/passwd"));
`,
      },
      BATCH,
    ],
    options: [
      {
        label: "batch.json",
        args: ["--copy", "batch.json"],
        output: printed("[ 'batch.json', 'files.ts' ]\nfalse\n"),
      },
      {
        label: "None",
        args: ["--sandbox"],
        output: printed("[ 'files.ts' ]\nfalse\n"),
      },
    ],
  },
  {
    id: "changes",
    label: "Changes",
    flags: ["--diff"],
    text: "The script's files, including your copies, stay in memory. They can take up 16 MiB unless you raise that with `--max-fs-bytes`. You see what it changed as a diff. If you copy a file with `--copy-rw`, it's written back after a run that succeeds.",
    files: [
      {
        name: "edit.ts",
        language: "ts",
        text: `import fs from "fs";

const note = fs.readFileSync("/note.txt", "utf8");
fs.writeFileSync("/note.txt", note.toUpperCase());
`,
      },
      { name: "note.txt", language: "text", text: "order ready" },
    ],
    options: [
      {
        label: "Diff",
        args: ["--copy", "note.txt", "--diff=unified"],
        output: printed(`--- /note.txt
+++ /note.txt
@@ sandbox file changed @@
-order ready
+ORDER READY
`),
      },
    ],
  },
  {
    id: "network",
    label: "Network",
    flags: ["--allow-net"],
    text: "A script can't reach any host by default. You can name the hosts it may reach, or open every public host with `--allow-net` on its own.",
    choice: "Hosts it may reach",
    files: [
      {
        name: "net.ts",
        language: "ts",
        text: `const reach = (host: string) =>
  fetch(\`https://\${host}/\`).then((res) => res.status, String);

console.log(await reach("icanhazdadjoke.com"));
console.log(await reach("example.com"));
`,
      },
    ],
    options: [
      {
        label: "icanhazdadjoke.com",
        args: ["--sandbox", "--allow-net=icanhazdadjoke.com"],
        output: printed("200\nPermissionDenied: net: example.com\n"),
      },
      {
        label: "None",
        args: ["--sandbox"],
        output: printed(
          "PermissionDenied: net: icanhazdadjoke.com\nPermissionDenied: net: example.com\n",
        ),
      },
    ],
  },
  {
    id: "time",
    label: "Time",
    flags: ["--timeout"],
    text: "A script runs until it ends, unless you set a time limit. If it's still running by then, it's stopped.",
    choice: "Time limit",
    files: [
      {
        name: "count.ts",
        language: "ts",
        text: "for (const n of Array(4_000_000_000).keys()) {}\n",
      },
    ],
    options: [
      {
        label: "500 ms",
        args: ["--sandbox", "--timeout=500ms"],
        output: failed("file timed out after 500ms\n"),
      },
      {
        label: "2 s",
        args: ["--sandbox", "--timeout=2s"],
        output: failed("file timed out after 2000ms\n"),
      },
    ],
  },
  {
    id: "memory",
    label: "Memory",
    flags: ["--max-memory"],
    text: "This limits the memory for the script's data. By default that's half of the available memory and 8 GB at most, or 700 MB for a 32-bit build like the one on this page.",
    choice: "Memory limit",
    files: [
      {
        name: "orders.ts",
        language: "ts",
        text: `const orders = Array.from({ length: 200_000 }, (_, id) => ({ id }));
console.log(\`\${orders.length} orders in memory\`);
`,
      },
    ],
    options: [
      {
        label: "16 MiB",
        args: ["--sandbox", "--max-memory=16MiB"],
        output: failed(
          "memory limit exceeded: Allocation failed: GC heap size exceeds the configured memory limit\n",
        ),
      },
      {
        label: "64 MiB",
        args: ["--sandbox", "--max-memory=64MiB"],
        output: printed("200000 orders in memory\n"),
      },
    ],
  },
];

export const commandLine = ({ files }: RunSample, { args }: RunOption) =>
  ["GocciaRunner", files[0].name, ...args].join(" ");

/** What the page asks the engine for: the first file run with the option, and
 *  each file with the text the page has for it now. */
export const sandboxRequest = (
  { files }: Pick<RunSample, "files">,
  { args }: Pick<RunOption, "args">,
  textOf = (file: SandboxFile) => file.text,
): SandboxRunRequest => ({
  kind: "sandbox",
  args: [files[0].name, ...args],
  files: Object.fromEntries(files.map((file) => [file.name, textOf(file)])),
  allowNet: args.flatMap((arg) =>
    arg.startsWith(ALLOW_NET) ? arg.slice(ALLOW_NET.length).split(",") : [],
  ),
});
const ALLOW_NET = "--allow-net=";

/** The lines a run printed, coloured by what they say: standard error of a
 *  failed run, and the lines of a diff. */
export function outputLines({
  stdout,
  stderr,
  exitCode,
}: RunOutput): OutputLine[] {
  const lines = (text: string) =>
    text.trimEnd() === "" ? [] : text.trimEnd().split("\n");
  return [
    ...lines(stdout).map((text): OutputLine => {
      if (/^(---|\+\+\+|@@) /.test(text)) return { text, tone: "dimmed" };
      if (text.startsWith("+")) return { text, tone: "passed" };
      return { text };
    }),
    ...lines(stderr).map(
      (text): OutputLine => ({
        text,
        tone: exitCode === 0 ? "dimmed" : "failed",
      }),
    ),
  ];
}

export const HOSTS_TITLE = "Call it from your program";
export const HOSTS_TEXT =
  "Start one `GocciaRunner` for each script and check its exit code. `0` means everything went well. `1` means the script failed, hit a limit or couldn't have its changes written back. `2` means nothing ran, and `70` means the engine itself failed. You'll find the reason on standard error. `GocciaRunner` is an example of what your own program can do when it embeds the engine, and the [sandbox guide](/docs/sandbox) has the details.";

const HOST_OUTPUT: readonly OutputLine[] = outputLines(TASK.options[0].output);

export const PROGRAMS: readonly CodeSample[] = [
  {
    id: "node",
    label: "Node.js",
    language: "ts",
    code: `import { execFile } from "node:child_process";
import { writeFile } from "node:fs/promises";
import { promisify } from "node:util";

await writeFile("task.ts", script);
const { stdout } = await promisify(execFile)("GocciaRunner", [
  "task.ts",
  "--copy=batch.json",
  "--timeout=2s",
  "--max-memory=64MiB",
  "--diff=unified",
]);
console.log(stdout);`,
    output: HOST_OUTPUT,
  },
  {
    id: "python",
    label: "Python",
    language: "python",
    code: `import pathlib, subprocess

pathlib.Path("task.ts").write_text(script)
run = subprocess.run(
    ["GocciaRunner", "task.ts",
     "--copy=batch.json",
     "--timeout=2s",
     "--max-memory=64MiB",
     "--diff=unified"],
    capture_output=True, text=True, check=True)
print(run.stdout)`,
    output: HOST_OUTPUT,
  },
  {
    id: "native",
    label: "Pascal",
    language: "pascal",
    code: `Host := TGocciaSandboxHost.Create(
  DEFAULT_SANDBOX_BYTE_QUOTA, DEFAULT_SANDBOX_NODE_QUOTA);
Host.TimeoutMilliseconds := 2000;
Host.Context.Fs.WriteAllText('/batch.json', Batch);
Host.Context.Fs.WriteAllText('/task.ts', Script);
Host.CaptureBaseline;

RunResult := Host.Run('/task.ts');
Write(RunResult.Output);
WriteLn(Host.Context.Fs.ReadAllText('/report.txt'));`,
    output: [{ text: "4 checked, 1 unusual" }, { text: "t-103" }],
  },
];

const sum = (tokens: readonly number[]) => tokens.reduce((a, b) => a + b, 0);
const count = (tokens: readonly number[]) =>
  sum(tokens).toLocaleString("en-US");
const { bash, goccia } = LLM_CALL_TOKENS;

export const ONE_CALL = {
  title: "One call instead of five",
  text: "To find the outliers in a batch with Bash and `jq`, an agent lists, reads, sums, averages and filters, and waits for each result. With GocciaScript it writes one script and gets one result. We wrote both versions by hand and counted the tokens with the tokenizer of `gpt-5`. The docs show [both runs and how they're counted](/docs/sandbox#one-script-instead-of-five-commands).",
  figures: [
    {
      value: String(goccia.in.length),
      text: `tool call, compared with ${bash.in.length} with Bash and \`jq\``,
    },
    {
      value: count(goccia.in),
      text: `tokens for the model to read, compared with ${count(bash.in)}`,
    },
    {
      value: count(goccia.out),
      text: `tokens for the model to write, compared with ${count(bash.out)}`,
    },
  ],
} as const;

export const ADD_TITLE = "What you still need to add";

export const ADD = [
  {
    title: "Isolation for the process",
    text: "Nobody outside the project has audited the sandbox yet. If strangers wrote the code, run it in a container, in a virtual machine or as a user with few rights. We've written down [what the sandbox promises](https://github.com/frostney/GocciaScript/blob/main/VISION.md#reference-host-a-sandbox-for-ai-agents).",
  },
  {
    title: "A limit on the whole process",
    text: "`--max-memory` counts the script's data and what it prints, not everything the process uses. If you need a hard limit, set one in the operating system or the container too. The docs list [every limit and its unit](/docs/permissions#limits-and-units).",
  },
  {
    title: "A fixed version",
    text: "GocciaScript is pre-1.0, and command-line options can change between releases. The Installation page shows [how to stay on one version](/installation). Read the changelog before you upgrade.",
  },
] as const;
