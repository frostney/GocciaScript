import { formatDownload } from "@/lib/format-memory";
import {
  GITHUB_RELEASES_URL,
  GITHUB_REPO_URL,
  type ReleaseInfo,
  versionOfTag,
} from "@/lib/github";
import type { CodeSample, OutputLine } from "@/lib/home";
import { wasmDownload } from "@/lib/install-commands";
import {
  BATCH,
  failed,
  printed,
  type RunOption,
  type RunSample,
  type SandboxFile,
} from "@/lib/run-sample";
import type { VendorWasmModules } from "@/lib/vendor-manifest";
import type { RunOptions } from "../../../packages/gocciascript/src/types";

// The words, the code and the output of the WebAssembly page, shared by the
// page and its Markdown alternate. Each output is what the version named beside
// it printed. Tests run the code again on the module of the current source:
// `webassembly-samples.test.ts` the scripts that the page can run, and the npm
// package's `tests/node/page.test.mjs` the just-bash and Node.js code, and the
// session in just-bash. The rest is checked by hand: the versions named, the
// session in an eve agent, the browser code, `npx`, Wasmtime, Wasmer and the
// AI SDK.

export const WASM_TITLE = {
  before: "JavaScript in a sandbox, in one",
  file: ".wasm",
  after: "file",
} as const;
export const WASM_INTRO =
  "Give your agent its own JavaScript, or run scripts in a browser, in Node or in a WebAssembly runtime. A script reaches only the files its host shares.";
export const WASM_DESCRIPTION =
  "GocciaScript as one WebAssembly file: a JavaScript sandbox for browsers, Node.js, Bun, WebAssembly runtimes, and agents with eve or just-bash.";

export const npmVersionText = (version: string) =>
  `Version ${version}.${/^0\./.test(version) ? " It is pre-1.0 and can still change, so pin a version." : ""}`;

/** The release's archive with the module, or all releases. */
export function moduleDownload(release: ReleaseInfo | null) {
  if (!release)
    return { href: GITHUB_RELEASES_URL, label: "Download the module" };
  return {
    href: wasmDownload(release.tagName).url,
    label: `Download the module, ${versionOfTag(release.tagName)}`,
  };
}

/** The options of the package that a script on the page runs with. */
export type PackageOption = RunOption & {
  options: Pick<RunOptions, "allowNet" | "compat" | "maxMemory" | "timeoutMs">;
};

const OUTLIERS: SandboxFile = {
  name: "outliers.ts",
  language: "ts",
  text: `import { batch } from "./batch.json";

const sum = batch.reduce((s: number, t) => s + t.amount, 0);
const odd = batch.filter((t) => t.amount > 2 * (sum / batch.length));

console.log(odd.map((t) => \`\${t.id}: \${t.amount}\`).join("\\n"));
`,
};
const OUTLIER: readonly OutputLine[] = [{ text: "t-103: 910" }];

export const FIRST_RUN: RunSample<PackageOption> = {
  id: "outliers",
  files: [OUTLIERS, BATCH],
  options: [
    {
      label: "500 ms",
      options: { timeoutMs: 500 },
      output: printed("t-103: 910\n"),
    },
  ],
};

export const AGENT_TITLE = "Your agent’s own sandbox";
export const AGENT_LINK = {
  href: `${GITHUB_REPO_URL}/tree/main/packages/gocciascript#readme`,
  label: "Every option of the package",
} as const;

/** One file to write, or one command to enter. */
export type Step = Pick<CodeSample, "code" | "language"> & { title: string };
export type Framework = {
  id: string;
  label: string;
  text: readonly string[];
  steps: readonly Step[];
};

const install = (packages: string): Step => ({
  title: "Terminal",
  language: "bash",
  code: `npm install ${packages}`,
});

export const FRAMEWORKS: readonly Framework[] = [
  {
    id: "eve",
    label: "eve",
    text: [
      "For eve, Vercel’s agent framework. The agent’s sandbox becomes a just-bash shell with one more command, `goccia`, which runs JavaScript and TypeScript on the agent’s files. The agent uses it in pipes, loops and redirects like any other command.",
      "It takes the place of Vercel Sandbox or Docker, eve’s defaults, and runs in the process of your agent, with no container, virtual machine or service. The files stay from one turn to the next. On Vercel Functions they last only while the instance stays warm.",
      "The guidance tells the model how to write scripts for the engine. eve needs Node.js 24 or later.",
    ],
    steps: [
      install("gocciascript just-bash"),
      {
        title: "agent/sandbox/sandbox.ts",
        language: "ts",
        code: `import { defineSandbox } from "eve/sandbox";
import { GocciaSandbox } from "gocciascript/eve";

export const environment = GocciaSandbox.environment({
  timeoutMs: 1000,
});
export default defineSandbox(() => environment.open());`,
      },
      {
        title: "agent/instructions/goccia.ts",
        language: "ts",
        code: `import { defineInstructions } from "eve/instructions";
import { guidance } from "gocciascript/eve";

export default defineInstructions({ content: guidance });`,
      },
      {
        title: "agent/agent.ts",
        language: "ts",
        code: `import { defineAgent } from "eve";

export default defineAgent({
  model: "…", // the one you use
  // eve leaves just-bash out of a deployment unless it is named
  build: { externalDependencies: ["just-bash"] },
});`,
      },
    ],
  },
  {
    id: "just-bash",
    label: "just-bash",
    text: [
      "For any agent that uses just-bash, a shell and a file system written in TypeScript. `goccia` is one more command in it, which runs JavaScript and TypeScript on the shell’s files.",
      "It works in pipes, loops and redirects like any other command. The script changes the shell’s files and never yours.",
      "Add the guidance to your model’s instructions. It says how to write scripts for the engine.",
    ],
    steps: [
      install("gocciascript just-bash"),
      {
        title: "shell.mjs",
        language: "ts",
        code: `import { readFile } from "node:fs/promises";
import { goccia, guidance } from "gocciascript/just-bash";
import { Bash } from "just-bash";

export const instructions = \`You have a shell. \${guidance}\`;

export const bash = new Bash({
  files: {
    "/outliers.ts": await readFile("outliers.ts", "utf8"),
    "/batch.json": await readFile("batch.json", "utf8"),
  },
  customCommands: [goccia({ timeoutMs: 1000 })],
});

const { stdout } = await bash.exec(
  "goccia outliers.ts | tee found.txt",
);
console.log(stdout);`,
      },
    ],
  },
  {
    id: "ai-sdk",
    label: "AI SDK",
    text: [
      "For an agent without a shell. The model sends one script, and reads what it printed.",
      "The script sees no files here. To share some, give `run` the option `files`. Its result also has the files that the script wrote.",
      "The guidance in the description tells the model how to write scripts for the engine.",
    ],
    steps: [
      install("gocciascript ai zod"),
      {
        title: "goccia.mjs",
        language: "ts",
        code: `import { tool } from "ai";
import { guidance, run } from "gocciascript";
import { z } from "zod";

export const goccia = tool({
  description: \`Runs a script and returns what it printed. \${guidance}\`,
  inputSchema: z.object({ script: z.string() }),
  execute: async ({ script }) => {
    const { exitCode, stdout, stderr } = await run(script, {
      timeoutMs: 1000,
    });
    return { exitCode, stdout, stderr };
  },
});`,
      },
    ],
  },
];

export const SESSION_TITLE = "What the agent sees";
export const SESSION_TEXT =
  "Commands an eve agent entered, with the result it read. The time limit was one second.";

export type Turn = CodeSample & { flag: string; text: string };

const stopped = (error: string): readonly OutputLine[] => [
  { text: "[stderr]", tone: "dimmed" },
  ...error.split("\n").map((text): OutputLine => ({ text, tone: "failed" })),
  { text: "[exit code: 1]", tone: "dimmed" },
];

export const SESSION: readonly Turn[] = [
  {
    id: "run",
    label: "Run a script",
    flag: "goccia",
    text: "It imports what is beside it, TypeScript and JSON included.",
    language: "bash",
    code: "goccia outliers.ts | tee found.txt",
    output: OUTLIER,
  },
  {
    id: "write",
    label: "Write files",
    flag: "fs",
    text: "A script changes the agent’s files, never yours.",
    language: "bash",
    code: `goccia -e 'import fs from "fs";
  fs.writeFileSync("n.json", "[1,2]");'
cat n.json`,
    output: [{ text: "[1,2]" }],
  },
  {
    id: "endless",
    label: "Script that never ends",
    flag: "timeoutMs",
    text: "The script stops, and the agent reads why.",
    language: "bash",
    code: "goccia -e 'for (const _ of Array(4e9).keys()) {}'",
    output: stopped("file timed out after 1000ms"),
  },
  {
    id: "memory",
    label: "Too much memory",
    flag: "maxMemory",
    text: "64 MiB, unless you choose another limit.",
    language: "bash",
    code: `goccia -e 'const rows = [];
  for (const i of Array(1e8).keys()) rows.push({ i });'`,
    output: stopped(
      "memory limit exceeded: Allocation failed: GC heap size exceeds the configured memory limit",
    ),
  },
  {
    id: "network",
    label: "Network",
    flag: "allowNet",
    text: "Closed until you name a host, for scripts and curl alike.",
    language: "bash",
    code: `goccia -e 'const answer = fetch("https://example.com/");
  console.log(await answer.catch(String));'`,
    output: [{ text: "PermissionDenied: net: example.com", tone: "failed" }],
  },
];

/** What a browser gets of a version, in bytes. */
export type ModuleSizes = {
  version: string;
  /** The module, compressed. */
  download: number;
  /** The module, as it is on disk. */
  unpacked?: number;
  /** The locale data, compressed. */
  localeData?: number;
};

/** The sizes the site's build recorded for a version, or `null` when it did
 *  not. */
export function moduleSizes({
  version,
  modules: { bytes, brotliBytes },
}: {
  version: string;
  modules: VendorWasmModules;
}): ModuleSizes | null {
  return brotliBytes
    ? {
        version,
        download: brotliBytes.loader,
        unpacked: bytes?.loader,
        localeData: brotliBytes.icuData,
      }
    : null;
}

export const SIZE_TITLE = "Small enough to ship";
export const sizeText = ({ version }: ModuleSizes) =>
  `Sizes of ${version === "nightly" ? "the nightly build" : `version ${version}`}, sent with Brotli compression.`;

export function sizeFigures(sizes: ModuleSizes | null) {
  return [
    ...(sizes
      ? [
          {
            value: formatDownload(sizes.download),
            text: `to download the engine${sizes.unpacked ? `, ${formatDownload(sizes.unpacked)} unpacked` : ""}`,
          },
        ]
      : []),
    ...(sizes?.localeData
      ? [
          {
            value: `+${formatDownload(sizes.localeData)}`,
            text: "of locale data, which a browser loads when a script first uses Intl",
          },
        ]
      : []),
    {
      value: "0",
      text: "other packages needed. For eve, add just-bash",
    },
    {
      value: "1",
      text: "interface for a host of your own: WASI preview 1, the standard system calls for WebAssembly",
    },
  ];
}

export const HOSTS_TITLE = "Run it in your host";

export type WasmHost = CodeSample & {
  versions: string;
  text: string;
  /** Whether it takes the module itself, not the package. */
  usesModule?: true;
};

export const HOSTS: readonly WasmHost[] = [
  {
    id: "node",
    label: "Node.js and Bun",
    versions:
      "Node.js 22.12 or later, or Bun 1.3 or later. Checked with Node.js 24.18 and Bun 1.4.5.",
    text: "Each script runs in a worker, so your program goes on meanwhile. The result also has the exit code, the errors and the files the script wrote.",
    language: "ts",
    code: `import { readFile } from "node:fs/promises";
import { runFile } from "gocciascript";

const files = {
  "outliers.ts": await readFile("outliers.ts", "utf8"),
  "batch.json": await readFile("batch.json", "utf8"),
};
const { stdout } = await runFile("outliers.ts", {
  files,
  timeoutMs: 500,
});
console.log(stdout);`,
    output: OUTLIER,
  },
  {
    id: "browser",
    label: "Browser",
    versions:
      "Chrome and Edge 137, Firefox 131, Safari 18.4, or later. Vite and Next.js need no configuration.",
    text: "The same package. It loads the engine for the first script, as this page does, and keeps it for the next ones.",
    language: "ts",
    code: `import { runFile } from "gocciascript";

const text = (path: string) => fetch(path).then((res) => res.text());
const files = {
  "outliers.ts": await text("/outliers.ts"),
  "batch.json": await text("/batch.json"),
};
const { stdout } = await runFile("outliers.ts", {
  files,
  timeoutMs: 500,
});
document.body.append(stdout);`,
    output: OUTLIER,
  },
  {
    id: "command",
    label: "Command line",
    versions: "Node.js 22.12 or later.",
    text: "It works on your own files. The options decide what a script may read, write and reach. After the output it prints how long the run took, which is left out here.",
    language: "bash",
    code: "npx gocciascript outliers.ts --timeout=500",
    output: OUTLIER,
  },
  {
    id: "wasmtime",
    label: "Wasmtime",
    versions: "Wasmtime 47 or later. Checked with Wasmtime 52.0.1.",
    text: "Share one folder, under the name the script will see. After the output the runner prints how long the run took, which is left out here.",
    usesModule: true,
    language: "bash",
    code: `wasmtime run --dir scripts::/app \\
  GocciaRunner.wasm /app/outliers.ts --timeout=500`,
    output: OUTLIER,
  },
  {
    id: "wasmer",
    label: "Wasmer",
    versions: "Checked with Wasmer 7.6.",
    text: "Share one folder, under the name the script will see. After the output the runner prints how long the run took, which is left out here.",
    usesModule: true,
    language: "bash",
    code: `wasmer run --volume ./scripts:/app \\
  GocciaRunner.wasm -- /app/outliers.ts --timeout=500`,
    output: OUTLIER,
  },
];

export const NEEDS_TITLE = "Give it only what it needs";
export const NEEDS_TEXT =
  "Choose an option, change it, or edit the script and run it here.";
export const NEEDS_LINK = {
  href: AGENT_LINK.href,
  label: "All options, and how files come and go",
} as const;

export type Need = RunSample<PackageOption> & {
  label: string;
  flag: string;
  text: string;
};

export const NEEDS: readonly Need[] = [
  {
    id: "files",
    label: "Files",
    flag: "files",
    text: "A script sees the files you pass, and none of yours. The files it wrote come back in the result.",
    files: [
      {
        name: "report.ts",
        language: "ts",
        text: `import fs from "fs";
import { batch } from "./batch.json";

const odd = batch.filter((t) => t.amount > 500);
fs.writeFileSync("report.txt", odd.map((t) => t.id).join("\\n"));

console.log(fs.existsSync("/etc/passwd"));
`,
      },
      BATCH,
    ],
    options: [
      {
        label: "Two files",
        options: {},
        output: { ...printed("false\n"), written: { "/report.txt": "t-103" } },
      },
    ],
  },
  {
    id: "network",
    label: "Network",
    flag: "allowNet",
    text: "Closed until you name a host. In a browser, the host must also allow your page (CORS).",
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
        options: { allowNet: ["icanhazdadjoke.com"] },
        output: printed("200\nPermissionDenied: net: example.com\n"),
      },
      {
        label: "None",
        options: {},
        output: printed(
          "PermissionDenied: net: icanhazdadjoke.com\nPermissionDenied: net: example.com\n",
        ),
      },
    ],
  },
  {
    id: "intl",
    label: "Dates and numbers",
    flag: "Intl",
    text: "Formatted for a region, with nothing to set. The package brings the locale data.",
    files: [
      {
        name: "price.ts",
        language: "ts",
        text: `const price = new Intl.NumberFormat("de-DE", {
  style: "currency",
  currency: "EUR",
});
const day = new Intl.DateTimeFormat("fr-FR", { dateStyle: "full" });

console.log(price.format(1234.5));
console.log(day.format(new Date("2026-12-24")));
`,
      },
    ],
    options: [
      {
        label: "Included",
        options: {},
        output: printed("1.234,50\u00a0€\njeudi 24 décembre 2026\n"),
      },
    ],
  },
  {
    id: "time",
    label: "Time",
    flag: "timeoutMs",
    text: "Five seconds, unless you choose another limit. What the script wrote until then is kept.",
    choice: "Time limit",
    files: [
      {
        name: "count.ts",
        language: "ts",
        text: `import fs from "fs";

fs.writeFileSync("started.txt", "yes");
for (const n of Array(4_000_000_000).keys()) {}
`,
      },
    ],
    options: [
      {
        label: "500 ms",
        options: { timeoutMs: 500 },
        output: {
          ...failed("file timed out after 500ms\n"),
          written: { "/started.txt": "yes" },
        },
      },
      {
        label: "2 s",
        options: { timeoutMs: 2000 },
        output: {
          ...failed("file timed out after 2000ms\n"),
          written: { "/started.txt": "yes" },
        },
      },
    ],
  },
  {
    id: "memory",
    label: "Memory",
    flag: "maxMemory",
    text: "Caps the memory for the script’s data. 64 MiB, unless you choose another limit.",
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
        options: { maxMemory: 16 * 1024 * 1024 },
        output: failed(
          "memory limit exceeded: Allocation failed: GC heap size exceeds the configured memory limit\n",
        ),
      },
      {
        label: "64 MiB",
        options: { maxMemory: 64 * 1024 * 1024 },
        output: printed("200000 orders in memory\n"),
      },
    ],
  },
  {
    id: "compat",
    label: "Existing code",
    flag: "compat",
    text: "Scripts are modern JavaScript and TypeScript. To run code you already have, name the older forms it uses.",
    files: [
      {
        name: "total.js",
        language: "ts",
        text: `function total(rows) {
  var sum = 0;
  for (var i = 0; i < rows.length; i++) sum += rows[i];
  return sum;
}
console.log(total([1, 2, 3]));
`,
      },
    ],
    options: [
      {
        label: "On",
        options: { compat: ["function", "var", "traditional-for-loop"] },
        output: printed("6\n"),
      },
    ],
  },
];

/** The call that runs a sample, as its host writes it. */
export function packageCall(
  { files }: RunSample<PackageOption>,
  { options }: PackageOption,
): string {
  const shown = Object.entries(options).map(([name, value]) => {
    const text =
      typeof value === "number" && value % (1024 * 1024) === 0
        ? `${value / (1024 * 1024)} * 1024 * 1024`
        : JSON.stringify(value).replaceAll('","', '", "');
    return `${name}: ${text}`;
  });
  return `await runFile("${files[0].name}", { ${["files", ...shown].join(", ")} })`;
}

export const DIFFERENCES_TITLE = "How it differs from the native build";
export const DIFFERENCES_LINK = {
  href: "/docs/webassembly",
  label: "WebAssembly reference",
} as const;

export const DIFFERENCES: readonly {
  title: string;
  text: string;
  link?: { href: string; label: string };
}[] = [
  {
    title: "Speed",
    text: "Scripts run in the interpreter. The JIT compiler is in the native build for Linux on x64 only. A time limit slows a script only a little. The Are We Fast Yet benchmarks took 1.07 times as long with one as without, in December 2026 on Node.js 24.18 and a Mac with Apple silicon.",
    link: {
      href: `${GITHUB_REPO_URL}/blob/main/docs/adr/0309-counted-runs-take-a-fast-loop-on-hosts-without-threads.md`,
      label: "The measurement",
    },
  },
  {
    title: "Network",
    text: "WASI has no sockets. The package makes the requests for a script. In Wasmtime or Wasmer, `fetch` fails unless a host of your own answers it.",
    link: {
      href: "/docs/webassembly#fetch-through-the-host",
      label: "How a host answers fetch",
    },
  },
  {
    title: "Deep recursion",
    text: "It nearly always ends in a `RangeError`. Where the host has a small stack, it can end the module instead. The package starts a new instance for each script, so the next one is not affected.",
  },
  {
    title: "Native code",
    text: "No threads, and no calls into native libraries.",
  },
  {
    title: "Code from strangers",
    text: "Nobody outside the project has audited the sandbox yet. Add a wall of your own around the process.",
    link: {
      href: "/sandbox#what-to-add-yourself",
      label: "What to add yourself",
    },
  },
];
