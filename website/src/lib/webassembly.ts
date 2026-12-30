import { formatDownload } from "@/lib/format-memory";
import {
  GITHUB_RELEASES_URL,
  GITHUB_REPO_URL,
  type ReleaseInfo,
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

export const WASM_TITLE =
  "Run scripts inside your Node, Bun or browser program";
export const WASM_INTRO =
  "GocciaScript is a JavaScript engine to embed, and the npm package `gocciascript` has it as WebAssembly. Your program can run JavaScript and TypeScript with it, give the scripts your own functions, and decide which files and hosts they can use.";
export const WASM_DESCRIPTION =
  "Run JavaScript and TypeScript inside a Node, Bun or browser program with GocciaScript as WebAssembly. Give scripts your own functions, and decide which files and hosts they can use.";

export const npmVersionText = (version: string) =>
  `Version ${version} is on npm.${/^0\./.test(version) ? " It's pre-1.0 and the API can change between releases, so pin a version." : ""}`;

/** The release's archive with the module, or all releases. */
export const moduleUrl = (release: ReleaseInfo | null) =>
  release ? wasmDownload(release.tagName).url : GITHUB_RELEASES_URL;

export const moduleText = (release: ReleaseInfo | null) =>
  `You can also [download the module on its own](${moduleUrl(release)}) and [run it in Wasmtime or Wasmer](/webassembly#hosts).`;

const README_URL = `${GITHUB_REPO_URL}/tree/main/packages/gocciascript`;

/** The options of the package that a script on the page runs with. */
export type PackageOption = RunOption & {
  options: Pick<
    RunOptions,
    | "allowNet"
    | "compat"
    | "functions"
    | "maxMemory"
    | "timeoutMs"
    | "virtualTimers"
  >;
};

/** The script that every host on the page runs, with the function it calls. */
export const PRICE: SandboxFile = {
  name: "price.ts",
  language: "ts",
  text: `const { customer, total } = order();
const discount = total > 100 ? 0.1 : 0;

console.log(\`\${customer} gets \${discount * 100}% off\`);
total * (1 - discount);
`,
};

/** What the page runs first: a script that calls a function of the page. */
export const FIRST_RUN: RunSample<PackageOption> = {
  id: "price",
  files: [PRICE],
  program: {
    name: "page.ts",
    language: "ts",
    text: `const functions = {
  order: () => ({ customer: "Ada", total: 120 }),
};
`,
  },
  options: [
    {
      label: "With functions",
      options: {
        functions: { order: () => ({ customer: "Ada", total: 120 }) },
      },
      output: { ...printed("Ada gets 10% off\n"), value: "108" },
    },
  ],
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

/** The same for a browser that cannot give a script functions. */
export const FIRST_RUN_WITHOUT_FUNCTIONS: RunSample<PackageOption> = {
  id: "outliers",
  files: [OUTLIERS, BATCH],
  options: [
    {
      label: "Without functions",
      options: {},
      output: printed("t-103: 910\n"),
    },
  ],
};

export const EXTEND_TITLE = "Give a script your own functions";
export const EXTEND_TEXT =
  "These steps come from one Node program. If a script fails, the promise still resolves. The result's `exitCode` is then not `0`, and `stderr` has the error.";

/** One program, step by step, as on the home page. */
export const EXTEND_STEPS: readonly { step: string; sample: CodeSample }[] = [
  {
    step: "Run a line of JavaScript",
    sample: {
      id: "run",
      label: "Run a line of JavaScript",
      language: "ts",
      code: `import { run } from "gocciascript";

const { value } = await run("6 * 7");
console.log(value);`,
      output: [{ text: "42" }],
    },
  },
  {
    step: "Give the script one of your functions",
    sample: {
      id: "say",
      label: "Give the script one of your functions",
      language: "ts",
      code: `await run('say("good morning")', {
  functions: {
    say: (text) => console.log(\`The script says: \${text}\`),
  },
});`,
      output: [{ text: "The script says: good morning" }],
    },
  },
  {
    step: "Let the script import your functions",
    sample: {
      id: "modules",
      label: "Let the script import your functions",
      language: "ts",
      code: `const orders = [
  { id: "o-17", state: "open" },
  { id: "o-18", state: "paid" },
];
const list = async (state) =>
  orders.filter((order) => order.state === state);

const script = \`
  import { list } from "app:orders";
  const open = await list("open");
  open.map((order) => order.id);
\`;
const result = await run(script, {
  modules: { "app:orders": { list } },
});
console.log(result.value);`,
      output: [{ text: "[ 'o-17' ]" }],
    },
  },
];

export const CROSSING_TITLE = "Which values you can pass";
export const CROSSING_TEXT = [
  "Values are copied in both directions: strings, numbers, BigInts, booleans, `null`, `undefined`, arrays, objects, dates, errors and bytes. Anything else, such as a function or a `Map`, throws a `TypeError` in the script. If your function returns a promise, the script gets a promise.",
  `The name of a module needs a scheme, such as \`app:\`. A script can call your functions with any arguments it likes, so check them. The package's README has [the rules for values, promises and errors](${README_URL}#what-crosses-between-a-script-and-your-functions).`,
];

export const AGENT_TITLE = "Let an agent run its own scripts";
export const AGENT_TEXT = [
  "An agent can use the package as its sandbox. The examples also give the model `guidance`, a text from the package that says how to write scripts for the engine.",
  "Nobody outside the project has audited the sandbox yet. If the code may come from strangers, isolate the process as well. The Sandbox page says [what you still need to add](/sandbox#what-to-add-yourself).",
];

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
      "[eve](https://github.com/vercel/eve) is Vercel's framework for agents. With `gocciascript/eve`, the agent's sandbox is a shell from [just-bash](https://github.com/vercel-labs/just-bash), which is written in TypeScript and has its own file system. The shell gets an extra command, `goccia`, which runs JavaScript and TypeScript on the agent's files.",
      "In your eve project, install the two packages, add the first two files and set `build` in your `agent.ts`. You need Node.js 24 or later.",
      "By default, eve uses Vercel Sandbox or Docker. This sandbox runs in your agent's own process instead, without a container or a virtual machine. The files stay from one turn to the next. On Vercel Functions they only last while the instance stays warm, so save what you need to keep somewhere else.",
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
      "[just-bash](https://github.com/vercel-labs/just-bash) is a shell with its own file system, written in TypeScript, and you can use it in any agent. The package adds a command to it called `goccia`, which runs JavaScript and TypeScript on the shell's files. It works in pipes, loops and redirects like any other command.",
      "A script changes the shell's files and never yours. `goccia()` takes your own `functions` and the same limits as `run`. The example reads the same `batch.json` as [the example for files](/webassembly#options).",
      'On a Next.js server, add `serverExternalPackages: ["just-bash"]` to `next.config`.',
    ],
    steps: [
      install("gocciascript just-bash"),
      {
        title: OUTLIERS.name,
        language: "ts",
        code: OUTLIERS.text.trimEnd(),
      },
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
      "If your agent has no shell, you can give it `run` as a tool of the [AI SDK](https://ai-sdk.dev). The model sends one script and reads what it printed, its errors and its exit code.",
      "The script here sees no files. You can share some with the option `files`. If the model should see what the script wrote, return the result's `files` as well.",
      "If you pass `functions`, tell the model about them in the description.",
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
  "An eve agent entered these commands and read these results. We had set its time limit to one second.";

export type Turn = CodeSample & { flags: readonly string[]; text: string };

const stopped = (error: string): readonly OutputLine[] => [
  { text: "[stderr]", tone: "dimmed" },
  ...error.split("\n").map((text): OutputLine => ({ text, tone: "failed" })),
  { text: "[exit code: 1]", tone: "dimmed" },
];

export const SESSION: readonly Turn[] = [
  {
    id: "run",
    label: "Run a script",
    flags: ["goccia"],
    text: "The agent wrote `outliers.ts`, which imports the JSON file beside it.",
    language: "bash",
    code: "goccia outliers.ts | tee found.txt",
    output: OUTLIER,
  },
  {
    id: "write",
    label: "Write files",
    flags: ["fs"],
    text: "A script changes the agent's files and never yours.",
    language: "bash",
    code: `goccia -e 'import fs from "fs";
  fs.writeFileSync("n.json", "[1,2]");'
cat n.json`,
    output: [{ text: "[1,2]" }],
  },
  {
    id: "endless",
    label: "A script that never ends",
    flags: ["timeoutMs"],
    text: "The script is stopped, and the agent reads why.",
    language: "bash",
    code: "goccia -e 'for (const _ of Array(4e9).keys()) {}'",
    output: stopped("file timed out after 1000ms"),
  },
  {
    id: "memory",
    label: "Too much memory",
    flags: ["maxMemory"],
    text: "A script can use 64 MiB, unless you set another limit.",
    language: "bash",
    code: `goccia -e 'const rows = [];
  for (const i of Array(1e8).keys())
    rows.push("x".repeat(1e6) + i);'`,
    output: stopped(
      "memory limit exceeded: Allocation failed: GC heap size exceeds the configured memory limit",
    ),
  },
  {
    id: "network",
    label: "Network",
    flags: ["allowNet"],
    text: "Scripts and `curl` can't reach any host until you allow it.",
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

export const SIZE_TITLE = "What a browser downloads";
export const sizeText = ({ version }: ModuleSizes) =>
  `These are the sizes of ${version === "nightly" ? "the nightly build" : `version ${version}`}, if your server compresses them with Brotli. The package has no dependencies.`;

export const sizeFigures = ({
  download,
  unpacked,
  localeData,
}: ModuleSizes) => [
  {
    value: formatDownload(download),
    text: `for the engine${unpacked ? `, which is ${formatDownload(unpacked)} once it's unpacked` : ""}`,
  },
  ...(localeData
    ? [
        {
          value: `+${formatDownload(localeData)}`,
          text: "for the locale data, which a browser only downloads when a script uses `Intl`",
        },
      ]
    : []),
];

export const HOSTS_TITLE = "Where you can run it";
export const HOSTS_TEXT =
  "Each of these runs the same script, `price.ts`, and gives it a function called `order`.";

export type WasmHost = CodeSample & {
  text: readonly string[];
  /** Whether it takes the module itself, not the package. */
  usesModule?: true;
};

/** What a host needs, and where the module comes from if it takes that. */
export const hostText = (
  { label, text, usesModule }: Pick<WasmHost, "label" | "text" | "usesModule">,
  release: ReleaseInfo | null,
) =>
  usesModule
    ? [
        `${label} runs the engine's WebAssembly file without the npm package. [Download the archive](${moduleUrl(release)}) and unpack it. Next to \`GocciaRunner.wasm\`, make a folder called \`scripts\` and put \`price.ts\` in it.`,
        ...text,
      ]
    : text;

/** The function as a file, for the command line. */
const ORDER_FILE = (path: string) =>
  `echo 'export const order = () =>
  ({ customer: "Ada", total: 120 });' > ${path}`;
const PRICED: readonly OutputLine[] = [
  { text: "Ada gets 10% off" },
  { text: "108" },
];
const TIMES = "It also prints how long the run took, which isn't shown here.";

export const HOSTS: readonly WasmHost[] = [
  {
    id: "node",
    label: "Node.js and Bun",
    text: [
      "Each script runs in a worker, so your program carries on in the meantime. The result has the script's last `value`, what it printed, its exit code and the files it wrote.",
      "You need Node.js 22.12 or Bun 1.3, or a later version. We ran this with Node.js 24.18 and Bun 1.4.5. Up to Node.js 24.14, the first run turns on V8's `--experimental-wasm-exnref` for your whole process.",
    ],
    language: "ts",
    code: `import { readFile } from "node:fs/promises";
import { runFile } from "gocciascript";

const files = {
  "price.ts": await readFile("price.ts", "utf8"),
};
const order = () => ({ customer: "Ada", total: 120 });
const { stdout, value } = await runFile("price.ts", {
  files,
  functions: { order },
  timeoutMs: 500,
});
console.log(stdout + value);`,
    output: PRICED,
  },
  {
    id: "browser",
    label: "Browser",
    text: [
      "It's the same package, and Vite and Next.js need no configuration for it. The first run downloads the engine, and the runs after it use the same download.",
      "You need Chrome or Edge 137, Firefox 131 or Safari 18.4, or a later version. If you pass `functions` or `modules`, you need at least Firefox 153 or Safari 27.",
      `A content security policy has to allow \`'wasm-unsafe-eval'\` for scripts and \`blob:\` for workers. The package's README says [what else to add](${README_URL}#where-it-runs).`,
    ],
    language: "ts",
    code: `import { runFile } from "gocciascript";

const response = await fetch("/price.ts");
const files = { "price.ts": await response.text() };
const order = () => ({ customer: "Ada", total: 120 });
const { stdout, value } = await runFile("price.ts", {
  files,
  functions: { order },
  timeoutMs: 500,
});
document.body.append(stdout + value);`,
    output: PRICED,
  },
  {
    id: "command",
    label: "Command line",
    text: [
      `\`npx gocciascript\` runs a script on your real files, and [its permissions](/docs/permissions) decide what the script may read, write and reach. You write the functions in JavaScript and name their file with \`--globals\`. ${TIMES}`,
      "You need Node.js 22.12 or later.",
    ],
    language: "bash",
    code: `${ORDER_FILE("order.js")}

npx gocciascript price.ts --globals=order.js \\
  --print --timeout=500`,
    output: PRICED,
  },
  {
    id: "wasmtime",
    label: "Wasmtime",
    text: [
      `\`--dir\` lets the script see that folder as \`/app\`, and \`--globals\` names the file with your functions. ${TIMES}`,
      "If your own program runs the module and has the functions, the docs describe [how it answers the script's calls](/docs/webassembly#functions-of-the-host). You need Wasmtime 47 or later, and we ran this with 52.0.1.",
    ],
    usesModule: true,
    language: "bash",
    code: `${ORDER_FILE("scripts/order.js")}

wasmtime run --dir scripts::/app GocciaRunner.wasm \\
  /app/price.ts --globals=/app/order.js \\
  --print --timeout=500`,
    output: PRICED,
  },
  {
    id: "wasmer",
    label: "Wasmer",
    text: [
      `\`--volume\` lets the script see that folder as \`/app\`, and \`--globals\` names the file with your functions. ${TIMES}`,
      "If your own program runs the module and has the functions, the docs describe [how it answers the script's calls](/docs/webassembly#functions-of-the-host). We ran this with Wasmer 7.6.",
    ],
    usesModule: true,
    language: "bash",
    code: `${ORDER_FILE("scripts/order.js")}

wasmer run --volume ./scripts:/app GocciaRunner.wasm -- \\
  /app/price.ts --globals=/app/order.js \\
  --print --timeout=500`,
    output: PRICED,
  },
];

export const NEEDS_TITLE = "What a script can use";
export const NEEDS_TEXT =
  "Pick an option, then change it or edit the script and run it right here.";
export const NEEDS_MORE = `Under each script you see the call that runs it, and \`files\` holds the files shown. The package's README lists [every option and its default](${README_URL}#files-output-and-limits).`;

export type Need = RunSample<PackageOption> & {
  label: string;
  flags: readonly string[];
  text: string;
};

const ORDERS = [
  { id: "o-17", state: "open", total: 120 },
  { id: "o-18", state: "paid", total: 95 },
  { id: "o-19", state: "open", total: 40 },
];

export const NEEDS: readonly Need[] = [
  {
    id: "functions",
    label: "Your functions",
    flags: ["functions", "modules"],
    text: "You can give a script functions as globals, or as modules to import. They run in your program and can return a promise.",
    files: [
      {
        name: "open-orders.ts",
        language: "ts",
        text: `const open = await orders("open");
for (const { id, total } of open) {
  console.log(\`\${id}: €\${total}\`);
}
`,
      },
    ],
    program: {
      name: "page.ts",
      language: "ts",
      text: `const rows = [
  { id: "o-17", state: "open", total: 120 },
  { id: "o-18", state: "paid", total: 95 },
  { id: "o-19", state: "open", total: 40 },
];
const functions = {
  orders: async (state) =>
    rows.filter((row) => row.state === state),
};
`,
    },
    options: [
      {
        label: "orders",
        options: {
          functions: {
            orders: async (state) =>
              ORDERS.filter((row) => row.state === state),
          },
        },
        output: printed("o-17: €120\no-19: €40\n"),
      },
    ],
  },
  {
    id: "files",
    label: "Files",
    flags: ["files"],
    text: "A script sees only the files you pass. The result has the files it wrote.",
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
    flags: ["allowNet"],
    text: "A script can't reach any host until you name it. In a browser, the host also has to allow requests from your page (CORS). Requests to your page's own address carry the user's cookies.",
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
    flags: ["Intl"],
    text: "A script can format dates and numbers for 22 locales, and the package includes their data. Any other locale falls back to the default one.",
    files: [
      {
        name: "format.ts",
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
    id: "timers",
    label: "Timers",
    flags: ["virtualTimers"],
    text: "A script gets `setTimeout` and `setInterval` if you turn them on. They use a virtual clock, so a wait of three days is over at once and `Date` still moves on by three days. Leave them off if a script waits for something outside it, such as a server.",
    files: [
      {
        name: "reminder.ts",
        language: "ts",
        text: `const day = 24 * 60 * 60 * 1000;
const sleep = (ms: number) =>
  new Promise((resolve) => setTimeout(resolve, ms));

const start = Date.now();
await sleep(3 * day);
console.log(\`\${Math.floor((Date.now() - start) / day)} days later\`);
`,
      },
    ],
    options: [
      {
        label: "On",
        options: { virtualTimers: true },
        output: printed("3 days later\n"),
      },
    ],
  },
  {
    id: "time",
    label: "Time",
    flags: ["timeoutMs"],
    text: "A script is stopped after five seconds, unless you set another limit. The time your own functions take counts too. You still get the files it wrote, unless the engine needs more than two seconds past the limit to hand them over.",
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
    flags: ["maxMemory"],
    text: "The script's data can take up 64 MiB, unless you set another limit. A script that goes past it gets a `RangeError`, which it can catch. If it keeps going, it's stopped. Your process as a whole can use more memory than that.",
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
    flags: ["compat"],
    text: "Scripts use a modern subset of JavaScript and TypeScript, and every statement ends with a semicolon. If your code uses older forms such as `var`, `function` or `==`, you can turn each one on.",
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
    if (name === "functions") return name;
    const text =
      typeof value === "number" && value % (1024 * 1024) === 0
        ? `${value / (1024 * 1024)} * 1024 * 1024`
        : JSON.stringify(value).replaceAll('","', '", "');
    return `${name}: ${text}`;
  });
  return `await runFile("${files[0].name}", { ${["files", ...shown].join(", ")} })`;
}

export const DIFFERENCES_TITLE = "How it differs from the native build";
export const DIFFERENCES_TEXT =
  "GocciaScript also comes as a native program for macOS, Linux and Windows. The docs describe [how a run of the WebAssembly version differs](/docs/webassembly#how-a-run-differs).";

export const DIFFERENCES: readonly { title: string; text: string }[] = [
  {
    title: "Speed",
    text: `Scripts run in the interpreter, because only the native build for Linux on x64 has the JIT compiler. A time limit makes a script a little slower. With one, the Are We Fast Yet benchmarks took [1.07 times as long](${GITHUB_REPO_URL}/blob/main/docs/adr/0309-counted-runs-take-a-fast-loop-on-hosts-without-threads.md) as without. We measured that in December 2026 with Node.js 24.18 on a Mac with Apple silicon.`,
  },
  {
    title: "Network",
    text: "The module can't open a connection itself, so the package makes a script's requests. In Wasmtime and Wasmer, `fetch` fails unless [the program that runs the module makes the requests](/docs/webassembly#fetch-through-the-host).",
  },
  {
    title: "Deep recursion",
    text: "Recursion that goes too deep nearly always ends in a `RangeError`. If the program around it has a small stack, it can end the module instead. The package starts a new instance for each script, so the next script isn't affected.",
  },
  {
    title: "Threads and native libraries",
    text: "The module has no threads and can't call native libraries.",
  },
];
