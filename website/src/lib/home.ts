// The words and the code of the home page, shared by the page and its Markdown
// alternate. Every example printed what is shown here when it ran on 0.23.0; for
// an error, the page has its first line, and the runner may add a suggestion
// and the place in the code.

/** A line of output, and what it says about the run. */
export type OutputLine = {
  text: string;
  tone?: "dimmed" | "passed" | "failed";
};

export type CodeSample = {
  id: string;
  label: string;
  code: string;
  language: "bash" | "powershell" | "ts" | "json" | "python" | "pascal";
  output?: readonly OutputLine[];
};

export const EMBED = { href: "/docs/embedding", label: "Embed it" } as const;
export const TRY = {
  href: "/playground",
  label: "Try it in the browser",
} as const;

/** What the install commands bring. */
export const INSTALLS =
  "This installs GocciaRunner and the other command-line programs.";

const EXAMPLE_OUTPUT: readonly OutputLine[] = [
  { text: "Unusual payments: 1" },
  { text: "--- /report.txt", tone: "dimmed" },
  { text: "+++ /report.txt", tone: "dimmed" },
  { text: "@@ sandbox file changed @@", tone: "dimmed" },
  { text: "+p-103", tone: "passed" },
];

/** One job from start to end, for a reader who has never seen GocciaScript: the
 *  file, the script, and the run in each kind of host. */
export const EXAMPLE = {
  title: "One sandboxed call for an agent's whole task",
  text: "Say an agent has to find the unusual payments in a file. It writes one script instead of a shell command per step, and you decide what that script can reach.",
  file: {
    step: "You have a file, payments.json.",
    sample: {
      id: "payments",
      label: "payments.json",
      language: "json",
      code: `{
  "payments": [
    { "id": "p-101", "amount": 42 },
    { "id": "p-102", "amount": 38 },
    { "id": "p-103", "amount": 910 },
    { "id": "p-104", "amount": 45 }
  ]
}`,
    },
  },
  script: {
    step: "The agent writes a script, unusual.ts.",
    sample: {
      id: "unusual",
      label: "unusual.ts",
      language: "ts",
      code: `import fs from "fs";
import { payments } from "./payments.json";

let total = 0;
for (const { amount } of payments) total += amount;
const average: number = total / payments.length;

const unusual = payments.filter((p) => p.amount > 2 * average);
const report = unusual.map((p) => p.id).join("\\n");
fs.writeFileSync("/report.txt", report);
console.log("Unusual payments:", unusual.length);`,
    },
  },
  run: {
    step: "You run it on a copy of the file, for half a second at most.",
    result:
      "Nothing on your disk has changed. You get what the script printed, and a diff of the files it changed: a new report that names payment p-103.",
  },
  usedBy:
    "GocciaRunner is the command-line program that comes with GocciaScript. The same engine runs",
  user: { href: "https://shotcup.dev", label: "Shotcup's hosted sandboxes" },
  link: { href: "/sandbox", label: "How the sandbox works" },
} as const satisfies {
  file: { step: string; sample: CodeSample };
  script: { step: string; sample: CodeSample };
  [key: string]: unknown;
};

export const HOSTS: readonly CodeSample[] = [
  {
    id: "cli",
    label: "Command line",
    language: "bash",
    code: `GocciaRunner unusual.ts --copy payments.json \\
  --timeout=500 --diff=unified`,
    output: EXAMPLE_OUTPUT,
  },
  {
    id: "wasm",
    label: "WebAssembly",
    language: "bash",
    code: `wasmtime run --dir . GocciaRunner.wasm \\
  unusual.ts --copy payments.json \\
  --timeout=500 --diff=unified`,
    output: EXAMPLE_OUTPUT,
  },
  {
    id: "native",
    label: "Native",
    language: "pascal",
    code: `Host := TGocciaSandboxHost.Create(
  DEFAULT_SANDBOX_BYTE_QUOTA, DEFAULT_SANDBOX_NODE_QUOTA);
Host.TimeoutMilliseconds := 500;
Host.CopyIn('payments.json', '/payments.json', False);
Host.CopyIn('unusual.ts', '/unusual.ts', False);
Host.CaptureBaseline;

RunResult := Host.Run('/unusual.ts');
Write(RunResult.Output, Host.DiffText(sdfUnified));`,
    output: EXAMPLE_OUTPUT,
  },
];

const FETCH = `const res = await fetch("https://icanhazdadjoke.com/");
console.log(res.status);`;

/** What a host can set, with a script that shows it. */
export type Control = CodeSample & { flag: string; text: string };

export const CONTROLS_TITLE = "You decide what a script can reach";
export const CONTROLS_LINK = {
  href: "/docs/permissions",
  label: "Permissions and limits",
} as const;

export const CONTROLS: readonly Control[] = [
  {
    id: "files",
    label: "Files",
    flag: "--allow-read",
    text: "A script reads its own project's modules. Any other file needs a grant.",
    language: "ts",
    code: `import { key } from "/srv/secrets.json";
console.log(key);`,
    output: [
      { text: "PermissionDenied: read: /srv/secrets.json", tone: "failed" },
    ],
  },
  {
    id: "network",
    label: "Network",
    flag: "off by default",
    text: "Scripts reach no host you haven't named.",
    language: "ts",
    code: FETCH,
    output: [
      { text: "PermissionDenied: net: icanhazdadjoke.com", tone: "failed" },
    ],
  },
  {
    id: "host",
    label: "Network, one host",
    flag: "--allow-net=icanhazdadjoke.com",
    text: "Name the hosts. Everything else stays closed.",
    language: "ts",
    code: FETCH,
    output: [{ text: "200", tone: "passed" }],
  },
  {
    id: "time",
    label: "Time",
    flag: "--timeout=500",
    text: "No limit until you set one. Then an endless script is stopped.",
    language: "ts",
    code: `const forever = { [Symbol.iterator]: () => ({
  next: () => ({ value: 1, done: false }),
}) };
for (const x of forever) {}`,
    output: [
      { text: "Fatal error: file timed out after 500ms", tone: "failed" },
    ],
  },
  {
    id: "memory",
    label: "Memory",
    flag: "--max-memory=64MiB",
    text: "Caps the engine's heap. For a hard ceiling on the whole process, add an operating-system limit.",
    language: "ts",
    code: `const xs = [];
const grow = (n) => {
  xs.push("x".repeat(1000000) + n);
  return n > 0 ? grow(n - 1) : xs.length;
};
console.log(grow(400));`,
    output: [
      {
        text: "RangeError: Allocation failed: GC heap size exceeds the configured memory limit",
        tone: "failed",
      },
    ],
  },
];

export const EVIDENCE_TITLE = "Check it before you rely on it";

export const LANGUAGE = {
  title: "Modern JavaScript, with the old parts switched off",
  text: "Run .js, .ts, .jsx and .tsx without a build step, and import JSON, TOML, YAML and CSV like any other module. `var`, `function` declarations and `==` are off by default, and you can turn each one on.",
  link: { href: "/docs/language", label: "What the language supports" },
} as const;

/** Where the parts the home page had before this one are now. */
export const MOVED_SECTIONS: ReadonlyMap<string, string> = new Map([
  [
    "recommended-profile",
    "/docs/language-tables#recommended-profile-compatibility-paths",
  ],
  ["runtime-globals", "/docs/built-ins"],
  ["native-platform", "/docs/embedding"],
  ["compiler-pipeline", "/docs/architecture"],
  ["faq", "/docs/questions"],
]);
