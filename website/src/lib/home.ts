import {
  GITHUB_RELEASES_URL,
  GITHUB_REPO_URL,
  isPreStable,
  type ReleaseInfo,
} from "@/lib/github";
import {
  HOMEBREW_INSTALL_COMMAND,
  QUICK_INSTALL_COMMANDS,
  SOURCE_BUILD_COMMANDS,
} from "@/lib/install-commands";

// The words and the code of the home page, shared by the page and its Markdown
// alternate. Every example printed what is shown here when it ran on 0.21.0; for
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
  language: "bash" | "powershell" | "ts" | "python" | "pascal";
  output?: readonly OutputLine[];
  /** Where to read more. */
  link?: { href: string; label: string };
};

const WEBASSEMBLY = {
  href: "/webassembly",
  label: "GocciaScript in agents, Node.js and browsers",
} as const;

const OUTLIER: readonly OutputLine[] = [{ text: "t-103: 910" }];

export const EMBED = { href: "/docs/embedding", label: "Embed it" } as const;
export const TRY = {
  href: "/playground",
  label: "Try it in the browser",
} as const;

export const HOSTS: readonly CodeSample[] = [
  {
    id: "cli",
    label: "Command line",
    language: "bash",
    code: "GocciaRunner outliers.ts --timeout=500",
    output: OUTLIER,
  },
  {
    id: "wasm",
    label: "WebAssembly",
    language: "bash",
    code: "wasmtime run --dir .::/app GocciaRunner.wasm \\\n  /app/outliers.ts --timeout=500",
    output: OUTLIER,
    link: WEBASSEMBLY,
  },
  {
    id: "native",
    label: "Native",
    language: "pascal",
    code: `Engine := TGocciaEngine.Create;
Engine.Capabilities := TGocciaCapabilities.None
  .Allow(gcRead, '/srv/batch');
Engine.TimeoutMs := 500;
Engine.MaxMemory := 32 * 1024 * 1024;

RunResult := Engine.Run(
  '/srv/batch/outliers.ts', AgentScript);`,
    output: OUTLIER,
  },
];

export const SANDBOX = {
  title: "One sandboxed call for an agent's whole task",
  text: "Your agent sends one script instead of a shell command per step. The script sees only the copies you give it. You get its output and a diff of what it changed.",
  usedBy:
    "GocciaRunner is one program that embeds GocciaScript. Another one runs",
  user: { href: "https://shotcup.dev", label: "Shotcup's hosted sandboxes" },
  link: { href: "/sandbox", label: "How the sandbox works" },
  sample: {
    id: "task",
    label: "task.ts",
    language: "ts",
    code: `import fs from "fs";
import { batch } from "./batch.json";

const sum = batch.reduce((s: number, t) => s + t.amount, 0);
const odd = batch.filter((t) => t.amount > 2 * (sum / batch.length));

fs.writeFileSync("/report.txt", odd.map((t) => t.id).join("\\n"));
console.log(\`\${batch.length} checked, \${odd.length} unusual\`);`,
    output: [
      {
        text: "$ GocciaRunner task.ts --copy batch.json --diff=unified",
        tone: "dimmed",
      },
      { text: "4 checked, 1 unusual" },
      { text: "--- /report.txt", tone: "dimmed" },
      { text: "+++ /report.txt", tone: "dimmed" },
      { text: "@@ sandbox file changed @@", tone: "dimmed" },
      { text: "+t-103", tone: "passed" },
    ],
  } satisfies CodeSample,
} as const;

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

export const INSTALL_TITLE = "Install it";

export type InstallMethod = CodeSample & { text: string };

export function installMethods(release: ReleaseInfo | null): InstallMethod[] {
  const version = release?.tagName.replace(/^v/, "");
  return [
    {
      id: "unix",
      label: "macOS and Linux",
      language: "bash",
      code: QUICK_INSTALL_COMMANDS.macos,
      text: "Installs the runner, the test runner and the interactive prompt.",
    },
    {
      id: "homebrew",
      label: "Homebrew",
      language: "bash",
      code: HOMEBREW_INSTALL_COMMAND,
      text: "For macOS and Linux. Homebrew also handles upgrades.",
    },
    {
      id: "windows",
      label: "Windows",
      language: "powershell",
      code: QUICK_INSTALL_COMMANDS.windows,
      text: "In PowerShell, on 64-bit and 32-bit Windows.",
    },
    ...(release && version
      ? [
          {
            id: "wasm",
            label: "WebAssembly",
            language: "bash" as const,
            code: `curl -L ${GITHUB_REPO_URL}/releases/download/${release.tagName}/gocciascript-${version}-wasm32-wasip1.tar.gz | tar xz
cd gocciascript-${version}-wasm32-wasip1`,
            text: "The runner and the test runner as modules for a WASI runtime, such as Wasmtime.",
            link: {
              href: "/webassembly#hosts",
              label: "How each host runs it",
            },
          },
        ]
      : []),
    {
      id: "pascal",
      label: "Pascal",
      language: "bash",
      code: SOURCE_BUILD_COMMANDS,
      text: "Your program compiles the engine from source. On macOS and Linux, these commands get the compiler and build the command-line tools. The embedding guide shows how to use the engine from Pascal.",
    },
  ];
}

export function versionText(release: ReleaseInfo | null): string {
  if (!release)
    return "Pin a version, and read the changelog before you upgrade.";
  const version = `Version ${release.tagName.replace(/^v/, "")}.`;
  return isPreStable(release)
    ? `${version} It is pre-1.0 and can still change, so pin a version.`
    : version;
}

export const ALL_DOWNLOADS = {
  href: GITHUB_RELEASES_URL,
  label: "All downloads",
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
