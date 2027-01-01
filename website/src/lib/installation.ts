import {
  GITHUB_RELEASES_URL,
  GITHUB_REPO_URL,
  type ReleaseInfo,
  versionOfTag,
} from "@/lib/github";
import type { CodeSample, OutputLine } from "@/lib/home";
import {
  INSTALL_WAYS,
  pinnedInstallCommands,
  SOURCE_BUILD_COMMANDS,
  SOURCE_BUILD_COMMANDS_WINDOWS,
  SYSTEM_LABELS,
  wasmDownload,
} from "@/lib/install-commands";
import type { System } from "@/lib/os";

// The words and the code of the Installation page, shared by the page and its
// Markdown alternate. The outputs are those of a real run, with the version of
// the latest release in them. That of the Windows script was printed by
// PowerShell on another system, with a Windows user's directory put in.

export const INSTALLATION_TITLE = "Install GocciaScript";
export const INSTALLATION_INTRO =
  "One command installs the runner, the test runner and the interactive prompt. You don't need Node.js.";
export const INSTALLATION_DESCRIPTION =
  "Install GocciaScript with one command on macOS, Linux or Windows, download a release, or build it from source.";

/** A way to install, for one system. */
export type InstallWay = CodeSample & {
  system: System;
  text: string;
};

/** Where a version goes, in a site that was built with no release's engine, such
 *  as a checkout. */
const EXAMPLE_VERSION = "x.y.z";
const tagOf = (release: ReleaseInfo | null) =>
  release?.tagName ?? EXAMPLE_VERSION;

export function installWays(release: ReleaseInfo | null): InstallWay[] {
  const version = versionOfTag(tagOf(release));
  return [
    {
      ...INSTALL_WAYS.unix,
      system: "unix",
      text: "[The script](/install) picks the build for your computer and puts the programs in `/usr/local/bin`. It only uses `sudo` when it can't write there. Run it again to upgrade.",
      output: [
        { text: `Downloading gocciascript-${version}-macos-arm64.zip` },
        { text: `GocciaScript ${version} installed to /usr/local/bin` },
      ],
    },
    {
      ...INSTALL_WAYS.homebrew,
      system: "unix",
      text: "This works on macOS and Linux. [The formula](https://github.com/frostney/homebrew-tap) also installs the bundler and the benchmark runner, and `brew upgrade` gets you the next release.",
    },
    {
      ...INSTALL_WAYS.windows,
      system: "windows",
      text: "Run this in PowerShell. [The script](/install.ps1) puts the programs in your user's `bin` directory and adds it to your `PATH`. Run it again to upgrade.",
      output: [
        { text: `Downloading gocciascript-${version}-windows-x64.zip` },
        {
          text: "Added C:\\Users\\you\\bin to user PATH (open a new shell to pick it up).",
        },
        {
          text: `GocciaScript ${version} installed to C:\\Users\\you\\bin`,
        },
      ],
    },
  ];
}

/** The way on show: the one chosen last, unless the page has changed to a
 *  system it is not for since. */
export const shownWay = (
  ways: readonly InstallWay[],
  chosen: string | null,
  system: System,
): InstallWay =>
  ways.find((way) => way.id === chosen && way.system === system) ??
  ways.find((way) => way.system === system) ??
  ways[0];

/** What hello.ts prints, and how long the runner says it took. */
const helloOutput = (times: string): OutputLine[] => [
  { text: "Hello from GocciaScript" },
  { text: "Running script (bytecode): hello.ts", tone: "dimmed" },
  {
    text: `  Lex: (in Compile) | Parse: (in Compile) | Compile: ${times}`,
    tone: "dimmed",
  },
];

export const FIRST_RUN = {
  title: "Run your first file",
  programs: [
    {
      name: "GocciaRunner",
      text: "runs a `.js`, `.ts`, `.jsx` or `.tsx` file.",
    },
    { name: "GocciaTestRunner", text: "runs your tests." },
    { name: "GocciaREPL", text: "runs each line as you type it." },
  ],
  more: "If you're new to it, the tutorial starts with [your first program](/docs/tutorial).",
  sample: {
    id: "hello",
    label: "hello.ts",
    language: "ts",
    code: `const name: string = "GocciaScript";
console.log(\`Hello from \${name}\`);`,
    output: [
      { text: "$ GocciaRunner hello.ts", tone: "dimmed" },
      ...helloOutput("348.67µs | Execute: 177.38µs | Total: 12.57ms"),
    ],
  },
} as const;

/** Commands that differ between the systems. */
export type SystemSample = CodeSample & { id: System };

const perSystem = (
  code: Record<System, string>,
  output?: CodeSample["output"],
): SystemSample[] => [
  {
    id: "unix",
    label: SYSTEM_LABELS.unix,
    language: "bash",
    code: code.unix,
    output,
  },
  {
    id: "windows",
    label: SYSTEM_LABELS.windows,
    language: "powershell",
    code: code.windows,
    output,
  },
];

export const PIN = {
  title: "Stay on one version",
  text: `Options can change between releases, so name the version you tested, especially in CI. You can also choose the directory. The changelog says [what changed in each release](${GITHUB_REPO_URL}/blob/main/CHANGELOG.md).`,
  samples: (release: ReleaseInfo | null) =>
    perSystem(pinnedInstallCommands(tagOf(release))),
} as const;

const ARCHIVE_GUIDE = "/docs/installation#install-from-an-archive";
export const DOWNLOADS = {
  title: "Download it yourself",
  text: `The archive for your system has all of GocciaScript's command-line tools, its tests and its examples. The docs explain [how to install from an archive](${ARCHIVE_GUIDE}), and GitHub has [all releases and the nightly build](${GITHUB_RELEASES_URL}).`,
} as const;

/** The archives of a release, by the end of their names. */
const ARCHIVES = [
  {
    system: "macOS",
    text: `macOS won't start a program that a browser downloaded until you allow it. The docs explain [how to allow it](/docs/installation#when-a-browser-downloaded-it-on-macos).`,
    builds: [
      ["macos-arm64", "Apple silicon"],
      ["macos-x64", "Intel"],
    ],
  },
  {
    system: "Linux",
    text: "It needs glibc 2.29 or later on x64, and 2.17 or later on ARM64. It doesn't run on Alpine.",
    builds: [
      ["linux-x64", "x64"],
      ["linux-arm64", "ARM64"],
    ],
  },
  {
    system: "Windows",
    text: "The 32-bit build needs a processor with SSE2.",
    builds: [
      ["windows-x64", "64-bit"],
      ["windows-x86", "32-bit"],
    ],
  },
  {
    system: "WebAssembly",
    text: "The archive has the runner and the test runner as modules for a WASI runtime.",
    builds: [["wasm32-wasip1", "WASI module"]],
  },
] as const;

export type Download = { label: string; url: string; size: string };

/** The files of a release for each system. One it does not have is left out. */
export function downloads(release: ReleaseInfo | null) {
  return ARCHIVES.map(({ system, text, builds }) => ({
    system,
    text,
    builds: builds.flatMap(([build, label]): Download[] => {
      const asset = release?.assets.find(
        ({ name }) =>
          name.startsWith("gocciascript-") && name.includes(`-${build}.`),
      );
      return asset
        ? [{ label, url: asset.url, size: megabytes(asset.bytes) }]
        : [];
    }),
  })).filter(({ builds }) => builds.length > 0);
}
const megabytes = (bytes: number) => `${Math.round(bytes / 1_000_000)} MB`;

export const WASM = {
  title: "Run it as WebAssembly",
  text: "The runner is also a WebAssembly module, and it can only reach the directories you give it. This is how you run it with Wasmtime 47 or later. It also works in [other runtimes](/webassembly#hosts).",
  npm: "In a Node, Bun or browser program, install the npm package instead. The [WebAssembly page](/webassembly) shows how to use it.",
  samples: (release: ReleaseInfo | null) => {
    const { commands, directory } = wasmDownload(tagOf(release));
    const run = `wasmtime run --dir . ${directory}/GocciaRunner.wasm hello.ts`;
    return perSystem(
      {
        unix: `${commands.unix}\n${run}`,
        windows: `${commands.windows}\n${run}`,
      },
      helloOutput("73.08µs | Execute: 332.67µs | Total: 2.73ms"),
    );
  },
} as const;

export const SOURCE = {
  title: "Build it from source",
  text: "You need Git, and on Linux also GCC and `xz`. The commands install the Free Pascal compiler that GocciaScript is built with, next to any other version you have. The one from a package manager is too old. You'll find the programs in the `build` directory. The docs list [all targets and build modes](/docs/build-system).",
  samples: perSystem({
    unix: SOURCE_BUILD_COMMANDS,
    windows: SOURCE_BUILD_COMMANDS_WINDOWS,
  }),
} as const;
