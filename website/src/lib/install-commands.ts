import { GITHUB_REPO_URL, versionOfTag } from "@/lib/github";
import type { System } from "@/lib/os";
import { CANONICAL_SITE_URL } from "@/lib/site-url";

// Resolved against the canonical URL rather than appended to it: the canonical
// URL ends in '/', and appending a second one printed `…dev//install`.
const installScriptUrl = (path: string) =>
  new URL(path, CANONICAL_SITE_URL).href;

const WINDOWS_X86_REQUIREMENT =
  "# 32-bit Windows needs a CPU with SSE2: a Pentium 4, Athlon 64 or later.";

const FPC_TOOLCHAIN_SCRIPTS =
  "https://raw.githubusercontent.com/frostney/fpc-toolchain/main/scripts";

const LWPT_SCRIPTS =
  "https://raw.githubusercontent.com/frostney/lwpt/main/scripts";

/** `toolchain.lock` in the repository names the compiler build, which lwpt
 *  finds on `PATH`. */
export const SOURCE_BUILD_COMMANDS = `git clone ${GITHUB_REPO_URL}
cd GocciaScript
curl -fsSL ${FPC_TOOLCHAIN_SCRIPTS}/install.sh | sh -s -- --lock toolchain.lock --default
curl -fsSL ${LWPT_SCRIPTS}/install.sh | INSTALL_DIR="$HOME/.local/bin" sh
export PATH="$HOME/.local/bin:$HOME/.local/share/fpc-toolchains/bin:$PATH"
lwpt build --mode release runner testrunner repl
./build/GocciaRunner --help`;

export const SOURCE_BUILD_COMMANDS_WINDOWS = `git clone ${GITHUB_REPO_URL}
cd GocciaScript
& ([scriptblock]::Create((irm ${FPC_TOOLCHAIN_SCRIPTS}/install.ps1))) -Lock toolchain.lock
$env:PATH = "$(Resolve-Path $env:LOCALAPPDATA\\fpc-toolchains\\toolchains\\3.3.1\\bin\\*-win64);$env:PATH"
irm ${LWPT_SCRIPTS}/install.ps1 | iex
$env:PATH = "$env:USERPROFILE\\bin;$env:PATH"
lwpt build --mode release runner testrunner repl
.\\build\\GocciaRunner.exe --help`;

export const SYSTEM_LABELS = {
  unix: "macOS and Linux",
  windows: "Windows",
} as const satisfies Record<System, string>;

/** Each way to install with one command. A page adds what it says of it. */
export const INSTALL_WAYS = {
  unix: {
    id: "unix",
    label: SYSTEM_LABELS.unix,
    language: "bash",
    code: `curl -fsSL ${installScriptUrl("/install")} | sh`,
  },
  homebrew: {
    id: "homebrew",
    label: "Homebrew",
    language: "bash",
    code: "brew install frostney/tap/gocciascript",
  },
  windows: {
    id: "windows",
    label: SYSTEM_LABELS.windows,
    language: "powershell",
    // The installer picks the x86 build on 32-bit Windows; the comment travels
    // with the command to every page that shows it.
    code: `${WINDOWS_X86_REQUIREMENT}\nirm ${installScriptUrl("/install.ps1")} | iex`,
  },
} as const;

/** The engine as WebAssembly, for JavaScript hosts. */
export const NPM_INSTALL = "npm install gocciascript";

/** The same command for one version and another directory. */
export const pinnedInstallCommands = (version: string) => ({
  unix: `curl -fsSL ${installScriptUrl("/install")} |
  GOCCIA_VERSION=${version} INSTALL_DIR=~/bin sh`,
  windows: `$env:GOCCIA_VERSION = "${version}"
$env:GOCCIA_INSTALL_DIR = "$HOME\\goccia"
irm ${installScriptUrl("/install.ps1")} | iex`,
});

/** Gets the WebAssembly modules of a release into a directory of its name. In
 *  PowerShell, `curl` can be another program, and a pipe can change the bytes
 *  of an archive. */
export function wasmDownload(tag: string) {
  const directory = `gocciascript-${versionOfTag(tag)}-wasm32-wasip1`;
  const url = `${GITHUB_REPO_URL}/releases/download/${tag}/${directory}.tar.gz`;
  return {
    directory,
    url,
    commands: {
      unix: `curl -L ${url} | tar xz`,
      windows: `curl.exe -LO ${url}\ntar xzf ${directory}.tar.gz`,
    } satisfies Record<System, string>,
  };
}
