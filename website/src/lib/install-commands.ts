import { GITHUB_REPO_URL, versionOfTag } from "@/lib/github";
import type { System } from "@/lib/os";
import { CANONICAL_SITE_URL } from "@/lib/site-url";

// Resolved against the canonical URL rather than appended to it: the canonical
// URL ends in '/', and appending a second one printed `…dev//install`.
const installScriptUrl = (path: string) =>
  new URL(path, CANONICAL_SITE_URL).href;

const UNIX_INSTALL_COMMAND = `curl -fsSL ${installScriptUrl("/install")} | sh`;

const WINDOWS_X86_REQUIREMENT =
  "# 32-bit Windows needs a CPU with SSE2: a Pentium 4, Athlon 64 or later.";

export const QUICK_INSTALL_COMMANDS = {
  macos: UNIX_INSTALL_COMMAND,
  linux: UNIX_INSTALL_COMMAND,
  // The installer picks the x86 build on 32-bit Windows; the comment travels
  // with the command to every page that shows it.
  windows: `${WINDOWS_X86_REQUIREMENT}\nirm ${installScriptUrl("/install.ps1")} | iex`,
} as const;

const FPC_TOOLCHAIN_SCRIPTS =
  "https://raw.githubusercontent.com/frostney/fpc-toolchain/main/scripts";

/** `toolchain.lock` in the repository names the compiler build, and `build.pas`
 *  runs with that build's `instantfpc`. */
export const SOURCE_BUILD_COMMANDS = `git clone ${GITHUB_REPO_URL}
cd GocciaScript
curl -fsSL ${FPC_TOOLCHAIN_SCRIPTS}/install.sh | sh -s -- --lock toolchain.lock --default
export PATH="$HOME/.local/share/fpc-toolchains/bin:$PATH"
./build.pas runner testrunner repl
./build/GocciaRunner --help`;

/** PowerShell does not read the first line of `build.pas`, which holds the
 *  option in `INSTANTFPCOPTIONS`; on Windows, `instantfpc` hands `build.pas`
 *  wrong arguments when it gets the option itself. */
export const SOURCE_BUILD_COMMANDS_WINDOWS = `git clone ${GITHUB_REPO_URL}
cd GocciaScript
& ([scriptblock]::Create((irm ${FPC_TOOLCHAIN_SCRIPTS}/install.ps1))) -Lock toolchain.lock
$env:PATH = "$(Resolve-Path $env:LOCALAPPDATA\\fpc-toolchains\\toolchains\\3.3.1\\bin\\*-win64);$env:PATH"
$env:INSTANTFPCOPTIONS = "-Fu./source/shared"
instantfpc build.pas runner testrunner repl
.\\build\\GocciaRunner.exe --help`;

export const HOMEBREW_INSTALL_COMMAND =
  "brew install frostney/tap/gocciascript";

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
    code: QUICK_INSTALL_COMMANDS.macos,
  },
  homebrew: {
    id: "homebrew",
    label: "Homebrew",
    language: "bash",
    code: HOMEBREW_INSTALL_COMMAND,
  },
  windows: {
    id: "windows",
    label: SYSTEM_LABELS.windows,
    language: "powershell",
    code: QUICK_INSTALL_COMMANDS.windows,
  },
} as const;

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
    commands: {
      unix: `curl -L ${url} | tar xz`,
      windows: `curl.exe -LO ${url}\ntar xzf ${directory}.tar.gz`,
    } satisfies Record<System, string>,
  };
}
