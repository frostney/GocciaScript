import { GITHUB_REPO_URL, parseSemverTag } from "@/lib/github";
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

export const FPC_TOOLCHAIN_INSTALL_URL =
  "https://github.com/frostney/fpc-toolchain#install-locally";

export const HOMEBREW_INSTALL_COMMAND =
  "brew install frostney/tap/gocciascript";

/** The engine as WebAssembly, for JavaScript hosts. */
export const NPM_INSTALL = "npm install gocciascript";

/** The runner binary a release archive carries. 0.14 renamed
 *  `GocciaScriptLoader` to `GocciaRunner`; the install page renders
 *  commands for the latest release, which may still predate the rename.
 *  Tags that are not semver (the rolling `nightly`) and the `v0.0.0`
 *  placeholder use the current name. */
export function runnerBinaryForRelease(tag: string): string {
  const semver = parseSemverTag(tag);
  if (semver && semver.major === 0 && semver.minor > 0 && semver.minor < 14) {
    return "GocciaScriptLoader";
  }
  return "GocciaRunner";
}
