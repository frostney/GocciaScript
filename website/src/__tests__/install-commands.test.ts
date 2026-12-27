import { describe, expect, test } from "bun:test";
import {
  INSTALL_WAYS,
  SOURCE_BUILD_COMMANDS,
  SOURCE_BUILD_COMMANDS_WINDOWS,
} from "@/lib/install-commands";

describe("install commands", () => {
  test("keeps the install script as the default on Unix platforms", () => {
    expect(INSTALL_WAYS.unix.code).toBe(
      "curl -fsSL https://www.gocciascript.dev/install | sh",
    );
  });

  test("points Windows at the PowerShell install script", () => {
    expect(INSTALL_WAYS.windows.code).toBe(
      "# 32-bit Windows needs a CPU with SSE2: a Pentium 4, Athlon 64 or later.\nirm https://www.gocciascript.dev/install.ps1 | iex",
      '$env:PATH = "$env:USERPROFILE\\bin;$env:PATH"',
    );
  });

  test("exposes the maintained Homebrew tap as a separate option", () => {
    expect(INSTALL_WAYS.homebrew.code).toBe(
      "brew install frostney/tap/gocciascript",
    );
  });

  test("builds from source with the compiler toolchain.lock pins", () => {
    expect(SOURCE_BUILD_COMMANDS.split("\n")).toEqual([
      "git clone https://github.com/frostney/GocciaScript",
      "cd GocciaScript",
      "curl -fsSL https://raw.githubusercontent.com/frostney/fpc-toolchain/main/scripts/install.sh | sh -s -- --lock toolchain.lock --default",
      'export PATH="$HOME/.local/share/fpc-toolchains/bin:$PATH"',
      'curl -fsSL https://raw.githubusercontent.com/frostney/lwpt/main/scripts/install.sh | INSTALL_DIR="$HOME/.local/bin" sh',
      'export PATH="$HOME/.local/bin:$PATH"',
      "lwpt build --mode release runner testrunner repl",
      "./build/GocciaRunner --help",
    ]);
    expect(SOURCE_BUILD_COMMANDS_WINDOWS.split("\n")).toEqual([
      "git clone https://github.com/frostney/GocciaScript",
      "cd GocciaScript",
      "& ([scriptblock]::Create((irm https://raw.githubusercontent.com/frostney/fpc-toolchain/main/scripts/install.ps1))) -Lock toolchain.lock",
      '$env:PATH = "$(Resolve-Path $env:LOCALAPPDATA\\fpc-toolchains\\toolchains\\3.3.1\\bin\\*-win64);$env:PATH"',
      "irm https://raw.githubusercontent.com/frostney/lwpt/main/scripts/install.ps1 | iex",
      '$env:PATH = "$env:USERPROFILE\\bin;$env:PATH"',
      "lwpt build --mode release runner testrunner repl",
      ".\\build\\GocciaRunner.exe --help",
    ]);
  });
});
