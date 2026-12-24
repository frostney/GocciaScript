import { describe, expect, test } from "bun:test";
import {
  HOMEBREW_INSTALL_COMMAND,
  QUICK_INSTALL_COMMANDS,
  runnerBinaryForRelease,
  SOURCE_BUILD_COMMANDS,
  SOURCE_BUILD_COMMANDS_WINDOWS,
} from "@/lib/install-commands";

describe("install commands", () => {
  test("keeps the install script as the default on Unix platforms", () => {
    expect(QUICK_INSTALL_COMMANDS.macos).toBe(
      "curl -fsSL https://www.gocciascript.dev/install | sh",
    );
    expect(QUICK_INSTALL_COMMANDS.linux).toBe(
      "curl -fsSL https://www.gocciascript.dev/install | sh",
    );
  });

  test("points Windows at the PowerShell install script", () => {
    expect(QUICK_INSTALL_COMMANDS.windows).toBe(
      "# 32-bit Windows needs a CPU with SSE2: a Pentium 4, Athlon 64 or later.\nirm https://www.gocciascript.dev/install.ps1 | iex",
    );
  });

  test("exposes the maintained Homebrew tap as a separate option", () => {
    expect(HOMEBREW_INSTALL_COMMAND).toBe(
      "brew install frostney/tap/gocciascript",
    );
  });

  test("builds from source with the compiler toolchain.lock pins", () => {
    expect(SOURCE_BUILD_COMMANDS.split("\n")).toEqual([
      "git clone https://github.com/frostney/GocciaScript",
      "cd GocciaScript",
      "curl -fsSL https://raw.githubusercontent.com/frostney/fpc-toolchain/main/scripts/install.sh | sh -s -- --lock toolchain.lock --default",
      'export PATH="$HOME/.local/share/fpc-toolchains/bin:$PATH"',
      "./build.pas runner testrunner repl",
      "./build/GocciaRunner --help",
    ]);
    expect(SOURCE_BUILD_COMMANDS_WINDOWS.split("\n")).toEqual([
      "git clone https://github.com/frostney/GocciaScript",
      "cd GocciaScript",
      "& ([scriptblock]::Create((irm https://raw.githubusercontent.com/frostney/fpc-toolchain/main/scripts/install.ps1))) -Lock toolchain.lock",
      '$env:PATH = "$(Resolve-Path $env:LOCALAPPDATA\\fpc-toolchains\\toolchains\\3.3.1\\bin\\*-win64);$env:PATH"',
      '$env:INSTANTFPCOPTIONS = "-Fu./source/shared"',
      "instantfpc build.pas runner testrunner repl",
      ".\\build\\GocciaRunner.exe --help",
    ]);
  });

  test("names the runner each release archive carries", () => {
    expect(runnerBinaryForRelease("v0.13.2")).toBe("GocciaScriptLoader");
    expect(runnerBinaryForRelease("0.7.0")).toBe("GocciaScriptLoader");
    expect(runnerBinaryForRelease("v0.14.0")).toBe("GocciaRunner");
    expect(runnerBinaryForRelease("v1.0.0")).toBe("GocciaRunner");
    expect(runnerBinaryForRelease("nightly")).toBe("GocciaRunner");
    expect(runnerBinaryForRelease("v0.0.0")).toBe("GocciaRunner");
  });
});
