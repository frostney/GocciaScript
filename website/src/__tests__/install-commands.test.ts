import { describe, expect, test } from "bun:test";
import {
  HOMEBREW_INSTALL_COMMAND,
  QUICK_INSTALL_COMMANDS,
  runnerBinaryForRelease,
  SOURCE_BUILD_COMMANDS,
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
    expect(SOURCE_BUILD_COMMANDS).toContain(
      "git clone https://github.com/frostney/GocciaScript\ncd GocciaScript\n",
    );
    expect(SOURCE_BUILD_COMMANDS).toContain(
      "/fpc-toolchain/main/scripts/install.sh | sh -s -- --lock toolchain.lock\n",
    );
    expect(SOURCE_BUILD_COMMANDS).toContain(
      '\neval "$(fpc-toolchain env --lock toolchain.lock)"\n./build.pas ',
    );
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
