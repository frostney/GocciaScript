import { afterAll, describe, expect, test } from "bun:test";
import { mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import {
  probeBinary,
  probeVendoredEntries,
} from "../../scripts/lib/probe-binary";

const root = mkdtempSync(join(tmpdir(), "probe-binary-"));
afterAll(() => rmSync(root, { recursive: true, force: true }));

/** A stand-in binary: a shell script with the given body. */
function fakeBinary(name: string, body: string, mode = 0o755): string {
  const file = join(root, name);
  writeFileSync(file, `#!/bin/sh\n${body}\n`, { mode });
  return file;
}

describe("probeBinary", () => {
  test("collects the flags a binary's --help advertises", () => {
    const binary = fakeBinary(
      "modern",
      'echo "Usage: GocciaRunner [options]"; echo "  --deny-read  refuse reads"; echo "  --asi"; exit 0',
    );
    expect(probeBinary(binary)).toEqual({
      flags: ["--asi", "--deny-read"],
      startFailure: null,
    });
  });

  test("takes the flags an old binary prints only without arguments", () => {
    const binary = fakeBinary(
      "old",
      'if [ "$1" = --help ]; then echo "unknown option --help" >&2; exit 1; fi; echo "  --asi"; exit 1',
    );
    expect(probeBinary(binary)).toEqual({
      flags: ["--asi"],
      startFailure: null,
    });
  });

  test("a binary that runs cleanly but advertises nothing has started", () => {
    const binary = fakeBinary("quiet", "exit 0");
    expect(probeBinary(binary)).toEqual({ flags: [], startFailure: null });
  });

  test("reports the loader's error for a binary that needs a newer glibc", () => {
    // what glibc's dynamic loader prints and exits with before main (#2574)
    const binary = fakeBinary(
      "needs-glibc-2.35",
      'echo "GocciaRunner: /lib64/libm.so.6: version \\`GLIBC_2.35\' not found (required by GocciaRunner)" >&2; exit 1',
    );
    const probe = probeBinary(binary);
    expect(probe.flags).toEqual([]);
    expect(probe.startFailure).toBe(
      "exit 1: GocciaRunner: /lib64/libm.so.6: version `GLIBC_2.35' not found (required by GocciaRunner)",
    );
  });

  test("reports a binary that cannot be executed at all", () => {
    const binary = fakeBinary("not-executable", "exit 0", 0o644);
    expect(probeBinary(binary).startFailure).toContain("EACCES");
    expect(probeBinary(join(root, "missing")).startFailure).toContain("ENOENT");
  });

  test("reports a binary that a signal stops", () => {
    const binary = fakeBinary("crashes", "kill -SEGV $$");
    expect(probeBinary(binary).startFailure).toBe("signal SIGSEGV");
  });
});

describe("probeVendoredEntries", () => {
  test("replaces the flags an earlier build recorded with this machine's", () => {
    fakeBinary("good-runner", 'echo "  --deny-read"; echo "  --asi"; exit 0');
    fakeBinary("good-tests", 'echo "  --deny-read"; exit 0');
    // cached from a build machine where it started; it cannot start here
    fakeBinary(
      "stale-runner",
      'echo "stale-runner: /lib64/libm.so.6: version \\`GLIBC_2.35\' not found (required by stale-runner)" >&2; exit 1',
    );
    const warnings: string[] = [];
    const entries = probeVendoredEntries(
      [
        {
          tag: "0.17.0",
          binaries: { loader: "good-runner", testRunner: "good-tests" },
        },
        {
          tag: "nightly",
          binaries: { loader: "stale-runner", testRunner: "good-tests" },
          features: { loader: ["--deny-read"], testRunner: ["--deny-read"] },
        },
      ],
      root,
      (message) => warnings.push(message),
    );
    expect(entries.map((entry) => entry.features)).toEqual([
      { loader: ["--asi", "--deny-read"], testRunner: ["--deny-read"] },
      { loader: [], testRunner: ["--deny-read"] },
    ]);
    expect(warnings).toEqual([
      "nightly: vendor/stale-runner cannot start on this build machine (exit 1: stale-runner: /lib64/libm.so.6: version `GLIBC_2.35' not found (required by stale-runner)); the playground leaves nightly out",
    ]);
  });
});
