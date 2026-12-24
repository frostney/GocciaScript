import { afterAll, describe, expect, test } from "bun:test";
import {
  mkdirSync,
  mkdtempSync,
  readdirSync,
  readFileSync,
  rmSync,
  statSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import {
  BinaryPairChangedError,
  placeArchiveBinaries,
  resolveArchiveBinaryNames,
} from "../../scripts/lib/archive-binaries";

const root = mkdtempSync(join(tmpdir(), "archive-binaries-"));

afterAll(() => {
  rmSync(root, { recursive: true, force: true });
});

function archive(name: string, files: string[]): string {
  const dir = join(root, name);
  mkdirSync(dir, { recursive: true });
  for (const file of files) writeFileSync(join(dir, file), "");
  return dir;
}

describe("resolveArchiveBinaryNames", () => {
  test("finds GocciaRunner in a 0.14+ archive", () => {
    const dir = archive("runner", [
      "GocciaRunner",
      "GocciaTestRunner",
      "GocciaREPL",
    ]);
    expect(resolveArchiveBinaryNames(dir, false)).toEqual({
      loader: "GocciaRunner",
      testRunner: "GocciaTestRunner",
    });
  });

  test("falls back to GocciaScriptLoader in a 0.7-0.13 archive", () => {
    const dir = archive("script-loader", [
      "GocciaScriptLoader",
      "GocciaTestRunner",
    ]);
    expect(resolveArchiveBinaryNames(dir, false)).toEqual({
      loader: "GocciaScriptLoader",
      testRunner: "GocciaTestRunner",
    });
  });

  test("falls back to the unprefixed pre-0.7 names", () => {
    const dir = archive("legacy", ["ScriptLoader", "TestRunner"]);
    expect(resolveArchiveBinaryNames(dir, false)).toEqual({
      loader: "ScriptLoader",
      testRunner: "TestRunner",
    });
  });

  test("prefers GocciaRunner when an archive carries both runner names", () => {
    const dir = archive("both", [
      "GocciaScriptLoader",
      "GocciaRunner",
      "GocciaTestRunner",
    ]);
    expect(resolveArchiveBinaryNames(dir, false).loader).toBe("GocciaRunner");
  });

  test("probes the .exe names on Windows", () => {
    const dir = archive("windows", [
      "GocciaRunner.exe",
      "GocciaTestRunner.exe",
    ]);
    expect(resolveArchiveBinaryNames(dir, true)).toEqual({
      loader: "GocciaRunner.exe",
      testRunner: "GocciaTestRunner.exe",
    });
    expect(() => resolveArchiveBinaryNames(dir, false)).toThrow(
      /expected binary missing/,
    );
  });

  test("names every runner it looked for when none is present", () => {
    const dir = archive("no-runner", ["GocciaTestRunner"]);
    expect(() => resolveArchiveBinaryNames(dir, false)).toThrow(
      "GocciaRunner / GocciaScriptLoader / ScriptLoader",
    );
  });

  test("fails when the test runner is missing", () => {
    const dir = archive("no-test-runner", ["GocciaRunner"]);
    expect(() => resolveArchiveBinaryNames(dir, false)).toThrow(
      "GocciaTestRunner / TestRunner",
    );
  });
});

describe("placeArchiveBinaries", () => {
  const names = { loader: "GocciaRunner", testRunner: "GocciaTestRunner" };

  /** A directory under the test root holding `files` (name to content). */
  function dirWith(name: string, files: Record<string, string>): string {
    const dir = join(root, name);
    mkdirSync(dir, { recursive: true });
    for (const [file, content] of Object.entries(files)) {
      writeFileSync(join(dir, file), content);
    }
    return dir;
  }
  const read = (dir: string, file: string) =>
    readFileSync(join(dir, file), "utf8");

  test("places both binaries in an empty directory, executable", async () => {
    const from = dirWith("place-new-from", {
      GocciaRunner: "runner 2",
      GocciaTestRunner: "tests 2",
    });
    const to = dirWith("place-new-to", {});
    await placeArchiveBinaries(from, to, names, false);
    expect(readdirSync(to).sort()).toEqual([
      "GocciaRunner",
      "GocciaTestRunner",
    ]);
    expect(read(to, "GocciaRunner")).toBe("runner 2");
    expect(read(to, "GocciaTestRunner")).toBe("tests 2");
    if (process.platform !== "win32") {
      expect(statSync(join(to, "GocciaRunner")).mode & 0o777).toBe(0o755);
      expect(statSync(join(to, "GocciaTestRunner")).mode & 0o777).toBe(0o755);
    }
  });

  test("replaces the pair vendored before and leaves nothing else behind", async () => {
    const from = dirWith("place-over-from", {
      GocciaRunner: "runner 2",
      GocciaTestRunner: "tests 2",
    });
    const to = dirWith("place-over-to", {
      GocciaRunner: "runner 1",
      GocciaTestRunner: "tests 1",
      "GocciaRunner.incoming": "left by a build that was stopped",
    });
    await placeArchiveBinaries(from, to, names, false);
    expect(readdirSync(to).sort()).toEqual([
      "GocciaRunner",
      "GocciaTestRunner",
    ]);
    expect(read(to, "GocciaRunner")).toBe("runner 2");
    expect(read(to, "GocciaTestRunner")).toBe("tests 2");
  });

  test("a copy that fails leaves the pair vendored before as it was", async () => {
    // The archive lacks the test runner, so the second copy fails after the
    // first was made.
    const from = dirWith("place-copyfail-from", { GocciaRunner: "runner 2" });
    const to = dirWith("place-copyfail-to", {
      GocciaRunner: "runner 1",
      GocciaTestRunner: "tests 1",
    });
    const err = await placeArchiveBinaries(from, to, names, false).catch(
      (e: unknown) => e,
    );
    expect(err).toBeInstanceOf(Error);
    expect(err).not.toBeInstanceOf(BinaryPairChangedError);
    expect(readdirSync(to).sort()).toEqual([
      "GocciaRunner",
      "GocciaTestRunner",
    ]);
    expect(read(to, "GocciaRunner")).toBe("runner 1");
    expect(read(to, "GocciaTestRunner")).toBe("tests 1");
  });

  test("a rename that fails after the first went through says the pair changed", async () => {
    const from = dirWith("place-renamefail-from", {
      GocciaRunner: "runner 2",
      GocciaTestRunner: "tests 2",
    });
    // A directory that is not empty where the test runner belongs: the
    // second rename cannot replace it.
    const to = dirWith("place-renamefail-to", { GocciaRunner: "runner 1" });
    dirWith("place-renamefail-to/GocciaTestRunner", { keep: "" });
    const err = await placeArchiveBinaries(from, to, names, false).catch(
      (e: unknown) => e,
    );
    expect(err).toBeInstanceOf(BinaryPairChangedError);
    expect((err as Error).message).toStartWith(
      `1 of 2 binaries in ${to} were replaced before this failed, so it no longer holds one release's pair: `,
    );
    expect(read(to, "GocciaRunner")).toBe("runner 2");
    expect(readdirSync(to).sort()).toEqual([
      "GocciaRunner",
      "GocciaTestRunner",
    ]);
  });
});
