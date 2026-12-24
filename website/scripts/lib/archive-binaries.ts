import { existsSync } from "node:fs";
import { chmod, copyFile, rename, rm } from "node:fs/promises";
import path from "node:path";

/** Runner names across releases, newest first: `GocciaRunner` from 0.14,
 *  `GocciaScriptLoader` from 0.7 (PR #333 added the `Goccia` prefix), and
 *  `ScriptLoader` before that. */
export const RUNNER_BINARY_NAMES = [
  "GocciaRunner",
  "GocciaScriptLoader",
  "ScriptLoader",
] as const;

/** Test runner names across releases, newest first. */
export const TEST_RUNNER_BINARY_NAMES = [
  "GocciaTestRunner",
  "TestRunner",
] as const;

export type ArchiveBinaryNames = { loader: string; testRunner: string };

function firstPresent(
  archiveRoot: string,
  candidates: readonly string[],
  exe: string,
  exists: (file: string) => boolean,
): string | null {
  for (const name of candidates) {
    const file = `${name}${exe}`;
    if (exists(path.join(archiveRoot, file))) return file;
  }
  return null;
}

/** Find the runner and test runner in an extracted release archive.
 *
 *  The names changed twice, and the nightly tag says nothing about which
 *  release line it follows, so the archive itself is the source of truth:
 *  probe for each known name, newest first. The manifest records whichever
 *  name was found, so the API needs no per-version awareness. */
export function resolveArchiveBinaryNames(
  archiveRoot: string,
  isWindows: boolean,
  exists: (file: string) => boolean = existsSync,
): ArchiveBinaryNames {
  const exe = isWindows ? ".exe" : "";
  const loader = firstPresent(archiveRoot, RUNNER_BINARY_NAMES, exe, exists);
  const testRunner = firstPresent(
    archiveRoot,
    TEST_RUNNER_BINARY_NAMES,
    exe,
    exists,
  );
  const missing: string[] = [];
  if (!loader) missing.push(RUNNER_BINARY_NAMES.join(" / "));
  if (!testRunner) missing.push(TEST_RUNNER_BINARY_NAMES.join(" / "));
  if (!loader || !testRunner) {
    throw new Error(
      `expected binary missing in archive ${archiveRoot}: ${missing.join(", ")}`,
    );
  }
  return { loader, testRunner };
}

/** A step that failed after it had replaced some of a version's binaries:
 *  the directory no longer holds one release's pair, so no manifest entry
 *  made before describes it. */
export class BinaryPairChangedError extends Error {
  constructor(message: string) {
    super(message);
    this.name = "BinaryPairChangedError";
  }
}

/** Copy an archive's two binaries into `versionDir` under their archive-side
 *  names, so the manifest's recorded paths match what is on disk. Each is
 *  copied beside its final name first, and the two are renamed into place
 *  only once both copies are whole: a copy that fails leaves the pair vendored
 *  before as it was. The nightly can be vendored twice in one build (#3134),
 *  and the first pass's manifest entry must go on describing the files on
 *  disk. A rename that fails after another went through throws
 *  `BinaryPairChangedError`. */
export async function placeArchiveBinaries(
  archiveRoot: string,
  versionDir: string,
  names: ArchiveBinaryNames,
  isWindows: boolean,
): Promise<void> {
  const files = [...new Set([names.loader, names.testRunner])].map((name) => ({
    src: path.join(archiveRoot, name),
    incoming: path.join(versionDir, `${name}.incoming`),
    dest: path.join(versionDir, name),
  }));
  let placed = 0;
  try {
    for (const file of files) {
      await rm(file.incoming, { force: true });
      // `rename()` out of `tmpdir()` fails with EXDEV when that is on another
      // mount, common on CI workers, so the bytes are copied into the
      // version's own directory and renamed there.
      await copyFile(file.src, file.incoming);
      if (!isWindows) {
        // Defensive: tar/unzip should preserve POSIX modes, but a permissive
        // 0o755 ensures the function can `execve` the binary.
        await chmod(file.incoming, 0o755);
      }
    }
    for (const file of files) {
      await rename(file.incoming, file.dest);
      placed++;
    }
  } catch (err) {
    for (const file of files) {
      await rm(file.incoming, { force: true }).catch(() => undefined);
    }
    if (placed > 0) {
      throw new BinaryPairChangedError(
        `${placed} of ${files.length} binaries in ${versionDir} were replaced before this failed, so it no longer holds one release's pair: ${(err as Error).message}`,
      );
    }
    throw err;
  }
}
