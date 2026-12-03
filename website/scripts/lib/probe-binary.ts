import { spawnSync } from "node:child_process";
import path from "node:path";

/** What running a vendored binary's usage text found. */
export type BinaryProbe = {
  /** Every long-option flag the usage text advertises, sorted. */
  flags: string[];
  /** Why the binary did not start, or `null` when it did: no probe exited
   *  cleanly or advertised a flag. A binary built against a newer glibc than
   *  the build machine's stops in the dynamic loader before `main`, with
   *  ``version `GLIBC_2.35' not found`` on stderr (#2574). */
  startFailure: string | null;
};

const PROBES: readonly string[][] = [["--help"], []];
const MAX_REASON_LINES = 3;

/** The first lines of a failed probe's output, or how it ended. */
function describeFailure(result: ReturnType<typeof spawnSync>): string {
  if (result.error) return result.error.message;
  const ending =
    result.signal !== null
      ? `signal ${result.signal}`
      : `exit ${result.status}`;
  const output = `${result.stderr ?? ""}\n${result.stdout ?? ""}`
    .split("\n")
    .map((line) => line.trim())
    .filter((line) => line !== "")
    .slice(0, MAX_REASON_LINES);
  return output.length > 0 ? `${ending}: ${output.join(" / ")}` : ending;
}

/** Spawn a binary in two probe modes — `--help` and no-args — and union
 *  every long-option flag advertised in the resulting usage text.
 *
 *  Pre-0.7.0 `TestRunner` doesn't recognize `--help` and prints a friendly
 *  usage banner only when run with no args; modern binaries respond to
 *  `--help` cleanly. Probing both modes catches the union without needing
 *  per-version awareness here.
 *
 *  The regex anchors on indented lines (`^\s+--name`) so flags mentioned
 *  inside descriptions ("Run with --help for usage", "implies --coverage")
 *  aren't mistaken for option entries.
 *
 *  A binary that advertises nothing and exits cleanly in neither mode did
 *  not start, and `startFailure` says why, from the `--help` probe. */
export function probeBinary(binaryPath: string): BinaryProbe {
  const flags = new Set<string>();
  let started = false;
  let firstFailure: string | null = null;
  for (const args of PROBES) {
    const result = spawnSync(binaryPath, args, {
      encoding: "utf8",
      timeout: 5_000,
      stdio: ["ignore", "pipe", "pipe"],
    });
    const text = `${result.stdout ?? ""}\n${result.stderr ?? ""}`;
    const re = /^\s+(--[a-z][a-z0-9-]*)/gm;
    let m: RegExpExecArray | null;
    // biome-ignore lint/suspicious/noAssignInExpressions: idiomatic exec loop
    while ((m = re.exec(text)) !== null) {
      flags.add(m[1]);
    }
    if (!result.error && result.status === 0) started = true;
    else firstFailure ??= describeFailure(result);
  }
  return {
    flags: Array.from(flags).sort(),
    startFailure: started || flags.size > 0 ? null : firstFailure,
  };
}

/** A vendored version's runner and test runner, as paths under `vendor/`. */
export type VendoredBinaries = { loader: string; testRunner: string };

/** The flags a version's runner and test runner advertise. */
export type VendoredFeatures = { loader: string[]; testRunner: string[] };

/** Each entry with the flags its binaries advertise on this machine, in place
 *  of any an earlier build recorded: whether a binary starts depends on the
 *  machine as well as the binary, so every entry is probed on every build,
 *  whatever path vendored it (a fresh download, a cache hit, or the cached
 *  nightly a failed fetch falls back to). A binary that cannot start
 *  advertises nothing, so the playground leaves its version out
 *  (`isPublicExecutionSafe`), and `warn` says which binary and why (#2574). */
export function probeVendoredEntries<
  T extends { tag: string; binaries: VendoredBinaries },
>(
  entries: readonly T[],
  vendorDir: string,
  warn: (message: string) => void,
): (T & { features: VendoredFeatures })[] {
  return entries.map((entry) => {
    const features: VendoredFeatures = { loader: [], testRunner: [] };
    for (const kind of ["loader", "testRunner"] as const) {
      const file = entry.binaries[kind];
      const probe = probeBinary(path.join(vendorDir, file));
      features[kind] = probe.flags;
      if (probe.startFailure) {
        warn(
          `${entry.tag}: vendor/${file} cannot start on this build machine (${probe.startFailure}); the playground leaves ${entry.tag} out`,
        );
      }
    }
    return { ...entry, features };
  });
}
