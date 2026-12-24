#!/usr/bin/env node
/**
 * `npx gocciascript`: GocciaRunner on Node's own WASI host, so on the real
 * files, with the runner's own options.
 */

import {
  closeSync,
  mkdtempSync,
  opendirSync,
  openSync,
  readdirSync,
  readFileSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { join, sep } from "node:path";
import {
  createFetchDevice,
  FETCH_DEVICE_DIRECTORY,
} from "../../../scripts/lib/wasi-fetch-device.js";
import { enableWasmExceptions } from "./node-exceptions";
import { ICU_DATA_DIRECTORY } from "./wasi-shim";

const HELP = `gocciascript ${PACKAGE_VERSION}: GocciaRunner as WebAssembly, on Node.

Usage: gocciascript <file|directory|-> [options]
       gocciascript -e <code> [options]
       gocciascript < script.ts

The options are GocciaRunner's:
`;

/** One directory the user may not open, such as `/root`, would fail them all. */
function canOpenDirectory(path: string): boolean {
  try {
    opendirSync(path).closeSync();
    return true;
  } catch {
    return false;
  }
}

/** The host's directories by the names the module sees. The first is its
 *  current one. The others are those at the top of the file system, as a
 *  module cannot use one shared as "/" itself
 *  (https://github.com/frostney/GocciaScript/issues/3281). */
function hostDirectories(): Record<string, string> {
  const cwd = process.cwd();
  // Windows has no such directory: there the module sees the current one only.
  if (sep === "\\") return { "/work": cwd };
  const directories: Record<string, string> = { [cwd]: cwd };
  for (const name of readdirSync("/")) {
    const path = `/${name}`;
    if (path === cwd || path === "/dev" || path === "/proc") continue;
    if (canOpenDirectory(path)) directories[path] = path;
  }
  return directories;
}

/** Node warns that its WASI is experimental, and about nothing else here. */
function silenceWarnings(): void {
  process.removeAllListeners("warning");
  process.on("warning", (warning) => {
    if (warning.name !== "ExperimentalWarning") console.warn(warning.message);
  });
}

async function main(args: string[]): Promise<number> {
  silenceWarnings();
  try {
    enableWasmExceptions();
  } catch (error) {
    console.error((error as Error).message);
    return 1;
  }
  if (process.versions.bun && (args[0] ?? "-").match(/^-e?$/)) {
    console.error(
      "gocciascript: Bun's WASI gives a module no standard input; pass a file, or use Node",
    );
    return 2;
  }
  const { WASI } = await import("node:wasi");
  const scratch = mkdtempSync(join(tmpdir(), "gocciascript-"));
  const directories = hostDirectories();
  let stdin = 0;
  let device: ReturnType<typeof createFetchDevice> | undefined;
  try {
    if (args[0] === "-e") {
      if (args[1] === undefined) {
        console.error("gocciascript: -e needs code");
        return 2;
      }
      const source = join(scratch, "source");
      writeFileSync(source, args[1]);
      stdin = openSync(source, "r");
      args = ["-", ...args.slice(2)];
    }
    if (args[0] === "--version") {
      console.log(PACKAGE_VERSION);
      return 0;
    }
    if (args[0] === "--help") process.stdout.write(HELP);
    device = createFetchDevice({
      directoryFd: 3 + Object.keys(directories).length + 1,
    });
    const wasi = new WASI({
      version: "preview1",
      args: ["GocciaRunner", ...args],
      env: process.env,
      // The device's descriptor number says that its directory comes last.
      preopens: {
        ...directories,
        [ICU_DATA_DIRECTORY]: import.meta.dirname,
        [FETCH_DEVICE_DIRECTORY]: device.preopens[FETCH_DEVICE_DIRECTORY],
      },
      returnOnExit: true,
      stdin,
    });
    const module = await WebAssembly.compile(
      readFileSync(join(import.meta.dirname, "GocciaRunner.wasm")),
    );
    const instance = await WebAssembly.instantiate(
      module,
      device.wrap(
        // Bun's WASI has the functions only
        wasi.getImportObject?.() ?? {
          wasi_snapshot_preview1: wasi.wasiImport,
        },
      ) as WebAssembly.Imports,
    );
    device.setMemory(instance.exports.memory as WebAssembly.Memory);
    return wasi.start(instance);
  } finally {
    device?.close();
    if (stdin !== 0) closeSync(stdin);
    rmSync(scratch, { recursive: true, force: true });
  }
}

process.exitCode = await main(process.argv.slice(2));
