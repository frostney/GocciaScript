import { existsSync } from "node:fs";
import path from "node:path";
import type { VendorFeatureSet } from "@/lib/vendor-manifest";

/** Environment resolution and feature flags shared by end-to-end WebAssembly
 *  module tests (`wasm-runner.test.ts`, `examples.test.ts`). */
export const WASM_MODULES_DIR = process.env.GOCCIA_WASM_MODULES;
export const WASM_RUNNER_PATH =
  WASM_MODULES_DIR && path.join(WASM_MODULES_DIR, "GocciaRunner.wasm");
export const WASM_TEST_RUNNER_PATH =
  WASM_MODULES_DIR && path.join(WASM_MODULES_DIR, "GocciaTestRunner.wasm");
export const WASM_MODULES_AVAILABLE = Boolean(
  WASM_RUNNER_PATH &&
    WASM_TEST_RUNNER_PATH &&
    existsSync(WASM_RUNNER_PATH) &&
    existsSync(WASM_TEST_RUNNER_PATH),
);
export const WASM_ICU_DATA_PATH = process.env.GOCCIA_WASM_ICU_DATA;
export const WASM_ICU_DATA_AVAILABLE =
  WASM_MODULES_AVAILABLE &&
  Boolean(WASM_ICU_DATA_PATH && existsSync(WASM_ICU_DATA_PATH));

/** The flags a current build advertises, as the manifest records them. */
export const WASM_CURRENT_FEATURES: VendorFeatureSet = {
  loader: [
    "--allow-net",
    "--compat-asi",
    "--deny-read",
    "--ignore-config-permissions",
    "--max-instructions",
    "--max-memory",
    "--max-stack",
    "--output",
    "--timeout",
  ],
  testRunner: [
    "--allow-net",
    "--compat-asi",
    "--deny-read",
    "--ignore-config-permissions",
    "--max-instructions",
    "--max-memory",
    "--max-stack",
    "--no-progress",
    "--no-results",
    "--output",
    "--timeout",
  ],
};
