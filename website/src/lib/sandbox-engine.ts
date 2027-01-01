import {
  BrowserEngine,
  createWasmRunnerWorker,
  fetchDeployedBrowserEngine,
  type RunHooks,
  runWithRedeployRetry,
} from "@/lib/browser-engine";
import { WALL_CLOCK_LIMIT_MS } from "@/lib/engine-args";
import { browserCanRunModules } from "@/lib/playground-engine";
import type { RunOutput } from "@/lib/run-sample";
import { MAX_OUTPUT_BYTES } from "@/lib/runner-protocol";
import type {
  BrowserModule,
  SandboxRunRequest,
} from "@/lib/wasm-worker-protocol";
import { WASM_EXNREF_MIN_BROWSERS } from "../../../packages/gocciascript/src/wasm-capabilities";

/** The release the Sandbox and Examples pages run, and where its module is. */
export type SandboxEngine = {
  version: string;
  module: BrowserModule;
  /** What a browser downloads for the first run. */
  bytes?: number;
  /** GocciaTestRunner's module, for a page that runs tests. */
  testModule?: BrowserModule;
  testBytes?: number;
  /** ICU's data file, which a run downloads when it first uses `Intl`. */
  icuBytes?: number;
};

/** What a run printed, and the files of its directory when it ended. */
export type PageRunResult = RunOutput & {
  files?: Record<string, string>;
  /** The page ended it: it took too long or printed too much. */
  isStopped?: boolean;
};

/** Runs a request in this page, until `signal` aborts or the next run starts:
 *  a run that ends this way has no output. */
export type PageRunner = (
  engine: SandboxEngine,
  request: SandboxRunRequest,
  signal: AbortSignal,
  hooks?: RunHooks,
) => Promise<PageRunResult | null>;

/** A runner whose runs the page stops after `wallClockMs`. */
export function pageRunner(wallClockMs: number): PageRunner {
  /** Kept for the tab's life, so that a visitor who comes back to the page does
   *  not wait for the module again. */
  let engine: BrowserEngine | null = null;
  /** The run asked for last, by the signal that ends it. */
  let latest: AbortSignal | null = null;

  return async (
    { version, module, testModule },
    request,
    signal,
    hooks = {},
  ) => {
    if (!browserCanRunModules())
      throw new Error(
        `this browser cannot run the engine, which needs ${WASM_EXNREF_MIN_BROWSERS}`,
      );
    const isTest = request.program === "GocciaTestRunner";
    const program = isTest ? testModule : module;
    if (!program) throw new Error("this page has no `GocciaTestRunner`");
    if (signal.aborted) return null;
    engine ??= new BrowserEngine(createWasmRunnerWorker, { wallClockMs });
    const shared = engine;
    shared.stop();
    latest = signal;
    const isLatest = () => latest === signal && !signal.aborted;
    const stop = () => {
      if (latest === signal) shared.stop();
    };
    signal.addEventListener("abort", stop);
    try {
      const body = (await runWithRedeployRetry(shared, program, request, {
        ...hooks,
        currentModuleUrl: async () => {
          if (!isLatest()) return null;
          const deployed = await fetchDeployedBrowserEngine(version);
          // `stop()` reaches no run while this one waits here.
          if (!deployed || !isLatest()) return null;
          const { loader, testRunner, icuData } = deployed.modules;
          return { url: isTest ? testRunner : loader, icuDataUrl: icuData };
        },
      })) as Omit<PageRunResult, "exitCode"> & {
        exitCode: number | null;
        signal: string | null;
      };
      const { stdout, stderr, files } = body;
      const exitCode = body.exitCode ?? 1;
      if (body.signal !== "SIGKILL") return { stdout, stderr, exitCode, files };
      const limit = request.outputLimit ?? MAX_OUTPUT_BYTES;
      // Only one that took too long has no files.
      const reason = files
        ? `because it printed more than ${limit / 1024} KB`
        : `after ${wallClockMs / 1000} s`;
      return {
        stdout,
        stderr: `${stderr}This page stopped the run ${reason}.\n`,
        exitCode,
        files,
        isStopped: true,
      };
    } catch (error) {
      if (!isLatest()) return null;
      throw error;
    } finally {
      signal.removeEventListener("abort", stop);
    }
  };
}

/** Runs GocciaRunner's sandbox mode. */
export const runSandbox = pageRunner(WALL_CLOCK_LIMIT_MS);
