import {
  BrowserEngine,
  createWasmRunnerWorker,
  fetchDeployedBrowserEngine,
  runWithRedeployRetry,
} from "@/lib/browser-engine";
import { WALL_CLOCK_LIMIT_MS } from "@/lib/engine-args";
import { browserCanRunModules } from "@/lib/playground-engine";
import type { RunOutput } from "@/lib/run-sample";
import type {
  BrowserModule,
  SandboxRunRequest,
} from "@/lib/wasm-worker-protocol";
import { WASM_EXNREF_MIN_BROWSERS } from "../../../packages/gocciascript/src/wasm-capabilities";

/** The release the Sandbox page runs, and where its module is. */
export type SandboxEngine = {
  version: string;
  module: BrowserModule;
  /** What a browser downloads for the first run. */
  bytes?: number;
};

/** Kept for the tab's life, so that a visitor who comes back to the page does
 *  not wait for the module again. */
let engine: BrowserEngine | null = null;
/** The run asked for last, by the signal that ends it. */
let latest: AbortSignal | null = null;

/** Runs GocciaRunner's sandbox mode in this page, until `signal` aborts or the
 *  next run starts: a run that ends this way has no output. `onStarted` is
 *  called when the module is loaded. */
export async function runSandbox(
  { version, module }: SandboxEngine,
  request: SandboxRunRequest,
  signal: AbortSignal,
  onStarted: () => void,
): Promise<RunOutput | null> {
  if (!browserCanRunModules())
    throw new Error(
      `this browser cannot run the engine, which needs ${WASM_EXNREF_MIN_BROWSERS}`,
    );
  if (signal.aborted) return null;
  engine ??= new BrowserEngine(createWasmRunnerWorker);
  const shared = engine;
  shared.stop();
  latest = signal;
  const isLatest = () => latest === signal && !signal.aborted;
  signal.addEventListener("abort", () => {
    if (latest === signal) shared.stop();
  });
  try {
    const body = (await runWithRedeployRetry(shared, module, request, {
      onStarted,
      currentModuleUrl: async () => {
        if (!isLatest()) return null;
        const deployed = await fetchDeployedBrowserEngine(version);
        // `stop()` reaches no run while this one waits here.
        if (!deployed || !isLatest()) return null;
        return {
          url: deployed.modules.loader,
          icuDataUrl: deployed.modules.icuData,
        };
      },
    })) as RunOutput & { exitCode: number | null; signal: string | null };
    const stderr =
      body.signal === "SIGKILL"
        ? `${body.stderr}This page stopped the run after ${WALL_CLOCK_LIMIT_MS / 1000} s.\n`
        : body.stderr;
    return { stdout: body.stdout, stderr, exitCode: body.exitCode ?? 1 };
  } catch (error) {
    if (!isLatest()) return null;
    throw error;
  }
}
