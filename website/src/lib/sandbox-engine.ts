import {
  BrowserEngine,
  BrowserEngineStopped,
  createWasmRunnerWorker,
  fetchDeployedBrowserEngine,
  runWithRedeployRetry,
} from "@/lib/browser-engine";
import { WALL_CLOCK_LIMIT_MS } from "@/lib/engine-args";
import { browserCanRunModules } from "@/lib/playground-engine";
import type { RunOutput } from "@/lib/sandbox";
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

let engine: BrowserEngine | null = null;

/** Runs GocciaRunner's sandbox mode in this page. A run that is still going is
 *  stopped, and has no output. `onStarted` is called when the module is
 *  loaded. */
export async function runSandbox(
  { version, module }: SandboxEngine,
  request: SandboxRunRequest,
  onStarted: () => void,
): Promise<RunOutput | null> {
  if (!browserCanRunModules())
    throw new Error(
      `this browser cannot run the engine, which needs ${WASM_EXNREF_MIN_BROWSERS}`,
    );
  engine ??= new BrowserEngine(createWasmRunnerWorker);
  engine.stop();
  const body = (await runWithRedeployRetry(engine, module, request, {
    onStarted,
    currentModuleUrl: async () => {
      const deployed = await fetchDeployedBrowserEngine(version);
      return (
        deployed && {
          url: deployed.modules.loader,
          icuDataUrl: deployed.modules.icuData,
        }
      );
    },
  }).catch((error) => {
    if (error instanceof BrowserEngineStopped) return null;
    throw error;
  })) as
    | (RunOutput & { exitCode: number | null; signal: string | null })
    | null;
  if (!body) return null;
  const { stdout, exitCode, signal } = body;
  const stderr =
    signal === "SIGKILL"
      ? `${body.stderr}This page stopped the run after ${WALL_CLOCK_LIMIT_MS / 1000} s.\n`
      : body.stderr;
  return { stdout, stderr, exitCode: exitCode ?? 1 };
}
