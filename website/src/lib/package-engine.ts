import { fetchDeployedBrowserEngine } from "@/lib/browser-engine";
import type { RunOutput, RunSample, SandboxFile } from "@/lib/run-sample";
import type { BrowserModule } from "@/lib/wasm-worker-protocol";
import type { PackageOption } from "@/lib/webassembly";
import {
  createBrowserRunner,
  ModuleNotLoaded,
} from "../../../packages/gocciascript/src/browser-runner";
import { icuFileName } from "../../../packages/gocciascript/src/icu-data";

/** The version whose module the page's scripts run on, and where it is. */
export type PackageEngine = { version: string; module: BrowserModule };

const absolute = (url: string) => new URL(url, window.location.href).href;

/** The package's own runner, on a module that the site serves. */
const createRunner = ({ url, icuDataUrl }: BrowserModule) =>
  createBrowserRunner({
    moduleUrl: () => absolute(url),
    icu: () =>
      icuDataUrl
        ? { name: icuFileName(icuDataUrl), url: absolute(icuDataUrl) }
        : null,
    createWorker: () =>
      new Worker(
        new URL(
          "../../../packages/gocciascript/src/worker.browser.ts",
          import.meta.url,
        ),
        { type: "module" },
      ),
  });

/** Kept for the tab's life, with the module it compiled. */
let runner: ReturnType<typeof createRunner> | null = null;

/** Loads the engine. A page opened before the site was deployed again names a
 *  module that is gone, so then the one of today is asked for. */
async function loadRunner({ version, module }: PackageEngine) {
  runner ??= createRunner(module);
  try {
    await runner.loadModule();
  } catch (error) {
    if (!(error instanceof ModuleNotLoaded && error.status === 404))
      throw error;
    const deployed = await fetchDeployedBrowserEngine(version);
    if (!deployed) throw new Error("the engine is gone; reload the page");
    runner = createRunner({
      url: deployed.modules.loader,
      icuDataUrl: deployed.modules.icuData,
    });
    await runner.loadModule();
  }
  return runner;
}

/** Runs a sample as a program that uses the package does. */
export async function runPackageSample(
  engine: PackageEngine,
  { files }: RunSample<PackageOption>,
  { options }: PackageOption,
  textOf: (file: SandboxFile) => string,
  signal: AbortSignal,
  onStarted: () => void,
): Promise<RunOutput | null> {
  const { runFile } = await loadRunner(engine);
  if (signal.aborted) return null;
  onStarted();
  const result = await runFile(files[0].name, {
    ...options,
    files: Object.fromEntries(files.map((file) => [file.name, textOf(file)])),
    signal,
  });
  return result.aborted ? null : packageOutput(result);
}

export function packageOutput({
  stdout,
  stderr,
  exitCode,
  files,
}: Awaited<ReturnType<ReturnType<typeof createRunner>["runFile"]>>): RunOutput {
  const written = Object.entries(files).map(([path, bytes]) => [
    path,
    new TextDecoder().decode(bytes),
  ]);
  return {
    stdout,
    stderr,
    exitCode,
    ...(written.length > 0 && { written: Object.fromEntries(written) }),
  };
}
