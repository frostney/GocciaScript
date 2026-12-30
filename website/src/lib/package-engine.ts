import {
  fetchDeployedBrowserModule,
  moduleAfterRedeploy,
} from "@/lib/browser-engine";
import {
  type RunOutput,
  type RunSample,
  type SandboxFile,
  valueText,
} from "@/lib/run-sample";
import type { BrowserModule } from "@/lib/wasm-worker-protocol";
import type { PackageOption } from "@/lib/webassembly";
import { createBrowserRunner } from "../../../packages/gocciascript/src/browser-runner";
import { icuFileName } from "../../../packages/gocciascript/src/icu-data";
import { ModuleNotLoaded } from "../../../packages/gocciascript/src/load-module";
import { once } from "../../../packages/gocciascript/src/once";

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

/** Loads the engine, once for the tab's life. */
let load: (() => Promise<ReturnType<typeof createRunner>>) | null = null;

const loader = ({ version, module }: PackageEngine) =>
  once(async () => {
    const runner = createRunner(module);
    try {
      await runner.loadModule();
      return runner;
    } catch (error) {
      if (!(error instanceof ModuleNotLoaded && error.status === 404))
        throw error;
      const current = await moduleAfterRedeploy(module.url, () =>
        fetchDeployedBrowserModule(version),
      );
      const next = createRunner(current);
      await next.loadModule();
      return next;
    }
  });

/** Runs a sample as a program that uses the package does. */
export async function runPackageSample(
  engine: PackageEngine,
  { files }: RunSample<PackageOption>,
  { options }: PackageOption,
  textOf: (file: SandboxFile) => string,
  signal: AbortSignal,
  onStarted: () => void,
): Promise<RunOutput | null> {
  load ??= loader(engine);
  const { runFile } = await load();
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
  value,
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
    ...(value !== undefined && { value: valueText(value) }),
    ...(written.length > 0 && { written: Object.fromEntries(written) }),
  };
}
