/**
 * Loads the module over HTTP, for a page or for a worker. A leaf without Node
 * or DOM imports, so that the package and the website share it.
 */

/** How long a download may bring nothing before it counts as stopped. One that
 *  brings something goes on, however slow it is. */
export const STALL_LIMIT_MS = 20_000;

/** The module did not arrive; `status` is what the server answered instead of
 *  it. */
export class ModuleNotLoaded extends Error {
  constructor(
    message: string,
    readonly status?: number,
    options?: ErrorOptions,
  ) {
    super(message, options);
    this.name = "ModuleNotLoaded";
  }
}

export type LoadOptions = {
  /** Called with each answer and with each piece of the download. */
  onProgress?: () => void;
  stallMs?: number;
};

export async function loadModule(
  url: string,
  { onProgress, stallMs = STALL_LIMIT_MS }: LoadOptions = {},
): Promise<WebAssembly.Module> {
  const download = new AbortController();
  let stalled = false;
  let timer: ReturnType<typeof setTimeout> | undefined;
  const expectMore = () => {
    clearTimeout(timer);
    timer = setTimeout(() => {
      stalled = true;
      download.abort();
    }, stallMs);
  };
  /** Reads a copy of the answer: the browser keeps the compiled code only of
   *  an answer that it streams to the compiler itself. */
  const watch = async (copy: Response) => {
    const reader = copy.body?.getReader();
    while (reader && !(await reader.read()).done) {
      expectMore();
      onProgress?.();
    }
    clearTimeout(timer);
  };
  const ask = async (cache?: RequestCache) => {
    expectMore();
    const response = await fetch(url, { cache, signal: download.signal });
    onProgress?.();
    return response;
  };
  try {
    let response = await ask();
    // The browser may have kept the 404 of an earlier deployment.
    if (response.status === 404) {
      await response.body?.cancel();
      response = await ask("reload");
    }
    if (!response.ok)
      throw new ModuleNotLoaded(
        `loading ${url} failed: HTTP ${response.status}`,
        response.status,
      );
    expectMore();
    const received = watch(response.clone());
    const [module] = await Promise.all([compile(response), received]);
    return module;
  } catch (error) {
    download.abort();
    if (error instanceof ModuleNotLoaded) throw error;
    let reason = "failed";
    if (stalled)
      reason = `stopped, with nothing received for ${stallMs / 1000} s`;
    // Firefox takes some downloads that broke for whole ones.
    else if (error instanceof WebAssembly.CompileError)
      reason = `is not a whole module: ${error.message}`;
    // The cause has each browser's own words, such as "Load failed".
    throw new ModuleNotLoaded(`the download ${reason}`, undefined, {
      cause: error,
    });
  } finally {
    clearTimeout(timer);
  }
}

/** Compiles the module as it arrives, where the browser can. */
async function compile(response: Response): Promise<WebAssembly.Module> {
  // Streaming compilation needs exactly the application/wasm type, without
  // parameters; fall back to compiling the bytes when a server sends another.
  if (
    typeof WebAssembly.compileStreaming === "function" &&
    response.headers.get("content-type")?.trim().toLowerCase() ===
      "application/wasm"
  ) {
    return await WebAssembly.compileStreaming(response);
  }
  return await WebAssembly.compile(await response.arrayBuffer());
}
