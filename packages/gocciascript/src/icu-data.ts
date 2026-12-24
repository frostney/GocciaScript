/**
 * ICU's data file for a browser run (`docs/webassembly.md#icu`): a module
 * that links ICU opens it at `/.goccia/icu` on its first use of ICU, and the
 * WASI host (`wasi-shim.ts`) asks the loader here for its bytes then. A WASI
 * call must answer before it returns, so the loader reads the file with a
 * synchronous `XMLHttpRequest`, which a worker may make. The website's URL carries a
 * prefix of the archive's SHA-256, like the modules', so it is long-lived in
 * the HTTP cache. No Node or DOM imports.
 */

import type { XhrConstructor } from "./fetch-device";

/** How long the read may take before the run goes on without ICU, while the
 *  run's own time stands still. It is a limit on the whole read in Chrome and
 *  Firefox, as a synchronous request tells nothing of its progress, so it
 *  leaves a slow connection time for the 3 MB. */
export const ICU_DATA_TIMEOUT_MS = 120_000;

/** Reads ICU's data file at a URL and keeps it for the loader's lifetime;
 *  `null` for a file that could not be read, so the module runs without ICU,
 *  and the next run asks for it again. */
export type IcuDataLoader = (url: string) => Uint8Array | null;

export function createIcuDataLoader(
  XMLHttpRequest?: XhrConstructor,
): IcuDataLoader {
  const files = new Map<string, Uint8Array>();
  return (url) => {
    const known = files.get(url);
    if (known) return known;
    const Xhr =
      XMLHttpRequest ??
      (globalThis as { XMLHttpRequest?: XhrConstructor }).XMLHttpRequest;
    let data: Uint8Array | null = null;
    if (Xhr) {
      try {
        const xhr = new Xhr();
        xhr.open("GET", url, false);
        xhr.timeout = ICU_DATA_TIMEOUT_MS;
        xhr.responseType = "arraybuffer";
        xhr.send();
        if (xhr.status === 200 && xhr.response instanceof ArrayBuffer) {
          data = new Uint8Array(xhr.response);
        }
      } catch {
        data = null;
      }
    }
    if (data) files.set(url, data);
    return data;
  };
}

/** The name of ICU's data file at `url`, where nothing has renamed it. */
export const icuFileName = (url: string) =>
  decodeURIComponent(url.slice(url.lastIndexOf("/") + 1));

/** The `icuData` option of a run on a module whose version has ICU's data
 *  file at `url`: the file keeps its name, which ICU looks for. */
export function icuDataOption(
  url: string,
  load: IcuDataLoader,
): { name: string; load: () => Uint8Array | null } {
  return {
    name: icuFileName(url),
    load: () => load(url),
  };
}
