import type { SandboxEngine } from "@/lib/sandbox-engine";
import {
  listBrowserEngines,
  resolvePublicDefaultVersion,
} from "@/lib/vendor-manifest";
import { getVendorManifest } from "@/lib/vendor-manifest-server";

/** The release the Playground starts with, when it has WebAssembly modules, for
 *  the pages that run programs of their own. */
export function pageEngine(): SandboxEngine | null {
  const manifest = getVendorManifest();
  const version = resolvePublicDefaultVersion(manifest);
  const modules = listBrowserEngines(manifest)[version]?.modules;
  if (!modules) return null;
  const { loader, testRunner, icuData: icuDataUrl } = modules;
  const sizes = modules.brotliBytes ?? modules.gzipBytes;
  return {
    version,
    module: { url: loader, icuDataUrl },
    bytes: sizes?.loader,
    testModule: { url: testRunner, icuDataUrl },
    testBytes: sizes?.testRunner,
    icuBytes: sizes?.icuData,
  };
}
