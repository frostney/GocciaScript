import type { Metadata } from "next";
import { WebAssemblyPage } from "@/components/webassembly";
import { formatDownload } from "@/lib/format-memory";
import { fetchLatestRelease } from "@/lib/github";
import { fetchNpmVersion } from "@/lib/npm";
import { packageModules } from "@/lib/vendor-manifest";
import { getVendorManifest } from "@/lib/vendor-manifest-server";
import { moduleSizes, WASM_DESCRIPTION } from "@/lib/webassembly";

const SHARED = {
  title: "WebAssembly · GocciaScript",
  description: WASM_DESCRIPTION,
};

export const metadata: Metadata = {
  title: "WebAssembly",
  description: WASM_DESCRIPTION,
  alternates: { canonical: "/webassembly" },
  openGraph: { ...SHARED, url: "/webassembly" },
  twitter: SHARED,
};

export default async function Page() {
  const [release, npmVersion] = await Promise.all([
    fetchLatestRelease(),
    fetchNpmVersion(),
  ]);
  const vendored = packageModules(getVendorManifest());
  const sizes = vendored && moduleSizes(vendored);
  return (
    <WebAssemblyPage
      engine={
        vendored && {
          version: vendored.version,
          module: {
            url: vendored.modules.loader,
            icuDataUrl: vendored.modules.icuData,
          },
          download: sizes ? formatDownload(sizes.download) : undefined,
        }
      }
      sizes={sizes}
      release={release}
      npmVersion={npmVersion}
    />
  );
}
