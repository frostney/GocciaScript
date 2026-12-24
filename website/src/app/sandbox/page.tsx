import type { Metadata } from "next";
import { Sandbox } from "@/components/sandbox";
import { SANDBOX_DESCRIPTION } from "@/lib/sandbox";
import type { SandboxEngine } from "@/lib/sandbox-engine";
import {
  listBrowserEngines,
  resolvePublicDefaultVersion,
} from "@/lib/vendor-manifest";
import { getVendorManifest } from "@/lib/vendor-manifest-server";

const SHARED = {
  title: "Sandbox · GocciaScript",
  description: SANDBOX_DESCRIPTION,
};

export const metadata: Metadata = {
  title: "Sandbox",
  description: SANDBOX_DESCRIPTION,
  alternates: { canonical: "/sandbox" },
  openGraph: { ...SHARED, url: "/sandbox" },
  twitter: SHARED,
};

/** The release the Playground starts with, when it has a WebAssembly module. */
function sandboxEngine(): SandboxEngine | null {
  const manifest = getVendorManifest();
  const version = resolvePublicDefaultVersion(manifest);
  const modules = listBrowserEngines(manifest)[version]?.modules;
  if (!modules) return null;
  return {
    version,
    module: { url: modules.loader, icuDataUrl: modules.icuData },
    bytes: modules.brotliBytes?.loader ?? modules.gzipBytes?.loader,
  };
}

export default function SandboxPage() {
  return <Sandbox engine={sandboxEngine()} />;
}
