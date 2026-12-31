import type { Metadata } from "next";
import { Sandbox } from "@/components/sandbox";
import { pageEngine } from "@/lib/page-engine";
import { SANDBOX_DESCRIPTION } from "@/lib/sandbox";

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

export default function SandboxPage() {
  return <Sandbox engine={pageEngine()} />;
}
