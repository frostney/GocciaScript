import type { Metadata } from "next";
import { Install } from "@/components/install";
import { fetchLatestRelease } from "@/lib/github";
import { INSTALLATION_DESCRIPTION } from "@/lib/installation";

const SHARED = {
  title: "Installation · GocciaScript",
  description: INSTALLATION_DESCRIPTION,
};

export const metadata: Metadata = {
  title: "Installation",
  description: INSTALLATION_DESCRIPTION,
  alternates: { canonical: "/installation" },
  openGraph: { ...SHARED, url: "/installation" },
  twitter: SHARED,
};

export default async function InstallPage() {
  return <Install release={await fetchLatestRelease()} />;
}
