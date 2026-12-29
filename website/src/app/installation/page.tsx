import type { Metadata } from "next";
import { Install } from "@/components/install";
import { INSTALLATION_DESCRIPTION } from "@/lib/installation";
import { latestRelease } from "@/lib/latest-release";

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
  return <Install release={await latestRelease()} />;
}
