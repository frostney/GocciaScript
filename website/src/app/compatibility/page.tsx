import type { Metadata } from "next";
import { Compatibility } from "@/components/compatibility";
import { loadTest262DashboardData } from "@/lib/test262-dashboard";

const title = "Compatibility";
const description =
  "How many tests of test262, the official JavaScript test suite, GocciaScript passes, area by area and over time, and what that count does not cover.";

export const metadata: Metadata = {
  title,
  description,
  alternates: { canonical: "/compatibility" },
  openGraph: {
    title: `${title} · GocciaScript`,
    description,
    url: "/compatibility",
  },
  twitter: { title: `${title} · GocciaScript`, description },
};

const one = (value: string | string[] | undefined) =>
  typeof value === "string" ? value : undefined;

export default async function CompatibilityPage({
  searchParams,
}: PageProps<"/compatibility">) {
  const { area, range } = await searchParams;
  return (
    <Compatibility
      data={await loadTest262DashboardData()}
      area={one(area)}
      range={one(range)}
    />
  );
}
