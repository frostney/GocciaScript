import { test262CountText, test262SummaryCount } from "@/lib/test262-counts";
import {
  latestTest262Summary,
  loadTest262DashboardData,
  TEST262_DASHBOARD_CACHE_CONTROL,
} from "@/lib/test262-dashboard";

export const dynamic = "force-dynamic";

export async function GET() {
  const summary = latestTest262Summary(await loadTest262DashboardData());
  const count = summary && test262SummaryCount(summary);
  return Response.json(
    {
      schemaVersion: 1,
      label: "test262",
      message: count
        ? `${test262CountText(count)} ${count.unit} passing`
        : "see dashboard",
      color: count ? "blue" : "lightgrey",
    },
    { headers: { "cache-control": TEST262_DASHBOARD_CACHE_CONTROL } },
  );
}
