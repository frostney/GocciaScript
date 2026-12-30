import { listDeals, remind } from "./crm.ts";

const MIN_VALUE = 10_000; // assumed threshold for "valuable"; adjust as needed
const STALE_DAYS = 14; // assumed idle days for "stale"; adjust as needed

export async function remindStaleDeals() {
  const deals = await listDeals();
  const stale = deals.filter((d) => d.value >= MIN_VALUE && d.idleDays >= STALE_DAYS);
  for (const { owner, id } of stale) {
    await remind(owner, id);
  }
}
