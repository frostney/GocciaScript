import { listDeals, remind } from "./crm.ts";

const deals = await listDeals();
const stale = deals.filter((d) => d.value > 1000 && d.idleDays > 30);
stale.sort((a, b) => b.value - a.value);
const reminded = new Set();
for (const { owner, id } of stale) {
  if (reminded.has(owner)) continue;
  reminded.add(owner);
  await remind(owner, id);
}
