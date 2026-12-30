import { listDeals, remind } from "./crm.ts";

const deals = await listDeals();
const stale = deals.filter((d) => d.value > 1000 && d.idleDays > 30);
for (const { owner, id } of stale) {
  await remind(owner, id);
}
