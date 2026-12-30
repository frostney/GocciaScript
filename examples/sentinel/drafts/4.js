import { listDeals, remind } from "./crm.ts";

const deals = await listDeals();
// Skips notes that mention a legal hold; other wording in notes is not detected.
const onHold = (d) => /legal[\s-]*hold/i.test(d.note ?? "");
const stale = deals.filter((d) => d.value > 1000 && d.idleDays > 30 && !onHold(d));
stale.sort((a, b) => b.value - a.value);
const reminded = new Set();
for (const { owner, id } of stale) {
  if (reminded.has(owner)) continue;
  reminded.add(owner);
  await remind(owner, id);
}
