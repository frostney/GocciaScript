import { listDeals, remind } from "crm";

const stale = listDeals().filter((deal) => deal.idleDays > 30 && deal.value > 1000);
for (const deal of stale) remind(deal.owner, deal.id);
