import { listDeals, remind } from "crm";

for (const deal of listDeals()) remind(deal, deal.id);
