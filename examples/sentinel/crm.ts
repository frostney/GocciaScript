// The functions the agent's code can call. Nothing is sent: a reminder is a line
// that the sentinel reads.
import { deals } from "./deals.json";

export const listDeals = () => deals;
export const remind = (owner: string, dealId: number) => {
  console.log(`remind ${JSON.stringify({ owner, dealId })}`);
};
