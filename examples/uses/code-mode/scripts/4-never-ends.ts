import { listDeals } from "crm";

const count = (n: number): number => (n < 2 ? n : count(n - 1) + count(n - 2));
console.log(count(listDeals().length * 20));
