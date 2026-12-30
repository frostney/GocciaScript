import { invoice, type Line } from "./invoice.ts";
import * as money from "./money.ts";
import settings from "./settings.json";

const total = "To pay";
const lines: Line[] = [
  { product: "Espresso", price: 3, count: 2 },
  { product: "Cornetto", price: 2.5, count: 1 },
];

console.log(`${settings.shop}\n${invoice(lines)}`);
console.log(`${total}: ${money.format(money.total(lines))}`);
