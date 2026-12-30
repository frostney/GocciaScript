import { format as show, type Priced } from "./money.ts";

export interface Line extends Priced {
  product: string;
}

const row = ({ product, price, count }: Line): string => `${count} x ${product}: ${show(price * count)}`;

export function invoice(lines: Line[]): string {
  return lines.map(row).join("\n");
}

// Nothing imports this, so it is not in the bundle.
export const products = (lines: Line[]) => lines.map(({ product }) => product);
