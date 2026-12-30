export interface Priced {
  price: number;
  count: number;
}

export enum Currency { Euro = "EUR", Pound = "GBP" }

const row = new Intl.NumberFormat("en-IE", { style: "currency", currency: Currency.Euro });

export const format = (amount: number) => row.format(amount);
export const total = <T extends Priced>(lines: T[]) =>
  lines.reduce((sum, { price, count }) => sum + price * count, 0);
