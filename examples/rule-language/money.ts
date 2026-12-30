// An amount in whole cents, and its currency. A plain number has no currency.
export class Money {
  cents: number;
  currency: string;
  constructor(cents: number, currency: string) {
    this.cents = Math.round(cents);
    this.currency = currency;
  }
  toString() {
    return `${(this.cents / 100).toFixed(2)} ${this.currency}`;
  }
}

const OPERATORS = {
  "+": (a, b) => a + b,
  "-": (a, b) => a - b,
  "*": (a, b) => a * b,
  "/": (a, b) => a / b,
  "<": (a, b) => a < b,
  ">": (a, b) => a > b,
};

export const calculate = (left, operator: string, right) => {
  const apply = OPERATORS[operator];
  if (!apply) throw new Error(`there is no ${operator}`);

  const [a, b] = [left, right].map((value) => value instanceof Money ? value.currency : `a ${typeof value}`);
  if (left instanceof Money && right instanceof Money && a === b && operator !== "*") {
    const result = apply(left.cents, right.cents);
    return "+-".includes(operator) ? new Money(result, a) : result;
  }
  if (a === b && a === "a number") return apply(left, right);
  if (operator === "*" && b === "a number") return new Money(left.cents * right, a);
  if (operator === "*" && a === "a number") return new Money(left * right.cents, b);
  if (operator === "/" && b === "a number") return new Money(left.cents / right, a);
  throw new Error(`${a} ${operator} ${b} has no meaning`);
};
