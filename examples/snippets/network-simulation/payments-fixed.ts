// As payments.ts, but it remembers the charge before the bank has answered.
export const createPayments = (chargeCard) => {
  const receipts = new Map();

  return async (order: string) => {
    if (receipts.has(order)) return receipts.get(order);
    const receipt = chargeCard(order);
    receipts.set(order, receipt);
    return receipt;
  };
};
