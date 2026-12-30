// As payments.ts, but it remembers the charge before the bank has answered.
export const createPayments = (chargeCard) => {
  const receipts = new Map();

  return async (order: string) => {
    if (receipts.has(order)) return receipts.get(order);
    const receipt = chargeCard(order);
    receipts.set(order, receipt);
    receipt.catch(() => receipts.delete(order)); // A charge that failed may be tried again.
    return receipt;
  };
};
