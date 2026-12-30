// The payment service: a second request for the same order gets the first receipt.
export const createPayments = (chargeCard) => {
  const receipts = new Map();

  return async (order: string) => {
    if (receipts.has(order)) return receipts.get(order);
    const receipt = await chargeCard(order);
    receipts.set(order, receipt);
    return receipt;
  };
};
