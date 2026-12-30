// The payment provider. A second request with the same key gets the answer to the first.
export const createProvider = (chargeCard) => {
  const answers = new Map();

  return async (key: string, amount: number) => {
    if (answers.has(key)) return answers.get(key);
    const answer = await chargeCard(amount);
    answers.set(key, answer);
    return answer;
  };
};
