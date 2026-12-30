// As provider.ts, but it stores the key before the bank has answered, not after.
export const createProvider = (chargeCard) => {
  const answers = new Map();

  return async (key: string, amount: number) => {
    if (answers.has(key)) return answers.get(key);
    const answer = chargeCard(amount);
    answers.set(key, answer);
    answer.catch(() => answers.delete(key)); // A charge that failed may be tried again.
    return answer;
  };
};
