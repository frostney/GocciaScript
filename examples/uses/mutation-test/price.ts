export const price = (total: number, isMember: boolean): number => {
  if (total >= 50 && isMember) return total - 5;
  return total;
};
