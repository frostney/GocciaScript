// The host's tools, as one typed module. This is what the model reads before it
// writes a script.
type Deal = { id: number; owner: string; value: number; idleDays: number };

const deals: Deal[] = [
  { id: 1, owner: "ada", value: 1200, idleDays: 41 },
  { id: 2, owner: "bo", value: 90, idleDays: 50 },
  { id: 3, owner: "ada", value: 5400, idleDays: 3 },
  { id: 4, owner: "cy", value: 8000, idleDays: 77 },
];

export const listDeals = (): Deal[] => deals;

export const remind = (owner: string, dealId: number): void => {
  console.log(`reminded ${owner} of deal ${dealId}`);
};
