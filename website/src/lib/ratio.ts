/** A time relative to QuickJS's, as the site prints it. */
export const times = (ratio: number) => `${ratio.toFixed(2)}×`;

/** Faster than QuickJS as printed, so 0.996 (1.00×) is not. */
export const isFaster = (ratio: number | null) =>
  ratio !== null && Number.parseFloat(times(ratio)) < 1;
