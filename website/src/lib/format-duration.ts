/** What a panel says of a run that has ended in the page. */
export const ranInPage = (ms: number): string =>
  `Ran in this page in ${
    ms < 1000
      ? `${Math.max(1, Math.round(ms))} ms`
      : `${(ms / 1000).toFixed(1)} s`
  }`;
