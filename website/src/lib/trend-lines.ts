/** Which line of a chart each run is on. A line goes on while the runs were
 *  measured the same way, which `wayOf` names, and stops at a run without a
 *  figure, for which it gives null. */
export function onLines<Run>(
  runs: Run[],
  wayOf: (run: Run) => string | null,
): { run: Run; line: number }[] {
  let line = 0;
  let last: string | null = null;
  return runs.flatMap((run) => {
    const way = wayOf(run);
    if (way !== null && way !== last) line += 1;
    last = way;
    return way === null ? [] : [{ run, line }];
  });
}
