/** A pass rate with one decimal. A rate below 100 that rounds up to it reads
 *  `>99.9%`, so `100.0%` always means everything passed. */
export function compatibilityPercent(passed: number, total: number): string {
  if (total <= 0) return "0.0%";
  const rounded = ((passed / total) * 100).toFixed(1);
  return rounded === "100.0" && passed < total ? ">99.9%" : `${rounded}%`;
}
