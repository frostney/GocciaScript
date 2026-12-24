/** Subset of the runner's `memory` object surfaced to the client. The runner
 *  emits a much richer payload (see Goccia.CLI.JSON.Reporter.pas), but the
 *  website only needs four numbers from `gc` (peak live, allocation count,
 *  GC count, freed-object count) plus the FPC heap delta. `memory` itself
 *  may be `null` when stats are off. */
export type MemoryJson = {
  gc?: {
    peakLiveBytes?: number;
    allocatedDuringRunBytes?: number;
    collections?: number;
    collectedObjects?: number;
  };
  heap?: {
    deltaAllocatedBytes?: number;
  };
};

/** Compact byte formatter for run-output tail lines (e.g. `124 KB`,
 *  `2.34 MB`). Uses KiB/MiB internally but labels them KB/MB to match how
 *  developer tools typically present memory. */
export function formatBytes(n: number): string {
  if (n < 1024) return `${n} B`;
  if (n < 1024 * 1024) return `${(n / 1024).toFixed(1)} KB`;
  return `${(n / (1024 * 1024)).toFixed(2)} MB`;
}

/** The size of a download, in megabytes of 1,000,000 bytes, as a browser and
 *  npm count them. */
export const formatDownload = (bytes: number) =>
  `${(bytes / 1e6).toFixed(1)} MB`;

/** Build the ` · X KB GC peak · Y KB GC allocated · N GCs` suffix that gets
 *  appended to a runner output's exit/timing line.
 *
 *  Returns "" when no data is available so callers can append the result
 *  unconditionally. Each segment comes from `memory.gc` (the JavaScript heap,
 *  matching across server and browser runs and across older engine versions
 *  whose `memory.heap.deltaAllocatedBytes` included engine startup
 *  reservations):
 *
 *    - peak (GC live heap):      rendered when > 0
 *    - allocated (GC during run): rendered when > 0
 *    - GC count:                 rendered when > 0, with `(M freed)` appended
 *                                only when the engine reports a non-zero
 *                                `collectedObjects` count (current engines do
 *                                not count objects and emit 0)
 */
export function formatMemorySegments(
  memory: MemoryJson | null | undefined,
): string {
  if (!memory) return "";

  const peakBytes = memory.gc?.peakLiveBytes;
  const allocatedBytes = memory.gc?.allocatedDuringRunBytes;
  const collections = memory.gc?.collections;
  const collectedObjects = memory.gc?.collectedObjects;

  let result = "";
  if (peakBytes !== undefined && peakBytes > 0) {
    result += ` · ${formatBytes(peakBytes)} GC peak`;
  }
  if (allocatedBytes !== undefined && allocatedBytes > 0) {
    result += ` · ${formatBytes(allocatedBytes)} GC allocated`;
  }
  if (collections !== undefined && collections > 0) {
    const label = ` · ${collections} GC${collections === 1 ? "" : "s"}`;
    if (collectedObjects !== undefined && collectedObjects > 0) {
      result += `${label} (${collectedObjects.toLocaleString("en-US")} freed)`;
    } else {
      result += label;
    }
  }
  return result;
}
