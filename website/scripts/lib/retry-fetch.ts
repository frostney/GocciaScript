/** Shared retry and timeout rules for every HTTP request
 *  `scripts/fetch-binaries.ts` makes: GitHub's release lookups, the live
 *  site's version list on fallback, and every release archive download
 *  (#2972).
 *
 *  Server errors (`500`, `502`, `503`, `504`), `429`, timeouts, and network
 *  errors (while connecting or while reading the response body) are retried up
 *  to `DEFAULT_MAX_ATTEMPTS` times with doubling pauses (`1s`, `2s`, `4s`),
 *  bounded by `DEFAULT_ATTEMPT_TIMEOUT_MS` per attempt and
 *  `DEFAULT_TOTAL_TIMEOUT_MS` across the whole request. Client errors such as
 *  `401`, `403`, and `404` are returned after one attempt without retrying. */

/** HTTP statuses that usually clear on a quick retry. */
export const RETRYABLE_STATUSES: ReadonlySet<number> = new Set([
  429, 500, 502, 503, 504,
]);

/** Default number of total attempts for one logical request (1 initial + 3 retries). */
export const DEFAULT_MAX_ATTEMPTS = 4;

/** Default pause after the first failed attempt; doubles after each retry (1s, 2s, 4s). */
export const DEFAULT_INITIAL_DELAY_MS = 1_000;

/** Default time limit for one attempt, covering both headers and body read. */
export const DEFAULT_ATTEMPT_TIMEOUT_MS = 30_000;

/** Default total time limit for one logical request, attempts and pauses combined. */
export const DEFAULT_TOTAL_TIMEOUT_MS = 60_000;

export type FetchLike = (url: string, init: RequestInit) => Promise<Response>;

export type RetryAttemptInfo = {
  attempt: number;
  maxAttempts: number;
  delayMs: number;
  reason: string;
};

export type RetryOptions = {
  maxAttempts?: number;
  initialDelayMs?: number;
  attemptTimeoutMs?: number;
  totalTimeoutMs?: number;
  isRetryableStatus?: (status: number) => boolean;
  onRetry?: (info: RetryAttemptInfo) => void;
  now?: () => number;
  sleep?: (ms: number) => Promise<void>;
};

export type RetryFetchSuccess<T> = {
  ok: true;
  response: Response;
  body: T;
  attempts: number;
};

export type RetryFetchFailure = {
  ok: false;
  response: Response;
  attempts: number;
  /** True when a retryable status exhausted its attempts or total time limit;
   *  false for a non-retryable status such as 401, 403 or 404. */
  exhaustedRetries: boolean;
  /** True when retries stopped before `maxAttempts` because the total time
   *  limit left no room for another pause and attempt. */
  stoppedByDeadline: boolean;
  totalTimeoutMs: number;
};

export type RetryFetchResult<T> = RetryFetchSuccess<T> | RetryFetchFailure;

/** Network or timeout failure after every allowed attempt within the time limit. */
export class RetryFetchError extends Error {
  constructor(
    message: string,
    readonly attempts: number,
    readonly timedOut: boolean,
    readonly stoppedByDeadline: boolean,
    options?: { cause?: unknown },
  ) {
    super(message, options);
    this.name = "RetryFetchError";
  }
}

export function formatHttpStatus(
  res: Pick<Response, "status" | "statusText">,
): string {
  return `HTTP ${res.status}${res.statusText ? ` ${res.statusText}` : ""}`;
}

export function formatAttempts(attempts: number): string {
  return `${attempts} ${attempts === 1 ? "attempt" : "attempts"}`;
}

export function formatDuration(ms: number): string {
  return ms % 1_000 === 0 ? `${ms / 1_000}s` : `${ms}ms`;
}

export function formatAttemptSuffix(
  attempts: number,
  stoppedByDeadline: boolean,
  totalTimeoutMs: number,
): string {
  return stoppedByDeadline
    ? `after ${formatAttempts(attempts)}, ${formatDuration(totalTimeoutMs)} limit reached`
    : `after ${formatAttempts(attempts)}`;
}

/** Format an unsuccessful HTTP response: plain `HTTP <status>` when not
 *  retried, or with the attempt count (and time-limit note when stopped early)
 *  when retried. */
export function formatHttpFailure(result: RetryFetchFailure): string {
  const status = formatHttpStatus(result.response);
  if (!result.exhaustedRetries && result.attempts === 1) return status;
  return `${status} (${formatAttemptSuffix(result.attempts, result.stoppedByDeadline, result.totalTimeoutMs)})`;
}

function defaultSleep(ms: number): Promise<void> {
  return new Promise((resolve) => setTimeout(resolve, ms));
}

function errorMessage(err: unknown): string {
  if (err instanceof Error && err.message) return err.message;
  return String(err);
}

function cancelBody(res: Response): void {
  try {
    void res.body?.cancel().catch(() => {});
  } catch {
    // Some synthetic Response objects throw if body is locked or unreadable.
  }
}

function resolveNumericOption(
  name: string,
  value: number | undefined,
  fallback: number,
  min: number,
): number {
  const resolved = value ?? fallback;
  if (!Number.isFinite(resolved) || resolved < min) {
    throw new RangeError(`${name} must be a finite number >= ${min}`);
  }
  return resolved;
}

/** Run `fetchFn(url, init)` and read an OK response's body with `readBody`,
 *  retrying transient HTTP errors, timeouts, and network errors within the
 *  configured attempt and total-time bounds.
 *
 *  `readBody` runs inside the same timeout and retry boundary as `fetchFn` so
 *  a connection that stalls or drops mid-body is bounded and retried too.
 *  Parse errors such as `JSON.parse` belong after this call so invalid payload
 *  syntax is not misclassified as a network error. */
export async function retryFetch<T>(
  fetchFn: FetchLike,
  url: string,
  init: RequestInit,
  readBody: (response: Response) => Promise<T>,
  options: RetryOptions = {},
): Promise<RetryFetchResult<T>> {
  const maxAttempts = Math.floor(
    resolveNumericOption(
      "maxAttempts",
      options.maxAttempts,
      DEFAULT_MAX_ATTEMPTS,
      1,
    ),
  );
  const initialDelayMs = resolveNumericOption(
    "initialDelayMs",
    options.initialDelayMs,
    DEFAULT_INITIAL_DELAY_MS,
    0,
  );
  const attemptTimeoutMs = resolveNumericOption(
    "attemptTimeoutMs",
    options.attemptTimeoutMs,
    DEFAULT_ATTEMPT_TIMEOUT_MS,
    1,
  );
  const totalTimeoutMs = resolveNumericOption(
    "totalTimeoutMs",
    options.totalTimeoutMs,
    DEFAULT_TOTAL_TIMEOUT_MS,
    1,
  );
  const isRetryableStatus =
    options.isRetryableStatus ?? ((status) => RETRYABLE_STATUSES.has(status));
  const now = options.now ?? Date.now;
  const sleep = options.sleep ?? defaultSleep;

  const externalSignal = init.signal ?? undefined;
  if (externalSignal?.aborted) {
    throw (
      externalSignal.reason ??
      new DOMException("The operation was aborted.", "AbortError")
    );
  }

  const deadline = now() + totalTimeoutMs;
  let attemptsMade = 0;
  let lastStatusResponse: Response | null = null;
  let lastError: unknown = null;
  let lastTimedOut = false;
  let lastHitTotalLimit = false;
  let lastAttemptTimeoutMs = attemptTimeoutMs;
  let stoppedByDeadline = false;

  for (let attempt = 1; attempt <= maxAttempts; attempt++) {
    const remainingBefore = deadline - now();
    if (attempt > 1 && remainingBefore <= 0) {
      stoppedByDeadline = true;
      break;
    }

    attemptsMade = attempt;
    const hitTotalIfTimedOut = remainingBefore <= attemptTimeoutMs;
    const effectiveTimeoutMs = Math.max(
      1,
      Math.min(attemptTimeoutMs, remainingBefore),
    );
    lastAttemptTimeoutMs = effectiveTimeoutMs;

    const controller = new AbortController();
    let timedOut = false;
    let onAbortReject: ((reason: unknown) => void) | null = null;
    const abortPromise = new Promise<never>((_resolve, reject) => {
      onAbortReject = reject;
    });
    // Avoid unhandled rejection if the attempt finishes before aborting.
    abortPromise.catch(() => {});

    const onExternalAbort = () => {
      const reason =
        externalSignal?.reason ??
        new DOMException("The operation was aborted.", "AbortError");
      controller.abort(reason);
      onAbortReject?.(reason);
    };
    externalSignal?.addEventListener("abort", onExternalAbort, { once: true });

    const timer = setTimeout(() => {
      timedOut = true;
      const reason = new Error(
        `timed out after ${formatDuration(hitTotalIfTimedOut ? totalTimeoutMs : effectiveTimeoutMs)}`,
      );
      controller.abort(reason);
      onAbortReject?.(reason);
    }, effectiveTimeoutMs);

    let activeResponse: Response | null = null;
    let attemptOutcome:
      | { kind: "ok"; response: Response; body: T }
      | { kind: "non-retryable-status"; response: Response }
      | { kind: "retryable-status"; response: Response }
      | { kind: "error"; error: unknown; timedOut: boolean };

    try {
      const work = (async () => {
        const res = await fetchFn(url, { ...init, signal: controller.signal });
        activeResponse = res;
        if (!res.ok) {
          cancelBody(res);
          return isRetryableStatus(res.status)
            ? ({ kind: "retryable-status", response: res } as const)
            : ({ kind: "non-retryable-status", response: res } as const);
        }
        const body = await readBody(res);
        return { kind: "ok", response: res, body } as const;
      })();
      // Prevent an unhandled rejection if the timeout race rejects first.
      work.catch(() => {});
      attemptOutcome = await Promise.race([work, abortPromise]);
    } catch (err) {
      if (activeResponse) cancelBody(activeResponse);
      if (externalSignal?.aborted) {
        throw err;
      }
      attemptOutcome = { kind: "error", error: err, timedOut };
    } finally {
      clearTimeout(timer);
      externalSignal?.removeEventListener("abort", onExternalAbort);
    }

    if (attemptOutcome.kind === "ok") {
      return {
        ok: true,
        response: attemptOutcome.response,
        body: attemptOutcome.body,
        attempts: attempt,
      };
    }

    if (attemptOutcome.kind === "non-retryable-status") {
      return {
        ok: false,
        response: attemptOutcome.response,
        attempts: attempt,
        exhaustedRetries: false,
        stoppedByDeadline: false,
        totalTimeoutMs,
      };
    }

    let retryReason: string;
    if (attemptOutcome.kind === "retryable-status") {
      lastStatusResponse = attemptOutcome.response;
      lastError = null;
      lastTimedOut = false;
      lastHitTotalLimit = false;
      retryReason = formatHttpStatus(attemptOutcome.response);
    } else {
      lastStatusResponse = null;
      lastError = attemptOutcome.error;
      lastTimedOut = attemptOutcome.timedOut;
      lastHitTotalLimit = attemptOutcome.timedOut && hitTotalIfTimedOut;
      retryReason = attemptOutcome.timedOut
        ? `timed out after ${formatDuration(hitTotalIfTimedOut ? totalTimeoutMs : effectiveTimeoutMs)}`
        : errorMessage(attemptOutcome.error);
    }

    if (attempt >= maxAttempts) {
      break;
    }

    const delayMs = initialDelayMs * 2 ** (attempt - 1);
    const remainingAfter = deadline - now();
    if (remainingAfter <= delayMs) {
      stoppedByDeadline = true;
      break;
    }

    options.onRetry?.({
      attempt,
      maxAttempts,
      delayMs,
      reason: retryReason,
    });
    await sleep(delayMs);

    if (externalSignal?.aborted) {
      throw (
        externalSignal.reason ??
        new DOMException("The operation was aborted.", "AbortError")
      );
    }
  }

  if (lastStatusResponse) {
    return {
      ok: false,
      response: lastStatusResponse,
      attempts: attemptsMade,
      exhaustedRetries: true,
      stoppedByDeadline,
      totalTimeoutMs,
    };
  }

  if (lastTimedOut) {
    const limitMs =
      lastHitTotalLimit || stoppedByDeadline
        ? totalTimeoutMs
        : lastAttemptTimeoutMs;
    throw new RetryFetchError(
      `timed out after ${formatDuration(limitMs)} (after ${formatAttempts(attemptsMade)})`,
      attemptsMade,
      true,
      stoppedByDeadline || lastHitTotalLimit,
      { cause: lastError },
    );
  }

  throw new RetryFetchError(
    `${errorMessage(lastError)} (${formatAttemptSuffix(attemptsMade, stoppedByDeadline, totalTimeoutMs)})`,
    attemptsMade,
    false,
    stoppedByDeadline,
    { cause: lastError },
  );
}

/** Download a release archive's bytes using the shared retry and timeout rules.
 *  Throws a plain `Error` naming the asset and the failure (including how many
 *  attempts were made when retried). */
export async function downloadAssetBytes(
  asset: { name: string; browser_download_url: string },
  options: {
    fetch: FetchLike;
    userAgent: string;
    warn?: (line: string) => void;
    retry?: RetryOptions;
  },
): Promise<Uint8Array> {
  const { fetch: fetchFn, userAgent, warn, retry } = options;
  const retryOptions: RetryOptions = {
    ...retry,
    onRetry: (info) => {
      warn?.(
        `download ${asset.name}: ${info.reason} (attempt ${info.attempt} of ${info.maxAttempts}); retrying in ${formatDuration(info.delayMs)}`,
      );
      retry?.onRetry?.(info);
    },
  };
  let result: RetryFetchResult<Uint8Array>;
  try {
    result = await retryFetch(
      fetchFn,
      asset.browser_download_url,
      { headers: { "user-agent": userAgent } },
      async (res) => new Uint8Array(await res.arrayBuffer()),
      retryOptions,
    );
  } catch (err) {
    if (err instanceof RetryFetchError) {
      throw new Error(`download ${asset.name}: ${err.message}`, { cause: err });
    }
    throw err;
  }
  if (!result.ok) {
    throw new Error(`download ${asset.name} ${formatHttpFailure(result)}`);
  }
  return result.body;
}
