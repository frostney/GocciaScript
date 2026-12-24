/** Shared retry and timeout rules for every HTTP request
 *  `scripts/fetch-binaries.ts` makes: GitHub's release lookups, the live
 *  site's version list on fallback, and every release archive download
 *  (#2972).
 *
 *  Server errors (`500`, `502`, `503`, `504`), `429`, timeouts, and network
 *  errors (while connecting or while reading the response body) are tried up
 *  to `DEFAULT_MAX_ATTEMPTS` times with doubling pauses (`1s`, `2s`, `4s`), or
 *  after the server's `Retry-After` when that is longer. An attempt waits at
 *  most `DEFAULT_ATTEMPT_TIMEOUT_MS` for an answer and, once answered, for each
 *  next part of its body, so a body that keeps arriving is never cut, however
 *  slow; no attempt or pause starts once `DEFAULT_TOTAL_TIMEOUT_MS` has passed.
 *  Client errors such as `401`, `403`, and `404` are returned after one
 *  attempt without retrying, except a `404` the caller asks to wait out
 *  (`notFoundWaitMs`, #3134): that one is asked again every
 *  `DEFAULT_NOT_FOUND_PAUSE_MS` until the wait is over. Each request of such a
 *  wait is a whole request under the rules above, so a request that keeps
 *  failing through a `404` wait of 60 s gives up after at most about two and
 *  a half minutes: the wait, then its last request's own 60 s and that
 *  request's last attempt's 30 s. */

/** HTTP statuses that usually clear on a quick retry. */
export const RETRYABLE_STATUSES: ReadonlySet<number> = new Set([
  429, 500, 502, 503, 504,
]);

/** Default number of total attempts for one logical request (1 initial + 3 retries). */
export const DEFAULT_MAX_ATTEMPTS = 4;

/** Default pause after the first failed attempt; doubles after each retry (1s, 2s, 4s). */
export const DEFAULT_INITIAL_DELAY_MS = 1_000;

/** Default time an attempt waits for an answer, and then for each next part
 *  of the body (a stall, not a cap on a slow download). */
export const DEFAULT_ATTEMPT_TIMEOUT_MS = 30_000;

/** Default time after which no attempt or pause starts for one logical
 *  request. */
export const DEFAULT_TOTAL_TIMEOUT_MS = 60_000;

/** Default pause between the requests of a `404` wait (`notFoundWaitMs`). */
export const DEFAULT_NOT_FOUND_PAUSE_MS = 5_000;

export type FetchLike = (url: string, init: RequestInit) => Promise<Response>;

export type RetryAttemptInfo = {
  attempt: number;
  maxAttempts: number;
  delayMs: number;
  reason: string;
  /** True when the pause is the server's `Retry-After`, longer than the
   *  backoff. */
  retryAfter: boolean;
};

export type NotFoundWaitInfo = {
  /** Time since the first request of the wait. */
  waitedMs: number;
  /** How long the caller asked to wait. */
  waitMs: number;
  /** The pause before the next request. */
  delayMs: number;
};

export type RetryOptions = {
  maxAttempts?: number;
  initialDelayMs?: number;
  attemptTimeoutMs?: number;
  totalTimeoutMs?: number;
  isRetryableStatus?: (status: number) => boolean;
  onRetry?: (info: RetryAttemptInfo) => void;
  /** Keep asking a `404` for this long (default 0: a `404` is final). Each
   *  request of the wait is a whole request under the rules above. */
  notFoundWaitMs?: number;
  notFoundPauseMs?: number;
  onNotFound?: (info: NotFoundWaitInfo) => void;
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
  /** The server's `Retry-After` when it asked for a pause past the total
   *  time limit, which stopped the retries. */
  retryAfterMs?: number;
  /** Set when a `404` was waited out (`notFoundWaitMs`) and never went away:
   *  how long the requests went on and how many there were. */
  notFound?: { waitedMs: number; requests: number };
};

export type RetryFetchResult<T> = RetryFetchSuccess<T> | RetryFetchFailure;

/** Network or timeout failure after every allowed attempt within the time limit. */
export class RetryFetchError extends Error {
  constructor(
    message: string,
    readonly attempts: number,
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

function formatAttempts(attempts: number): string {
  return `${attempts} ${attempts === 1 ? "attempt" : "attempts"}`;
}

export function formatDuration(ms: number): string {
  return ms % 1_000 === 0 ? `${ms / 1_000}s` : `${ms}ms`;
}

function formatAttemptSuffix(
  attempts: number,
  stoppedByDeadline: boolean,
  totalTimeoutMs: number,
): string {
  return stoppedByDeadline
    ? `after ${formatAttempts(attempts)}, ${formatDuration(totalTimeoutMs)} limit reached`
    : `after ${formatAttempts(attempts)}`;
}

/** A measured duration in whole seconds, for log lines. */
export function formatElapsed(ms: number): string {
  return `${Math.round(ms / 1_000)}s`;
}

/** What follows the status of an unsuccessful response: nothing when it was
 *  asked once, else ` (…)` with how many times it was asked, why it stopped
 *  early, or how long a `404` was waited out. */
export function formatFailureDetail(result: RetryFetchFailure): string {
  if (result.notFound) {
    return ` (still missing after asking for ${formatElapsed(result.notFound.waitedMs)}, ${result.notFound.requests} requests)`;
  }
  if (result.retryAfterMs !== undefined) {
    return ` (after ${formatAttempts(result.attempts)}; its Retry-After of ${formatElapsed(result.retryAfterMs)} would pass the ${formatDuration(result.totalTimeoutMs)} limit)`;
  }
  if (!result.exhaustedRetries && result.attempts === 1) return "";
  return ` (${formatAttemptSuffix(result.attempts, result.stoppedByDeadline, result.totalTimeoutMs)})`;
}

/** Format an unsuccessful HTTP response: plain `HTTP <status>` when not
 *  retried, or with `formatFailureDetail`'s note. */
export function formatHttpFailure(result: RetryFetchFailure): string {
  return `${formatHttpStatus(result.response)}${formatFailureDetail(result)}`;
}

/** The warning line for one retry: `<subject>: <reason> (attempt n of m);
 *  retrying in <pause>`, with `detail` after the reason when given. */
export function formatRetryLine(
  subject: string,
  info: RetryAttemptInfo,
  detail?: string,
): string {
  return `${subject}: ${info.reason}${detail ? ` ${detail}` : ""} (attempt ${info.attempt} of ${info.maxAttempts}); retrying in ${formatElapsed(info.delayMs)}${info.retryAfter ? ", as its Retry-After asks" : ""}`;
}

/** The pause a `Retry-After` header asks for, in milliseconds: delay-seconds
 *  or an HTTP date. `undefined` when absent or unreadable. */
export function parseRetryAfter(
  value: string | null,
  now: number,
): number | undefined {
  if (value === null) return undefined;
  const text = value.trim();
  if (/^\d+$/.test(text)) return Number(text) * 1_000;
  const date = Date.parse(text);
  if (Number.isNaN(date)) return undefined;
  return Math.max(0, date - now);
}

function defaultSleep(ms: number): Promise<void> {
  return new Promise((resolve) => setTimeout(resolve, ms));
}

function errorMessage(err: unknown): string {
  if (err instanceof Error && err.message) return err.message;
  return String(err);
}

/** `body` read part by part, calling `onPart` for each, and cancelled once
 *  `signal` aborts. */
function watchBody(
  body: ReadableStream<Uint8Array>,
  signal: AbortSignal,
  onPart: () => void,
): ReadableStream<Uint8Array> {
  const source = body.getReader();
  const stop = () => {
    source.cancel(signal.reason).catch(() => {});
  };
  signal.addEventListener("abort", stop, { once: true });
  return new ReadableStream<Uint8Array>({
    async pull(out) {
      const part = await source.read();
      if (signal.aborted) {
        out.error(signal.reason);
      } else if (part.done) {
        signal.removeEventListener("abort", stop);
        out.close();
      } else {
        onPart();
        out.enqueue(part.value);
      }
    },
    cancel(reason) {
      signal.removeEventListener("abort", stop);
      return source.cancel(reason);
    },
  });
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

function throwIfAborted(signal: AbortSignal | undefined): void {
  if (signal?.aborted) {
    throw (
      signal.reason ??
      new DOMException("The operation was aborted.", "AbortError")
    );
  }
}

/** Run `fetchFn(url, init)` and read an OK response's body with `readBody`,
 *  retrying transient HTTP errors, timeouts, and network errors within the
 *  configured attempt and total-time bounds, and asking a `404` again for
 *  `notFoundWaitMs` when the caller set it.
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
  const notFoundWaitMs = resolveNumericOption(
    "notFoundWaitMs",
    options.notFoundWaitMs,
    0,
    0,
  );
  const notFoundPauseMs = resolveNumericOption(
    "notFoundPauseMs",
    options.notFoundPauseMs,
    DEFAULT_NOT_FOUND_PAUSE_MS,
    0,
  );
  const now = options.now ?? Date.now;
  const sleep = options.sleep ?? defaultSleep;
  const externalSignal = init.signal ?? undefined;
  const started = now();
  for (let requests = 1; ; requests++) {
    const result = await retryTransient(fetchFn, url, init, readBody, options);
    if (result.ok || result.response.status !== 404 || notFoundWaitMs === 0) {
      return result;
    }
    const waitedMs = now() - started;
    if (waitedMs >= notFoundWaitMs) {
      return { ...result, notFound: { waitedMs, requests } };
    }
    // The last pause is shortened so the final request lands at the end of
    // the wait, not a pause before it.
    const delayMs = Math.min(notFoundPauseMs, notFoundWaitMs - waitedMs);
    options.onNotFound?.({ waitedMs, waitMs: notFoundWaitMs, delayMs });
    await sleep(delayMs);
    throwIfAborted(externalSignal);
  }
}

/** One logical request under the transient-error rules: the attempts, their
 *  time limits and the pauses between them. */
async function retryTransient<T>(
  fetchFn: FetchLike,
  url: string,
  init: RequestInit,
  readBody: (response: Response) => Promise<T>,
  options: RetryOptions,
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
  throwIfAborted(externalSignal);

  const deadline = now() + totalTimeoutMs;
  let attemptsMade = 0;
  let lastStatusResponse: Response | null = null;
  let lastError: unknown = null;
  let lastTimedOut = false;
  let lastHitTotalLimit = false;
  let lastAttemptTimeoutMs = attemptTimeoutMs;
  let lastStalled = false;
  let stoppedByDeadline = false;
  let retryAfterMs: number | undefined;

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
    let stalled = false;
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

    // Until the answer comes, the timer bounds the wait for it (and the total
    // limit); after that, each part of the body re-arms it, so only a body
    // that stops arriving for `attemptTimeoutMs` is cut.
    let timer: ReturnType<typeof setTimeout> | undefined;
    const arm = (ms: number, reason: () => Error) => {
      clearTimeout(timer);
      timer = setTimeout(() => {
        timedOut = true;
        const error = reason();
        controller.abort(error);
        onAbortReject?.(error);
      }, ms);
    };
    const stallMessage = () => {
      stalled = true;
      return new Error(
        `stalled: no data for ${formatDuration(attemptTimeoutMs)} while reading the body`,
      );
    };
    arm(
      effectiveTimeoutMs,
      () =>
        new Error(
          `timed out after ${formatDuration(hitTotalIfTimedOut ? totalTimeoutMs : effectiveTimeoutMs)}`,
        ),
    );

    let attemptOutcome:
      | { kind: "ok"; response: Response; body: T }
      | { kind: "non-retryable-status"; response: Response }
      | { kind: "retryable-status"; response: Response }
      | { kind: "error"; error: unknown; timedOut: boolean; stalled: boolean };

    try {
      const work = (async () => {
        const res = await fetchFn(url, { ...init, signal: controller.signal });
        // An answer that comes after the attempt ended (from a `fetchFn`
        // that ignores its signal) is dropped, not read.
        if (controller.signal.aborted) {
          cancelBody(res);
          throw controller.signal.reason;
        }
        if (!res.ok) {
          cancelBody(res);
          return isRetryableStatus(res.status)
            ? ({ kind: "retryable-status", response: res } as const)
            : ({ kind: "non-retryable-status", response: res } as const);
        }
        arm(attemptTimeoutMs, stallMessage);
        // Read the body through a reader of our own, so that ending the
        // attempt cancels it even when `fetchFn` ignores its signal (Bun
        // 1.3's `pipeThrough` ignores its `signal` option).
        const watched = res.body
          ? new Response(
              watchBody(res.body, controller.signal, () =>
                arm(attemptTimeoutMs, stallMessage),
              ),
              // No headers: the body is already decoded, so a copied
              // Content-Encoding would be wrong; callers read `response`.
              { status: res.status, statusText: res.statusText },
            )
          : res;
        const body = await readBody(watched);
        return { kind: "ok", response: res, body } as const;
      })();
      // Prevent an unhandled rejection if the timeout race rejects first.
      work.catch(() => {});
      attemptOutcome = await Promise.race([work, abortPromise]);
    } catch (err) {
      if (externalSignal?.aborted) {
        throw err;
      }
      attemptOutcome = { kind: "error", error: err, timedOut, stalled };
    } finally {
      clearTimeout(timer);
      externalSignal?.removeEventListener("abort", onExternalAbort);
      // End whatever of the attempt is still running: a `fetchFn` still
      // waiting for an answer, or a body `watchBody` is reading (which this
      // cancels). After a whole body this changes nothing.
      if (!controller.signal.aborted)
        controller.abort(new Error("attempt ended"));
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
    let askedPauseMs: number | undefined;
    if (attemptOutcome.kind === "retryable-status") {
      lastStatusResponse = attemptOutcome.response;
      lastError = null;
      lastTimedOut = false;
      lastStalled = false;
      lastHitTotalLimit = false;
      retryReason = formatHttpStatus(attemptOutcome.response);
      askedPauseMs = parseRetryAfter(
        attemptOutcome.response.headers.get("retry-after"),
        now(),
      );
    } else {
      lastStatusResponse = null;
      lastError = attemptOutcome.error;
      lastTimedOut = attemptOutcome.timedOut;
      lastStalled = attemptOutcome.stalled;
      lastHitTotalLimit =
        attemptOutcome.timedOut &&
        !attemptOutcome.stalled &&
        hitTotalIfTimedOut;
      retryReason = errorMessage(attemptOutcome.error);
    }

    if (attempt >= maxAttempts) {
      break;
    }

    const backoffMs = initialDelayMs * 2 ** (attempt - 1);
    const delayMs = Math.max(backoffMs, askedPauseMs ?? 0);
    const remainingAfter = deadline - now();
    if (remainingAfter <= delayMs) {
      stoppedByDeadline = true;
      if (delayMs > backoffMs) retryAfterMs = delayMs;
      break;
    }
    options.onRetry?.({
      attempt,
      maxAttempts,
      delayMs,
      reason: retryReason,
      retryAfter: delayMs > backoffMs,
    });
    await sleep(delayMs);
    throwIfAborted(externalSignal);
  }

  if (lastStatusResponse) {
    return {
      ok: false,
      response: lastStatusResponse,
      attempts: attemptsMade,
      exhaustedRetries: true,
      stoppedByDeadline,
      totalTimeoutMs,
      ...(retryAfterMs === undefined ? {} : { retryAfterMs }),
    };
  }

  if (lastTimedOut && !lastStalled) {
    const limitMs =
      lastHitTotalLimit || stoppedByDeadline
        ? totalTimeoutMs
        : lastAttemptTimeoutMs;
    throw new RetryFetchError(
      `timed out after ${formatDuration(limitMs)} (after ${formatAttempts(attemptsMade)})`,
      attemptsMade,
      { cause: lastError },
    );
  }

  throw new RetryFetchError(
    `${errorMessage(lastError)} (${formatAttemptSuffix(attemptsMade, stoppedByDeadline, totalTimeoutMs)})`,
    attemptsMade,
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
      warn?.(formatRetryLine(`download ${asset.name}`, info));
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
