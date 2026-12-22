import { afterEach, describe, expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import path from "node:path";

import {
  NIGHTLY_NOT_FOUND_WAIT_MS,
  USER_AGENT,
} from "../../scripts/lib/release-lookup";
import {
  DEFAULT_ATTEMPT_TIMEOUT_MS,
  DEFAULT_INITIAL_DELAY_MS,
  DEFAULT_MAX_ATTEMPTS,
  DEFAULT_NOT_FOUND_PAUSE_MS,
  DEFAULT_TOTAL_TIMEOUT_MS,
  downloadAssetBytes,
  formatHttpFailure,
  formatRetryLine,
  parseRetryAfter,
  RETRYABLE_STATUSES,
  RetryFetchError,
  retryFetch,
} from "../../scripts/lib/retry-fetch";

/** Retry and timeout rules shared by `scripts/fetch-binaries.ts` and
 *  `scripts/lib/release-lookup.ts` (#2972). */

function fakeClock() {
  let time = 0;
  const delays: number[] = [];
  return {
    now: () => time,
    sleep: async (ms: number) => {
      delays.push(ms);
      time += ms;
    },
    advance: (ms: number) => {
      time += ms;
    },
    delays,
  };
}

describe("retryFetch defaults and documentation", () => {
  test("default constants match website/README.md", () => {
    expect(DEFAULT_MAX_ATTEMPTS).toBe(4);
    expect(DEFAULT_INITIAL_DELAY_MS).toBe(1_000);
    expect(DEFAULT_ATTEMPT_TIMEOUT_MS).toBe(30_000);
    expect(DEFAULT_TOTAL_TIMEOUT_MS).toBe(60_000);
    expect([...RETRYABLE_STATUSES].sort((a, b) => a - b)).toEqual([
      429, 500, 502, 503, 504,
    ]);

    const readme = readFileSync(
      path.resolve(import.meta.dir, "../../README.md"),
      "utf8",
    );
    const text = readme.replace(/\s+/g, " ");
    expect(text).toContain(
      `up to ${DEFAULT_MAX_ATTEMPTS} attempts with growing pauses`,
    );
    expect(text).toContain(
      `starts no attempt or pause once ${DEFAULT_TOTAL_TIMEOUT_MS / 1_000} seconds have passed`,
    );
    expect(text).toContain(
      `An attempt waits at most ${DEFAULT_ATTEMPT_TIMEOUT_MS / 1_000} seconds for an answer and then for each next part of its body`,
    );
    expect(text).toContain(
      `asked again every ${DEFAULT_NOT_FOUND_PAUSE_MS / 1_000} seconds for up to ${NIGHTLY_NOT_FOUND_WAIT_MS / 1_000} seconds`,
    );
    expect(text).toContain("A released version's `404` is asked once.");
  });
});

describe("retryFetch status handling", () => {
  for (const [status, statusText] of [
    [500, "Internal Server Error"],
    [502, "Bad Gateway"],
    [503, "Service Unavailable"],
    [504, "Gateway Time-out"],
    [429, "Too Many Requests"],
  ] as const) {
    test(`retries HTTP ${status} and succeeds when the next attempt returns 200`, async () => {
      const clock = fakeClock();
      let calls = 0;
      const result = await retryFetch(
        async () => {
          calls++;
          if (calls === 1) return new Response("fail", { status, statusText });
          return new Response("ok", { status: 200, statusText: "OK" });
        },
        "https://example.test/resource",
        {},
        (res) => res.text(),
        { now: clock.now, sleep: clock.sleep },
      );

      expect(result.ok).toBe(true);
      if (result.ok) {
        expect(result.body).toBe("ok");
        expect(result.attempts).toBe(2);
      }
      expect(calls).toBe(2);
      expect(clock.delays).toEqual([1_000]);
    });
  }

  test("502 on every attempt fails after DEFAULT_MAX_ATTEMPTS with growing pauses within the total time limit", async () => {
    const clock = fakeClock();
    let calls = 0;
    const retries: number[] = [];
    const result = await retryFetch(
      async () => {
        calls++;
        return new Response("Bad Gateway", {
          status: 502,
          statusText: "Bad Gateway",
        });
      },
      "https://example.test/resource",
      {},
      (res) => res.text(),
      {
        now: clock.now,
        sleep: clock.sleep,
        onRetry: (info) => retries.push(info.attempt),
      },
    );

    expect(result.ok).toBe(false);
    if (!result.ok) {
      expect(result.attempts).toBe(DEFAULT_MAX_ATTEMPTS);
      expect(result.exhaustedRetries).toBe(true);
      expect(result.stoppedByDeadline).toBe(false);
      expect(formatHttpFailure(result)).toBe(
        `HTTP 502 Bad Gateway (after ${DEFAULT_MAX_ATTEMPTS} attempts)`,
      );
    }
    expect(calls).toBe(DEFAULT_MAX_ATTEMPTS);
    expect(clock.delays).toEqual([1_000, 2_000, 4_000]);
    expect(clock.now()).toBeLessThan(DEFAULT_TOTAL_TIMEOUT_MS);
    expect(retries).toEqual([1, 2, 3]);
  });

  for (const [status, statusText] of [
    [400, "Bad Request"],
    [401, "Unauthorized"],
    [403, "Forbidden"],
    [404, "Not Found"],
    [501, "Not Implemented"],
  ] as const) {
    test(`does not retry HTTP ${status}: asks once`, async () => {
      const clock = fakeClock();
      let calls = 0;
      const result = await retryFetch(
        async () => {
          calls++;
          return new Response("no", { status, statusText });
        },
        "https://example.test/resource",
        {},
        (res) => res.text(),
        { now: clock.now, sleep: clock.sleep },
      );

      expect(result.ok).toBe(false);
      if (!result.ok) {
        expect(result.attempts).toBe(1);
        expect(result.exhaustedRetries).toBe(false);
        expect(formatHttpFailure(result)).toBe(`HTTP ${status} ${statusText}`);
      }
      expect(calls).toBe(1);
      expect(clock.delays).toEqual([]);
    });
  }
});

describe("retryFetch network errors and body-read failures", () => {
  test("retries a network error and succeeds on recovery", async () => {
    const clock = fakeClock();
    let calls = 0;
    const result = await retryFetch(
      async () => {
        calls++;
        if (calls < 3) throw new TypeError("fetch failed");
        return new Response("recovered", { status: 200 });
      },
      "https://example.test/resource",
      {},
      (res) => res.text(),
      { now: clock.now, sleep: clock.sleep },
    );

    expect(result.ok).toBe(true);
    if (result.ok) {
      expect(result.body).toBe("recovered");
      expect(result.attempts).toBe(3);
    }
    expect(clock.delays).toEqual([1_000, 2_000]);
  });

  test("network error on every attempt throws RetryFetchError naming the attempt count", async () => {
    const clock = fakeClock();
    let calls = 0;
    const cause = new TypeError("socket hang up");
    let caught: unknown;
    try {
      await retryFetch(
        async () => {
          calls++;
          throw cause;
        },
        "https://example.test/resource",
        {},
        (res) => res.text(),
        { now: clock.now, sleep: clock.sleep },
      );
    } catch (err) {
      caught = err;
    }

    expect(calls).toBe(DEFAULT_MAX_ATTEMPTS);
    expect(clock.delays).toEqual([1_000, 2_000, 4_000]);
    expect(caught).toBeInstanceOf(RetryFetchError);
    expect((caught as RetryFetchError).message).toBe(
      `socket hang up (after ${DEFAULT_MAX_ATTEMPTS} attempts)`,
    );
    expect((caught as RetryFetchError).attempts).toBe(DEFAULT_MAX_ATTEMPTS);
    expect((caught as RetryFetchError).cause).toBe(cause);
  });

  test("retries when reading the response body fails mid-transfer", async () => {
    const clock = fakeClock();
    let calls = 0;
    const result = await retryFetch(
      async () => {
        calls++;
        return new Response("payload", { status: 200 });
      },
      "https://example.test/resource",
      {},
      async (res) => {
        if (calls === 1) throw new Error("connection reset while reading body");
        return res.text();
      },
      { now: clock.now, sleep: clock.sleep },
    );

    expect(result.ok).toBe(true);
    if (result.ok) {
      expect(result.body).toBe("payload");
      expect(result.attempts).toBe(2);
    }
    expect(clock.delays).toEqual([1_000]);
  });

  test("does not retry when the caller's own signal aborts", async () => {
    const clock = fakeClock();
    const controller = new AbortController();
    controller.abort(new Error("caller cancelled"));
    let calls = 0;
    await expect(
      retryFetch(
        async () => {
          calls++;
          return new Response("ok");
        },
        "https://example.test/resource",
        { signal: controller.signal },
        (res) => res.text(),
        { now: clock.now, sleep: clock.sleep },
      ),
    ).rejects.toThrow("caller cancelled");
    expect(calls).toBe(0);
  });
});

describe("retryFetch time limits", () => {
  test("stops retrying early when remaining time cannot fit the next pause", async () => {
    const clock = fakeClock();
    let calls = 0;
    const result = await retryFetch(
      async () => {
        calls++;
        // Each slow 504 consumes 29 seconds of the 60-second total budget.
        clock.advance(29_000);
        return new Response("Gateway Time-out", {
          status: 504,
          statusText: "Gateway Time-out",
        });
      },
      "https://example.test/resource",
      {},
      (res) => res.text(),
      { now: clock.now, sleep: clock.sleep },
    );

    // Attempt 1 ends at 29s (31s left > 1s pause -> sleeps 1s -> 30s).
    // Attempt 2 ends at 59s (1s left <= 2s pause -> stops without overshooting 60s).
    expect(calls).toBe(2);
    expect(clock.delays).toEqual([1_000]);
    expect(clock.now()).toBeLessThanOrEqual(DEFAULT_TOTAL_TIMEOUT_MS);
    expect(result.ok).toBe(false);
    if (!result.ok) {
      expect(result.attempts).toBe(2);
      expect(result.stoppedByDeadline).toBe(true);
      expect(formatHttpFailure(result)).toBe(
        "HTTP 504 Gateway Time-out (after 2 attempts, 60s limit reached)",
      );
    }
  });

  test("aborts a hung request that never answers within the total time limit", async () => {
    let calls = 0;
    let abortedSignals = 0;
    const started = Date.now();
    await expect(
      retryFetch(
        (_url, init) => {
          calls++;
          return new Promise((_resolve, reject) => {
            init.signal?.addEventListener("abort", () => {
              abortedSignals++;
              reject(init.signal?.reason);
            });
          });
        },
        "https://example.test/hang",
        {},
        (res) => res.text(),
        {
          maxAttempts: 4,
          initialDelayMs: 10,
          attemptTimeoutMs: 200,
          totalTimeoutMs: 550,
        },
      ),
    ).rejects.toThrow(/timed out after 550ms \(after [23] attempts\)/);
    const elapsed = Date.now() - started;
    expect(calls).toBeGreaterThanOrEqual(2);
    expect(abortedSignals).toBe(calls);
    expect(elapsed).toBeLessThan(3_000);
  });

  test("recovers when attempt 1 hangs past attemptTimeoutMs and attempt 2 answers", async () => {
    let calls = 0;
    const result = await retryFetch(
      (_url, init) => {
        calls++;
        if (calls === 1) {
          return new Promise((_resolve, reject) => {
            init.signal?.addEventListener("abort", () =>
              reject(init.signal?.reason),
            );
          });
        }
        return Promise.resolve(new Response("back", { status: 200 }));
      },
      "https://example.test/recover",
      {},
      (res) => res.text(),
      {
        maxAttempts: 3,
        initialDelayMs: 5,
        attemptTimeoutMs: 30,
        totalTimeoutMs: 500,
      },
    );

    expect(result.ok).toBe(true);
    if (result.ok) {
      expect(result.body).toBe("back");
      expect(result.attempts).toBe(2);
    }
  });
});

describe("downloadAssetBytes", () => {
  const ASSET = {
    name: "gocciascript-nightly-linux-x64.tar.gz",
    browser_download_url:
      "https://github.com/frostney/GocciaScript/releases/download/nightly/gocciascript-nightly-linux-x64.tar.gz",
  };

  test("504 then 200 succeeds and returns the downloaded bytes", async () => {
    const clock = fakeClock();
    const warnings: string[] = [];
    let calls = 0;
    const expected = new Uint8Array([1, 2, 3, 4]);
    const bytes = await downloadAssetBytes(ASSET, {
      fetch: async () => {
        calls++;
        if (calls === 1) {
          return new Response("Gateway Time-out", {
            status: 504,
            statusText: "Gateway Time-out",
          });
        }
        return new Response(expected, { status: 200 });
      },
      userAgent: USER_AGENT,
      warn: (line) => warnings.push(line),
      retry: { now: clock.now, sleep: clock.sleep },
    });

    expect(bytes).toEqual(expected);
    expect(calls).toBe(2);
    expect(warnings).toEqual([
      `download ${ASSET.name}: HTTP 504 Gateway Time-out (attempt 1 of ${DEFAULT_MAX_ATTEMPTS}); retrying in 1s`,
    ]);
  });

  test("502 on every attempt fails naming the asset and the attempt count", async () => {
    const clock = fakeClock();
    let calls = 0;
    await expect(
      downloadAssetBytes(ASSET, {
        fetch: async () => {
          calls++;
          return new Response("Bad Gateway", {
            status: 502,
            statusText: "Bad Gateway",
          });
        },
        userAgent: USER_AGENT,
        retry: { now: clock.now, sleep: clock.sleep },
      }),
    ).rejects.toThrow(
      new Error(
        `download ${ASSET.name} HTTP 502 Bad Gateway (after ${DEFAULT_MAX_ATTEMPTS} attempts)`,
      ),
    );
    expect(calls).toBe(DEFAULT_MAX_ATTEMPTS);
    expect(clock.delays).toEqual([1_000, 2_000, 4_000]);
  });

  test("404 is asked once and throws without a retry count", async () => {
    const clock = fakeClock();
    let calls = 0;
    await expect(
      downloadAssetBytes(ASSET, {
        fetch: async () => {
          calls++;
          return new Response("Not Found", {
            status: 404,
            statusText: "Not Found",
          });
        },
        userAgent: USER_AGENT,
        retry: { now: clock.now, sleep: clock.sleep },
      }),
    ).rejects.toThrow(new Error(`download ${ASSET.name} HTTP 404 Not Found`));
    expect(calls).toBe(1);
    expect(clock.delays).toEqual([]);
  });

  describe("against a real local HTTP server that stalls", () => {
    let server: ReturnType<typeof Bun.serve> | null = null;
    afterEach(() => {
      server?.stop(true);
      server = null;
    });

    test("cuts off a server that never answers headers within the total time limit", async () => {
      let seen = 0;
      server = Bun.serve({
        hostname: "127.0.0.1",
        port: 0,
        fetch() {
          seen++;
          return new Promise(() => {});
        },
      });
      const started = Date.now();
      await expect(
        downloadAssetBytes(
          {
            name: ASSET.name,
            browser_download_url: `http://127.0.0.1:${server.port}/archive.tar.gz`,
          },
          {
            fetch: (url, init) => fetch(url, init),
            userAgent: USER_AGENT,
            retry: {
              maxAttempts: 4,
              initialDelayMs: 10,
              attemptTimeoutMs: 250,
              totalTimeoutMs: 650,
            },
          },
        ),
      ).rejects.toThrow(
        new RegExp(
          `download ${ASSET.name.replaceAll(".", "\\.")}: timed out after 650ms \\(after \\d+ attempts?\\)`,
        ),
      );
      expect(seen).toBeGreaterThanOrEqual(2);
      expect(Date.now() - started).toBeLessThan(4_000);
    });

    test("cuts off a server that stalls mid-body and recovers on retry", async () => {
      let seen = 0;
      const expected = new Uint8Array([9, 8, 7, 6]);
      server = Bun.serve({
        hostname: "127.0.0.1",
        port: 0,
        fetch() {
          seen++;
          if (seen === 1) {
            return new Response(
              new ReadableStream({
                start(controller) {
                  controller.enqueue(new Uint8Array([1, 2]));
                  // Leave the stream open without closing.
                },
              }),
              { status: 200 },
            );
          }
          return new Response(expected, { status: 200 });
        },
      });
      const bytes = await downloadAssetBytes(
        {
          name: ASSET.name,
          browser_download_url: `http://127.0.0.1:${server.port}/archive.tar.gz`,
        },
        {
          fetch: (url, init) => fetch(url, init),
          userAgent: USER_AGENT,
          retry: {
            maxAttempts: 3,
            initialDelayMs: 10,
            attemptTimeoutMs: 200,
            totalTimeoutMs: 3_000,
          },
        },
      );
      expect(bytes).toEqual(expected);
      expect(seen).toBe(2);
    });
  });
});

describe("a slow body and Retry-After", () => {
  /** A body of `parts` one-byte parts, `gapMs` apart, that stops for
   *  `stallMs` after `stallAfter` parts. */
  function trickle(
    parts: number,
    gapMs: number,
    stall?: { after: number; ms: number },
  ): ReadableStream<Uint8Array> {
    let sent = 0;
    return new ReadableStream<Uint8Array>({
      async pull(controller) {
        if (sent >= parts) {
          controller.close();
          return;
        }
        await Bun.sleep(stall && sent === stall.after ? stall.ms : gapMs);
        controller.enqueue(new Uint8Array([sent++]));
      },
    });
  }

  test("a body that keeps arriving is read whole, past the attempt and total limits", async () => {
    let calls = 0;
    const result = await retryFetch(
      async () => {
        calls++;
        return new Response(trickle(30, 20), { status: 200 });
      },
      "https://example.test/slow",
      {},
      async (res) => new Uint8Array(await res.arrayBuffer()),
      { attemptTimeoutMs: 200, totalTimeoutMs: 100, initialDelayMs: 1 },
    );

    expect(result.ok).toBe(true);
    if (result.ok) {
      expect(result.body).toHaveLength(30);
      expect(result.attempts).toBe(1);
    }
    expect(calls).toBe(1);
  });

  test("a body that stops arriving for the attempt limit is cut and asked again", async () => {
    let calls = 0;
    const reasons: string[] = [];
    const result = await retryFetch(
      async () => {
        calls++;
        return calls === 1
          ? new Response(trickle(4, 5, { after: 2, ms: 1_000 }), {
              status: 200,
            })
          : new Response("whole", { status: 200 });
      },
      "https://example.test/stall",
      {},
      (res) => res.text(),
      {
        attemptTimeoutMs: 200,
        totalTimeoutMs: 3_000,
        initialDelayMs: 1,
        onRetry: (info) => reasons.push(info.reason),
      },
    );

    expect(result.ok).toBe(true);
    if (result.ok) expect(result.body).toBe("whole");
    expect(calls).toBe(2);
    expect(reasons).toEqual([
      "stalled: no data for 200ms while reading the body",
    ]);
  });

  test("a 429 with Retry-After waits as long as it asks before asking again", async () => {
    const clock = fakeClock();
    const reasons: string[] = [];
    const lines: string[] = [];
    let calls = 0;
    const result = await retryFetch(
      async () => {
        calls++;
        return calls === 1
          ? new Response("slow down", {
              status: 429,
              statusText: "Too Many Requests",
              headers: { "retry-after": "5" },
            })
          : new Response("ok", { status: 200 });
      },
      "https://example.test/limited",
      {},
      (res) => res.text(),
      {
        now: clock.now,
        sleep: clock.sleep,
        onRetry: (info) => {
          reasons.push(info.reason);
          lines.push(formatRetryLine("release list", info));
        },
      },
    );

    expect(result.ok).toBe(true);
    expect(calls).toBe(2);
    expect(clock.delays).toEqual([5_000]);
    expect(reasons).toEqual(["HTTP 429 Too Many Requests"]);
    expect(lines).toEqual([
      "release list: HTTP 429 Too Many Requests (attempt 1 of 4); retrying in 5s, as its Retry-After asks",
    ]);
  });

  test("a Retry-After past the total limit ends the request at once, naming it", async () => {
    const clock = fakeClock();
    let calls = 0;
    const result = await retryFetch(
      async () => {
        calls++;
        return new Response("slow down", {
          status: 429,
          statusText: "Too Many Requests",
          headers: { "retry-after": "120" },
        });
      },
      "https://example.test/limited",
      {},
      (res) => res.text(),
      { now: clock.now, sleep: clock.sleep },
    );

    expect(calls).toBe(1);
    expect(clock.delays).toEqual([]);
    expect(result.ok).toBe(false);
    if (!result.ok) {
      expect(formatHttpFailure(result)).toBe(
        `HTTP 429 Too Many Requests (after 1 attempt; its Retry-After of 120s would pass the ${DEFAULT_TOTAL_TIMEOUT_MS / 1_000}s limit)`,
      );
    }
  });

  test("a stalled body is cancelled even when fetch ignores the abort signal", async () => {
    let cancelled = false;
    let calls = 0;
    const result = await retryFetch(
      async () => {
        calls++;
        if (calls > 1) return new Response("whole", { status: 200 });
        let sent = false;
        // A body that sends one part and then never another, from a
        // fetch that never looks at its signal.
        const body = new ReadableStream<Uint8Array>({
          pull(controller) {
            if (!sent) {
              sent = true;
              controller.enqueue(new Uint8Array([1]));
            }
            return new Promise(() => {});
          },
          cancel() {
            cancelled = true;
          },
        });
        return new Response(body, { status: 200 });
      },
      "https://example.test/stall",
      {},
      (res) => res.text(),
      { attemptTimeoutMs: 50, totalTimeoutMs: 2_000, initialDelayMs: 1 },
    );

    expect(result.ok).toBe(true);
    expect(calls).toBe(2);
    expect(cancelled).toBe(true);
  });

  test("an answer that comes after its attempt timed out is cancelled, not read", async () => {
    let lateCancelled = false;
    let calls = 0;
    const result = await retryFetch(
      async () => {
        calls++;
        if (calls > 1) return new Response("whole", { status: 200 });
        // A fetch that ignores its signal and answers after the time-out.
        await Bun.sleep(300);
        return new Response(
          new ReadableStream<Uint8Array>({
            pull: () => new Promise(() => {}),
            cancel() {
              lateCancelled = true;
            },
          }),
          { status: 200 },
        );
      },
      "https://example.test/late",
      {},
      (res) => res.text(),
      { attemptTimeoutMs: 100, totalTimeoutMs: 3_000, initialDelayMs: 1 },
    );

    expect(result.ok).toBe(true);
    if (result.ok) expect(result.body).toBe("whole");
    await Bun.sleep(400);
    expect(lateCancelled).toBe(true);
  });

  test("a body the reader stops reading partway through is cancelled", async () => {
    let cancelled = false;
    let sent = false;
    await expect(
      retryFetch(
        async () =>
          new Response(
            new ReadableStream<Uint8Array>({
              pull(controller) {
                if (!sent) {
                  sent = true;
                  controller.enqueue(new Uint8Array([1]));
                  return;
                }
                return new Promise(() => {});
              },
              cancel() {
                cancelled = true;
              },
            }),
            { status: 200 },
          ),
        "https://example.test/partial",
        {},
        async (res) => {
          const reader = res.body?.getReader();
          await reader?.read();
          throw new SyntaxError("not the expected format");
        },
        { maxAttempts: 1, attemptTimeoutMs: 5_000 },
      ),
    ).rejects.toThrow("not the expected format");
    await Bun.sleep(50);
    expect(cancelled).toBe(true);
  });

  test("Retry-After is read as seconds or as an HTTP date", () => {
    const now = Date.parse("2026-12-22T05:14:23Z");
    expect(parseRetryAfter("7", now)).toBe(7_000);
    expect(parseRetryAfter("Tue, 22 Dec 2026 05:14:26 GMT", now)).toBe(3_000);
    expect(parseRetryAfter("Tue, 22 Dec 2026 05:14:00 GMT", now)).toBe(0);
    expect(parseRetryAfter("soon", now)).toBeUndefined();
    expect(parseRetryAfter(null, now)).toBeUndefined();
  });
});

describe("a 404 the caller waits out (notFoundWaitMs, #3134)", () => {
  const notFound = () =>
    new Response("Not Found", { status: 404, statusText: "Not Found" });

  test("404, 404, then 200 succeeds after a pause before each new request", async () => {
    const clock = fakeClock();
    const waits: number[] = [];
    let calls = 0;
    const result = await retryFetch(
      async () => {
        calls++;
        return calls <= 2 ? notFound() : new Response("ok", { status: 200 });
      },
      "https://example.test/nightly",
      {},
      (res) => res.text(),
      {
        now: clock.now,
        sleep: clock.sleep,
        notFoundWaitMs: 60_000,
        onNotFound: (info) => waits.push(info.waitedMs),
      },
    );

    expect(result.ok).toBe(true);
    expect(calls).toBe(3);
    expect(clock.delays).toEqual([
      DEFAULT_NOT_FOUND_PAUSE_MS,
      DEFAULT_NOT_FOUND_PAUSE_MS,
    ]);
    expect(waits).toEqual([0, DEFAULT_NOT_FOUND_PAUSE_MS]);
  });

  test("a 404 for the whole wait fails and names the time waited", async () => {
    const clock = fakeClock();
    let calls = 0;
    const result = await retryFetch(
      async () => {
        calls++;
        clock.advance(10); // each request takes a little time
        return notFound();
      },
      "https://example.test/nightly",
      {},
      (res) => res.text(),
      { now: clock.now, sleep: clock.sleep, notFoundWaitMs: 60_000 },
    );

    // One request every 5 s, the last pause shortened so the last request
    // is at 60 s.
    expect(calls).toBe(13);
    expect(clock.now()).toBe(60_010);
    expect(result.ok).toBe(false);
    if (!result.ok) {
      expect(formatHttpFailure(result)).toBe(
        "HTTP 404 Not Found (still missing after asking for 60s, 13 requests)",
      );
    }
  });

  test("each request of the wait is a whole request: a 502 inside it is retried", async () => {
    const clock = fakeClock();
    const answers = [
      () => notFound(),
      () => new Response("Bad Gateway", { status: 502 }),
      () => new Response("ok", { status: 200 }),
    ];
    const result = await retryFetch(
      async () => (answers.shift() as () => Response)(),
      "https://example.test/nightly",
      {},
      (res) => res.text(),
      { now: clock.now, sleep: clock.sleep, notFoundWaitMs: 60_000 },
    );

    expect(result.ok).toBe(true);
    expect(clock.delays).toEqual([DEFAULT_NOT_FOUND_PAUSE_MS, 1_000]);
  });

  test("downloadAssetBytes with the wait gets the archive once it is back, calling onNotFound before each pause", async () => {
    const clock = fakeClock();
    const warnings: string[] = [];
    const expected = new Uint8Array([7, 8, 9]);
    let calls = 0;
    const bytes = await downloadAssetBytes(
      {
        name: "gocciascript-nightly-linux-x64.tar.gz",
        browser_download_url: "https://example.test/nightly.tar.gz",
      },
      {
        fetch: async () => {
          calls++;
          return calls <= 2 ? notFound() : new Response(expected);
        },
        userAgent: USER_AGENT,
        warn: (line) => warnings.push(line),
        retry: {
          now: clock.now,
          sleep: clock.sleep,
          notFoundWaitMs: 60_000,
          onNotFound: (info) => warnings.push(`waited ${info.waitedMs}`),
        },
      },
    );

    expect(bytes).toEqual(expected);
    expect(calls).toBe(3);
    expect(warnings).toEqual(["waited 0", "waited 5000"]);
  });
});
