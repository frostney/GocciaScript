/**
 * The fetch device of the playground's browser runner
 * (docs/webassembly.md#fetch-through-the-host, ADR 0237): how a script's
 * `fetch()` reaches the network when the WebAssembly module runs in the
 * browser.
 *
 * A module has no sockets, so the engine hands each request to its host
 * through the file `/.goccia/fetch`: it writes one request as JSON and reads
 * back one answer, a line of JSON and then the body's bytes. `wasi-shim.ts`
 * offers that file when a run allows the network and passes each request to
 * a handler; `createXhrFetchDevice` is the handler the worker uses, which
 * performs the request with a synchronous `XMLHttpRequest`, allowed in a
 * dedicated worker, so the WASI call can block until it is answered.
 *
 * The engine checks the request's host against `--allow-net` before the
 * device sees anything, and the final URL after a redirect. What the browser
 * does not let it do as the server's client does:
 *
 *   - redirects are the browser's: it follows them without showing the hops,
 *     so `redirect: "error"` and `"manual"` can only fail once one has been
 *     followed, and a hop off the allowlist is refused only after the
 *     browser has requested it;
 *   - no resolved address is checked (the browser resolves names);
 *   - CORS applies: a server that does not allow the page's origin fails as
 *     a network error, and only the response headers it exposes are seen;
 *   - the browser drops request headers it forbids (`Host`, `Connection`, …);
 *   - the body is checked against the ceiling once it has arrived.
 *
 * No Node or DOM imports: the worker and the tests share it.
 */

export const FETCH_DEVICE_DIRECTORY = "/.goccia";
export const FETCH_DEVICE_NAME = "fetch";
export const FETCH_DEVICE_VERSION = 1;

export type FetchDeviceRequest = {
  version: number;
  method: string;
  url: string;
  headers: [string, string][];
  redirect: "follow" | "error" | "manual";
  /** When the host gives up, in milliseconds; 0 for no deadline. */
  timeoutMs: number;
  maxResponseBytes: number;
};

export type FetchDeviceAnswer =
  | {
      ok: true;
      status: number;
      statusText: string;
      url: string;
      redirected: boolean;
      headers: [string, string][];
      body: Uint8Array;
    }
  | { ok: false; error: string; deniedScope?: string };

/** Turns the bytes the module wrote into the bytes it reads back. */
export type FetchDeviceHandler = (request: Uint8Array) => Uint8Array;

/** The part of `XMLHttpRequest` the device uses, so tests can supply one. */
export type XhrLike = {
  open(method: string, url: string, async: boolean): void;
  setRequestHeader(name: string, value: string): void;
  send(): void;
  timeout: number;
  responseType: XMLHttpRequestResponseType;
  readonly status: number;
  readonly statusText: string;
  readonly responseURL: string;
  readonly response: unknown;
  getAllResponseHeaders(): string;
};

export type XhrConstructor = new () => XhrLike;

/** The built-in client's wording, so a browser run reads like a server one. */
export const DEVICE_MESSAGES = {
  timedOut: "HTTP request timed out",
  redirectRefused: 'redirect refused: the request\'s redirect mode is "error"',
  manualRedirect:
    'redirect: "manual" is not available in the browser, which followed the redirect',
  bodyLimit: (limit: number) =>
    `HTTP response body exceeds ${limit} byte limit`,
  connectFailed: (host: string) =>
    `Failed to connect to host: ${host} (the browser refused the request: the network failed or the server's CORS headers did not allow it)`,
  noXhr: (host: string) =>
    `Failed to connect to host: ${host} (this host cannot make HTTP requests)`,
  notAllowed: (scope: string) =>
    `fetch destination not allowed: ${scope} (the page's fetch device does not allow it)`,
};

const encoder = new TextEncoder();
const decoder = new TextDecoder();

export function encodeFetchDeviceAnswer(answer: FetchDeviceAnswer): Uint8Array {
  if (!answer.ok) {
    const head: Record<string, string | boolean> = {
      ok: false,
      error: answer.error,
    };
    if (answer.deniedScope) head.deniedScope = answer.deniedScope;
    return encoder.encode(`${JSON.stringify(head)}\n`);
  }
  const head = encoder.encode(
    `${JSON.stringify({
      ok: true,
      status: answer.status,
      statusText: answer.statusText,
      url: answer.url,
      redirected: answer.redirected,
      headers: answer.headers,
      bodyLength: answer.body.length,
    })}\n`,
  );
  const out = new Uint8Array(head.length + answer.body.length);
  out.set(head);
  out.set(answer.body, head.length);
  return out;
}

/** The request the module wrote; throws on one that breaks the contract. */
export function parseFetchDeviceRequest(bytes: Uint8Array): FetchDeviceRequest {
  const value = JSON.parse(
    decoder.decode(bytes),
  ) as Partial<FetchDeviceRequest>;
  if (
    value.version !== FETCH_DEVICE_VERSION ||
    typeof value.method !== "string" ||
    typeof value.url !== "string" ||
    !Array.isArray(value.headers) ||
    !value.headers.every(
      (pair) =>
        Array.isArray(pair) &&
        pair.length === 2 &&
        typeof pair[0] === "string" &&
        typeof pair[1] === "string",
    ) ||
    (value.redirect !== "follow" &&
      value.redirect !== "error" &&
      value.redirect !== "manual") ||
    typeof value.timeoutMs !== "number" ||
    typeof value.maxResponseBytes !== "number"
  ) {
    throw new Error("the request does not follow the device's contract");
  }
  return value as FetchDeviceRequest;
}

/** The net scope a refusal names: the host, and a port that is not the
 *  scheme's default (as the engine names it). */
function denialScope(url: URL): string {
  return url.port ? `${url.hostname}:${url.port}` : url.hostname;
}

/** Response headers as `getAllResponseHeaders` gives them: one
 *  `name: value` per CRLF-ended line, names lower case. */
function parseHeaders(text: string): [string, string][] {
  const headers: [string, string][] = [];
  for (const line of text.split("\r\n")) {
    const colon = line.indexOf(":");
    if (colon <= 0) continue;
    headers.push([line.slice(0, colon), line.slice(colon + 1).trim()]);
  }
  return headers;
}

/** A handler that performs each request with a synchronous
 *  `XMLHttpRequest`, for hosts in `allowedHosts` only: the engine checks
 *  them first, and this keeps anything else that writes to the device to
 *  the same hosts. */
export function createXhrFetchDevice(options: {
  allowedHosts: readonly string[];
  XMLHttpRequest?: XhrConstructor;
}): FetchDeviceHandler {
  const Xhr =
    options.XMLHttpRequest ??
    (globalThis as { XMLHttpRequest?: XhrConstructor }).XMLHttpRequest;
  const allowed = (url: URL) =>
    (url.protocol === "http:" || url.protocol === "https:") &&
    options.allowedHosts.includes(url.hostname);

  const perform = (request: FetchDeviceRequest): FetchDeviceAnswer => {
    const url = new URL(request.url);
    if (!allowed(url)) {
      const scope = denialScope(url);
      return {
        ok: false,
        error: DEVICE_MESSAGES.notAllowed(scope),
        deniedScope: scope,
      };
    }
    if (!Xhr) return { ok: false, error: DEVICE_MESSAGES.noXhr(url.hostname) };
    const xhr = new Xhr();
    xhr.open(request.method, request.url, false);
    xhr.responseType = "arraybuffer";
    if (request.timeoutMs > 0) xhr.timeout = request.timeoutMs;
    for (const [name, value] of request.headers) {
      try {
        xhr.setRequestHeader(name, value);
      } catch {
        // The engine sends only valid headers; a browser drops the ones it
        // forbids without throwing.
      }
    }
    try {
      xhr.send();
    } catch (error) {
      if (error instanceof Error && error.name === "TimeoutError") {
        return { ok: false, error: DEVICE_MESSAGES.timedOut };
      }
      return { ok: false, error: DEVICE_MESSAGES.connectFailed(url.hostname) };
    }
    if (xhr.status === 0) {
      return { ok: false, error: DEVICE_MESSAGES.connectFailed(url.hostname) };
    }
    const finalUrl = xhr.responseURL || url.href;
    const redirected = finalUrl !== url.href;
    if (redirected) {
      if (request.redirect === "error") {
        return { ok: false, error: DEVICE_MESSAGES.redirectRefused };
      }
      if (request.redirect === "manual") {
        return { ok: false, error: DEVICE_MESSAGES.manualRedirect };
      }
      const final = new URL(finalUrl);
      if (!allowed(final)) {
        const scope = denialScope(final);
        return {
          ok: false,
          error: DEVICE_MESSAGES.notAllowed(scope),
          deniedScope: scope,
        };
      }
    }
    const body =
      xhr.response instanceof ArrayBuffer
        ? new Uint8Array(xhr.response)
        : new Uint8Array(0);
    if (body.length > request.maxResponseBytes) {
      return {
        ok: false,
        error: DEVICE_MESSAGES.bodyLimit(request.maxResponseBytes),
      };
    }
    return {
      ok: true,
      status: xhr.status,
      statusText: xhr.statusText,
      // The URL the engine sent, unless the browser went elsewhere.
      url: redirected ? finalUrl : request.url,
      redirected,
      headers: parseHeaders(xhr.getAllResponseHeaders()),
      body,
    };
  };

  return (bytes) => {
    let request: FetchDeviceRequest;
    try {
      request = parseFetchDeviceRequest(bytes);
    } catch (error) {
      return encodeFetchDeviceAnswer({
        ok: false,
        error: `fetch device received a malformed request: ${error instanceof Error ? error.message : String(error)}`,
      });
    }
    try {
      return encodeFetchDeviceAnswer(perform(request));
    } catch (error) {
      return encodeFetchDeviceAnswer({
        ok: false,
        error: `fetch device failed: ${error instanceof Error ? error.message : String(error)}`,
      });
    }
  };
}
