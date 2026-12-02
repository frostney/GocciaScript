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

import {
  CLIENT_MESSAGES,
  destinationScope,
  encodeFetchDeviceAnswer,
  type FetchDeviceAnswer,
  type FetchDeviceRequest,
  networkErrorAnswer,
  parseFetchDeviceRequest,
} from "../../../scripts/lib/fetch-device-codec.mjs";

// The contract's codec is shared with the Node test host.
export {
  decodeFetchDeviceAnswer,
  encodeFetchDeviceAnswer,
  encodeFetchDeviceRequest,
  FETCH_DEVICE_DEADLINE_SLACK_MS,
  FETCH_DEVICE_DIRECTORY,
  FETCH_DEVICE_NAME,
  type FetchDeviceAnswer,
  type FetchDeviceRequest,
  parseFetchDeviceRequest,
} from "../../../scripts/lib/fetch-device-codec.mjs";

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

/** What the browser's device answers, in the built-in client's words where
 *  it has them. */
export const DEVICE_MESSAGES = {
  timedOut: CLIENT_MESSAGES.timedOut,
  redirectRefused: CLIENT_MESSAGES.redirectRefused,
  manualRedirect:
    'redirect: "manual" is not available in the browser, which followed the redirect',
  bodyLimit: CLIENT_MESSAGES.bodyLimit,
  connectFailed: (host: string) =>
    `${CLIENT_MESSAGES.connectFailed(host)} (the browser refused the request: the network failed or the server's CORS headers did not allow it)`,
  noXhr: (host: string) =>
    `${CLIENT_MESSAGES.connectFailed(host)} (this host cannot make HTTP requests)`,
  /** The audit reason of a host the page does not allow; the script sees
   *  PermissionDenied for the denied scope. */
  notAllowed: "the playground's fetch device does not allow this host",
};

/** Response headers as `getAllResponseHeaders` gives them: one
 *  `name: value` per CRLF-ended line, names lower case. Only the space after
 *  the colon goes; the engine trims a value's edges of tabs and spaces as it
 *  does every response's, and nothing else. */
function parseHeaders(text: string): [string, string][] {
  const headers: [string, string][] = [];
  for (const line of text.split("\r\n")) {
    const colon = line.indexOf(":");
    if (colon <= 0) continue;
    headers.push([
      line.slice(0, colon),
      line.slice(colon + 1).replace(/^ /, ""),
    ]);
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
      return {
        ok: false,
        error: DEVICE_MESSAGES.notAllowed,
        deniedScope: destinationScope(url),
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
        return {
          ok: false,
          error: DEVICE_MESSAGES.notAllowed,
          deniedScope: destinationScope(final),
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
      return networkErrorAnswer(
        `fetch device received a malformed request: ${error instanceof Error ? error.message : String(error)}`,
      );
    }
    try {
      return encodeFetchDeviceAnswer(perform(request));
    } catch (error) {
      return networkErrorAnswer(
        `fetch device failed: ${error instanceof Error ? error.message : String(error)}`,
      );
    }
  };
}
