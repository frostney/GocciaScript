/**
 * The fetch device of a browser's worker, in the npm package and the website's
 * playground (docs/webassembly.md#fetch-through-the-host, ADR 0237): how a script's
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
 * What the browser checks and does not, and how its answers differ from the
 * server's, is listed once, in docs/webassembly.md#fetch-through-the-host.
 *
 * No Node or DOM imports: the worker and the tests share it.
 */

import {
  CLIENT_MESSAGES,
  destinationScope,
  encodeFetchDeviceAnswer,
  type FetchDeviceAnswer,
  type FetchDeviceRequest,
  isReadOnlyMethod,
  type NetLayer,
  networkErrorAnswer,
  parseFetchDeviceRequest,
} from "../../../scripts/lib/fetch-device-codec.mjs";
import { netVerdict } from "../../../scripts/lib/fetch-device-net.mjs";

// The contract's codec is shared with the Node test host.
export {
  createFetchDeviceExchange,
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
  send(body?: Uint8Array<ArrayBuffer> | null): void;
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
  connectFailed: (host: string, port: number) =>
    CLIENT_MESSAGES.connectFailed(
      host,
      port,
      "the browser refused the request: the network failed or the server's CORS headers did not allow it",
    ),
  noXhr: (host: string, port: number) =>
    CLIENT_MESSAGES.connectFailed(
      host,
      port,
      "this host cannot make HTTP requests",
    ),
  /** The audit reason of a host the page does not allow; the script sees
   *  PermissionDenied for the denied scope. */
  notAllowed: "the browser's fetch device does not allow this host",
};

/** A URL's host without the brackets an IPv6 literal has in it. */
const bareHost = (url: URL) => url.hostname.replace(/^\[(.*)\]$/, "$1");

/** A URL's port, the scheme's default when it names none. */
const portOf = (url: URL) =>
  url.port ? Number(url.port) : url.protocol === "https:" ? 443 : 80;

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
 *  `XMLHttpRequest`, for the destinations the request's own net rules allow
 *  and, when the host names its own in `allowedHosts` or `net`, for those
 *  only: the engine checks them first, and this keeps anything else that writes
 *  to the device to the same ones. */
export function createXhrFetchDevice(options: {
  allowedHosts?: readonly string[];
  net?: readonly NetLayer[];
  XMLHttpRequest?: XhrConstructor;
}): FetchDeviceHandler {
  const Xhr =
    options.XMLHttpRequest ??
    (globalThis as { XMLHttpRequest?: XhrConstructor }).XMLHttpRequest;
  const allowed = (url: URL) =>
    (url.protocol === "http:" || url.protocol === "https:") &&
    options.allowedHosts?.includes(url.hostname) !== false;

  const netRefusedScope = (
    request: FetchDeviceRequest,
    target: URL,
    method: string,
  ): string | null => {
    const host = bareHost(target);
    const port = portOf(target);
    if (netVerdict(request.net, host, port, undefined, method) === "allowed") {
      return null;
    }
    return method && netVerdict(request.net, host, port) === "allowed"
      ? `${method} ${destinationScope(target)}`
      : destinationScope(target);
  };

  const perform = (request: FetchDeviceRequest): FetchDeviceAnswer => {
    const url = new URL(request.url);
    if (!allowed(url)) {
      return {
        ok: false,
        error: DEVICE_MESSAGES.notAllowed,
        deniedScope: destinationScope(url),
      };
    }
    const initialRefusal = netRefusedScope(request, url, request.method);
    if (initialRefusal !== null) {
      return {
        ok: false,
        error: DEVICE_MESSAGES.notAllowed,
        deniedScope: initialRefusal,
      };
    }
    if (!Xhr)
      return {
        ok: false,
        error: DEVICE_MESSAGES.noXhr(bareHost(url), portOf(url)),
      };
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
      if (request.body && request.body.length > 0) {
        const payload = new Uint8Array(request.body.length);
        payload.set(request.body);
        xhr.send(payload);
      } else {
        xhr.send();
      }
    } catch (error) {
      if (error instanceof Error && error.name === "TimeoutError") {
        return { ok: false, error: DEVICE_MESSAGES.timedOut };
      }
      return {
        ok: false,
        error: DEVICE_MESSAGES.connectFailed(bareHost(url), portOf(url)),
      };
    }
    if (xhr.status === 0) {
      return {
        ok: false,
        error: DEVICE_MESSAGES.connectFailed(bareHost(url), portOf(url)),
      };
    }
    const finalUrl = xhr.responseURL || url.href;
    const redirected = finalUrl !== url.href;
    const final = new URL(finalUrl);
    if (redirected) {
      if (request.redirect === "error") {
        return { ok: false, error: DEVICE_MESSAGES.redirectRefused };
      }
      if (request.redirect === "manual") {
        return { ok: false, error: DEVICE_MESSAGES.manualRedirect };
      }
      if (!allowed(final)) {
        return {
          ok: false,
          error: DEVICE_MESSAGES.notAllowed,
          deniedScope: destinationScope(final),
        };
      }
    }
    // Browser XHR does not disclose whether a request that is not GET or HEAD
    // kept its method or was downgraded to GET (including a 303 redirect back
    // to the exact same URL), so require both the method and GET on the final
    // destination before returning the response.
    if (!isReadOnlyMethod(request.method)) {
      const writeFinalRefusal =
        netRefusedScope(request, final, request.method) ??
        netRefusedScope(request, final, "GET");
      if (writeFinalRefusal !== null) {
        return {
          ok: false,
          error: DEVICE_MESSAGES.notAllowed,
          deniedScope: writeFinalRefusal,
        };
      }
    } else if (redirected) {
      const finalRefusal = netRefusedScope(request, final, request.method);
      if (finalRefusal !== null) {
        return {
          ok: false,
          error: DEVICE_MESSAGES.notAllowed,
          deniedScope: finalRefusal,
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
      request.net.push(...(options.net ?? []));
    } catch (error) {
      return networkErrorAnswer(
        CLIENT_MESSAGES.malformedRequest(
          error instanceof Error ? error.message : String(error),
        ),
      );
    }
    try {
      return encodeFetchDeviceAnswer(perform(request));
    } catch {
      return networkErrorAnswer(CLIENT_MESSAGES.deviceFailed);
    }
  };
}
