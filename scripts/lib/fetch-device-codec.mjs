// The host side of the fetch device's contract (ADR 0237,
// docs/webassembly.md#fetch-through-the-host), shared by every host that
// offers the device: the Node test host (wasi-fetch-device.js) and the
// playground's browser runner (packages/gocciascript/src/fetch-device.ts). The engine's
// side is source/units/Goccia.FetchDevice.Protocol.pas.
//
// A request is one UTF-8 JSON object; an answer is one line of UTF-8 JSON
// ended by a line feed, then exactly `bodyLength` bytes of body. No Node or
// DOM APIs beyond TextEncoder and TextDecoder, so a worker bundles it.

/** The directory a host preopens, and the file in it. */
export const FETCH_DEVICE_DIRECTORY = '/.goccia';
export const FETCH_DEVICE_NAME = 'fetch';
export const FETCH_DEVICE_VERSION = 1;
/**
 * How far past the engine's own deadline a request's `timeoutMs` runs
 * (FETCH_DEVICE_DEADLINE_SLACK_MS in Goccia.FetchDevice.Protocol.pas, which
 * the engine adds): it must stay below the playground's KILL_GRACE_MS, so a
 * run stuck in a request reports its own --timeout before the page ends the
 * worker. website/src/__tests__/fetch-device.test.ts checks they agree.
 */
export const FETCH_DEVICE_DEADLINE_SLACK_MS = 500;
export const MAX_REDIRECTS = 20;

/** The methods fetch() sends, and so a request names, in a net scope's order. */
export const FETCH_DEVICE_METHODS = ['GET', 'HEAD', 'POST', 'PUT', 'PATCH', 'DELETE'];
/** Whether a method sends no body and may be requested again (IsReadOnlyHTTPMethod in HTTPClient.Types). */
export const isReadOnlyMethod = (/** @type {string} */ method) => method === 'GET' || method === 'HEAD';

/** The built-in client's wording, so a host's errors read as the server's,
 *  and the device's own. */
export const CLIENT_MESSAGES = {
  timedOut: 'HTTP request timed out',
  redirectRefused: 'redirect refused: the request\'s redirect mode is "error"',
  userinfo: 'Invalid URL: userinfo is not allowed',
  malformedLocation: 'Invalid URL: malformed redirect location',
  /** @param {number} limit */
  redirectLimit: (limit) => `redirect limit exceeded: more than ${limit} redirects`,
  /** @param {number} limit */
  bodyLimit: (limit) => `HTTP response body exceeds ${limit} byte limit`,
  /** @param {string} reason */
  undecodableBody: (reason) => `HTTP response body could not be decoded: ${reason}`,
  /**
   * The client's connect failure (`Failed to connect to %s:%d (%s)`): the
   * URL's host, an IPv6 one in brackets, the port and why.
   * @param {string} endpoint @param {number} port @param {string} reason
   */
  connectFailed: (endpoint, port, reason) =>
    `Failed to connect to ${endpoint.includes(':') ? `[${endpoint}]` : endpoint}:${port} (${reason})`,
  /** @param {string} scheme */
  unsupportedScheme: (scheme) => `Unsupported scheme: ${scheme}`,
  /** @param {string} host */
  resolveFailed: (host) => `Failed to resolve host: ${host}`,
  /** @param {string} host */
  invalidName: (host) => `Failed to resolve host: ${host} (an .invalid name never resolves)`,
  /** The audit reason of a refused destination (the script sees PermissionDenied). */
  destinationRefused: 'the net capability does not allow this destination',
  /** @param {string} detail */
  malformedRequest: (detail) => `fetch device received a malformed request: ${detail}`,
  /** A host's own failure, worded the same whatever caused it, so no path or
   *  command line of the host reaches the script. */
  deviceFailed: 'fetch device failed',
};

/**
 * @typedef {{ allowAll: boolean, allow: string[], denyAll: boolean, deny: string[] }} NetLayer
 * @typedef {{
 *   version: number,
 *   method: string,
 *   url: string,
 *   headers: [string, string][],
 *   redirect: 'follow' | 'error' | 'manual',
 *   timeoutMs: number,
 *   maxResponseBytes: number,
 *   net: NetLayer[],
 *   body?: Uint8Array,
 * }} FetchDeviceRequest
 * @typedef {{
 *   ok: true,
 *   status: number,
 *   statusText: string,
 *   url: string,
 *   redirected: boolean,
 *   finalMethod?: string,
 *   headers: [string, string][],
 *   body: Uint8Array,
 * } | { ok: false, error: string, deniedScope?: string }} FetchDeviceAnswer
 */

const encoder = new TextEncoder();
const decoder = new TextDecoder();
const LINE_FEED = 10;

/** @param {unknown} value */
const isStringList = (value) => Array.isArray(value) && value.every((item) => typeof item === 'string');

/** @param {unknown} value */
const isPair = (value) =>
  Array.isArray(value) && value.length === 2 && typeof value[0] === 'string' && typeof value[1] === 'string';

/** @param {unknown} value */
const isCount = (value) => typeof value === 'number' && Number.isInteger(value) && value >= 0;

/** @param {unknown} value */
const isLayer = (value) =>
  typeof value === 'object' &&
  value !== null &&
  typeof (/** @type {NetLayer} */ (value).allowAll) === 'boolean' &&
  isStringList(/** @type {NetLayer} */ (value).allow) &&
  typeof (/** @type {NetLayer} */ (value).denyAll) === 'boolean' &&
  isStringList(/** @type {NetLayer} */ (value).deny);

/**
 * The request the module wrote. Throws on one that breaks the contract.
 * @param {Uint8Array} bytes
 * @returns {FetchDeviceRequest & { body: Uint8Array }}
 */
export function parseFetchDeviceRequest(bytes) {
  const lineEnd = bytes.indexOf(LINE_FEED);
  const headBytes = lineEnd >= 0 ? bytes.subarray(0, lineEnd) : bytes;
  const body = lineEnd >= 0 ? bytes.slice(lineEnd + 1) : new Uint8Array(0);
  const value = JSON.parse(decoder.decode(headBytes));
  if (
    typeof value !== 'object' ||
    value === null ||
    value.version !== FETCH_DEVICE_VERSION ||
    !FETCH_DEVICE_METHODS.includes(value.method) ||
    typeof value.url !== 'string' ||
    !Array.isArray(value.headers) ||
    !value.headers.every(isPair) ||
    (value.redirect !== 'follow' && value.redirect !== 'error' && value.redirect !== 'manual') ||
    !isCount(value.timeoutMs) ||
    !isCount(value.maxResponseBytes) ||
    !Array.isArray(value.net) ||
    !value.net.every(isLayer)
  ) {
    throw new Error('the request does not follow the device\'s contract');
  }
  if (lineEnd >= 0) {
    if (!isCount(value.bodyLength) || value.bodyLength !== body.length) {
      throw new Error('the request does not follow the device\'s contract');
    }
  } else if (value.bodyLength !== undefined && value.bodyLength !== 0) {
    throw new Error('the request does not follow the device\'s contract');
  }
  if (body.length > 0 && isReadOnlyMethod(value.method)) {
    throw new Error('the request does not follow the device\'s contract');
  }
  return { ...value, body };
}

/**
 * A request as the engine writes it, for tests.
 * @param {FetchDeviceRequest} request
 */
export function encodeFetchDeviceRequest(request) {
  const { body, ...rest } = request;
  if (body && body.length > 0) {
    const head = encoder.encode(`${JSON.stringify({ ...rest, bodyLength: body.length })}\n`);
    const out = new Uint8Array(head.length + body.length);
    out.set(head);
    out.set(body, head.length);
    return out;
  }
  return encoder.encode(JSON.stringify(rest));
}

/**
 * The bytes the module reads back.
 * @param {FetchDeviceAnswer} answer
 * @returns {Uint8Array}
 */
export function encodeFetchDeviceAnswer(answer) {
  if (!answer.ok) {
    /** @type {Record<string, string | boolean>} */
    const head = { ok: false, error: answer.error };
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
      ...(answer.finalMethod ? { finalMethod: answer.finalMethod } : {}),
      headers: answer.headers,
      bodyLength: answer.body.length,
    })}\n`,
  );
  const out = new Uint8Array(head.length + answer.body.length);
  out.set(head);
  out.set(answer.body, head.length);
  return out;
}

/**
 * An answer's line and body, for tests. Throws when no line feed ends the line
 * or the body's length is not `bodyLength`.
 * @param {Uint8Array} bytes
 * @returns {{ head: Record<string, unknown>, body: Uint8Array }}
 */
export function decodeFetchDeviceAnswer(bytes) {
  const lineEnd = bytes.indexOf(LINE_FEED);
  if (lineEnd < 0) throw new Error('no line feed ends the answer line');
  const head = JSON.parse(decoder.decode(bytes.subarray(0, lineEnd)));
  const body = bytes.subarray(lineEnd + 1);
  if ((head.ok ? head.bodyLength : 0) !== body.length) throw new Error('the body is not bodyLength bytes');
  return { head, body };
}

/**
 * A network error's answer.
 * @param {string} error
 * @param {string} [deniedScope]
 */
export function networkErrorAnswer(error, deniedScope) {
  return encodeFetchDeviceAnswer(deniedScope ? { ok: false, error, deniedScope } : { ok: false, error });
}

/**
 * A destination as a refusal names it (HTTPDestinationScope in lwpt's
 * HTTPClient.Types): the host, an IPv6 literal in brackets, and the
 * port when it is not the scheme's default.
 * @param {URL} url
 */
export function destinationScope(url) {
  return url.port ? `${url.hostname}:${url.port}` : url.hostname;
}

/**
 * One opening of the device file: what the module writes is the request, and
 * its first read ends the request, passes it to `handler` and reads back the
 * answer, to its end. Both hosts serve their descriptors with it.
 * @param {(request: Uint8Array) => Uint8Array} handler
 */
export function createFetchDeviceExchange(handler) {
  /** @type {Uint8Array[]} */
  const request = [];
  /** @type {Uint8Array | null} */
  let answer = null;
  let position = 0;
  return {
    /**
     * Appends to the request; false once it was answered (one request per
     * opening).
     * @param {Uint8Array} bytes
     */
    write(bytes) {
      if (answer) return false;
      request.push(bytes.slice());
      return true;
    },
    /**
     * The next bytes of the answer, at most `length`; empty at its end.
     * @param {number} length
     */
    read(length) {
      if (!answer) {
        const whole = new Uint8Array(request.reduce((sum, chunk) => sum + chunk.length, 0));
        let offset = 0;
        for (const chunk of request) {
          whole.set(chunk, offset);
          offset += chunk.length;
        }
        answer = handler(whole);
      }
      const chunk = answer.subarray(position, position + length);
      position += chunk.length;
      return chunk;
    },
  };
}
