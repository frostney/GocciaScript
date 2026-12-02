// The host side of the fetch device's contract (ADR 0237,
// docs/webassembly.md#fetch-through-the-host), shared by every host that
// offers the device: the Node test host (wasi-fetch-device.js) and the
// playground's browser runner (website/src/lib/fetch-device.ts). The engine's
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

/** The built-in client's wording, so a host's errors read as the server's. */
export const CLIENT_MESSAGES = {
  timedOut: 'HTTP request timed out',
  redirectRefused: 'redirect refused: the request\'s redirect mode is "error"',
  /** @param {number} limit */
  redirectLimit: (limit) => `redirect limit exceeded: more than ${limit} redirects`,
  /** @param {number} limit */
  bodyLimit: (limit) => `HTTP response body exceeds ${limit} byte limit`,
  /** @param {string} host */
  connectFailed: (host) => `Failed to connect to host: ${host}`,
  /** @param {string} host */
  resolveFailed: (host) => `Failed to resolve host: ${host}`,
  /** @param {string} host */
  invalidName: (host) => `Failed to resolve host: ${host} (an .invalid name never resolves)`,
  /** The audit reason of a refused destination (the script sees PermissionDenied). */
  destinationRefused: 'the net capability does not allow this destination',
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
 * }} FetchDeviceRequest
 * @typedef {{
 *   ok: true,
 *   status: number,
 *   statusText: string,
 *   url: string,
 *   redirected: boolean,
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
 * @returns {FetchDeviceRequest}
 */
export function parseFetchDeviceRequest(bytes) {
  const value = JSON.parse(decoder.decode(bytes));
  if (
    typeof value !== 'object' ||
    value === null ||
    value.version !== FETCH_DEVICE_VERSION ||
    (value.method !== 'GET' && value.method !== 'HEAD') ||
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
  return value;
}

/**
 * A request as the engine writes it, for tests.
 * @param {FetchDeviceRequest} request
 */
export function encodeFetchDeviceRequest(request) {
  return encoder.encode(JSON.stringify(request));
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
 * A destination as a refusal names it (HTTPDestinationScope in
 * source/shared/HTTPTypes.pas): the host, an IPv6 literal in brackets, and the
 * port when it is not the scheme's default.
 * @param {URL} url
 */
export function destinationScope(url) {
  return url.port ? `${url.hostname}:${url.port}` : url.hostname;
}
