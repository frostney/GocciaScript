// Performs one fetch-device request as the built-in client would
// (FetchOverNetwork), with Node's own HTTP clients: the request's bytes in, the
// device's answer out. wasi-fetch-device-request.mjs runs it in a process of its
// own for the WASI host under node:wasi; the npm package runs it in the process
// that hosts the engine.
//
// It follows redirects itself and checks every hop against the request's net
// rules before it looks the name up, then each address the name resolves to,
// connecting only to an allowed one (fetch-device-net.mjs); a refusal answers
// with the refused destination as its denied scope. It applies the redirect
// mode, the timeout and the response ceiling with the client's messages, sends
// the client's own Host and, when the script names none, its User-Agent and
// Accept-Encoding, undoes the response's content codings, and drops
// Authorization, Cookie and Proxy-Authorization once a redirect leaves the
// request's origin.

import dns from 'node:dns/promises';
import http from 'node:http';
import https from 'node:https';
import zlib from 'node:zlib';
import {
  CLIENT_MESSAGES,
  destinationScope,
  encodeFetchDeviceAnswer,
  isReadOnlyMethod,
  MAX_REDIRECTS,
  networkErrorAnswer,
  parseFetchDeviceRequest,
} from './fetch-device-codec.mjs';
import { netVerdict, parseIPAddress, stripTrailingDot } from './fetch-device-net.mjs';

const REDIRECT_STATUSES = new Set([301, 302, 303, 307, 308]);
const CREDENTIAL_HEADERS = new Set(['authorization', 'cookie', 'proxy-authorization']);
// what the built-in client drops with the body (IsContentHeader in lwpt's HTTPClient, RFC 9110 section 15.4)
const BODY_HEADERS = new Set([
  'content-digest', 'content-disposition', 'content-encoding', 'content-language', 'content-location', 'content-md5',
  'content-range', 'content-type', 'digest', 'last-modified', 'repr-digest',
]);
const FRAMING_HEADERS = new Set(['host', 'content-length', 'transfer-encoding']);
const LOCALHOST_ADDRESSES = ['127.0.0.1', '::1'];
// the built-in client's (lwpt's HTTPClient): a script's Host, Content-Length and Transfer-Encoding never
// reach the server, as the client owns framing, and a request without a User-Agent gets
// GocciaScript's (GOCCIA_USER_AGENT in source/units/Goccia.HTTP.pas)
const CLIENT_USER_AGENT = 'GocciaScript/1.0';

/** The script's headers as the built-in client sends them: without its framing headers, with a User-Agent. */
function clientHeaders(headers) {
  const sent = headers.filter(([name]) => !FRAMING_HEADERS.has(name.toLowerCase()));
  if (!sent.some(([name]) => name.toLowerCase() === 'user-agent')) sent.push(['user-agent', CLIENT_USER_AGENT]);
  return sent;
}

// the content codings as the built-in client has them (HTTPClient.ContentCodings)
export const ACCEPTED_CONTENT_CODINGS_HTTPS = 'gzip, deflate, br';
export const ACCEPTED_CONTENT_CODINGS_HTTP = 'gzip, deflate';
export const MAXIMUM_CONTENT_CODINGS = 5;

/** The built-in client's Accept-Encoding for a hop whose request names none (HTTPClient.ContentCodings, Accepted). */
function withAcceptEncoding(headers, scheme) {
  const names = new Set(headers.map(([name]) => name.toLowerCase()));
  if (names.has('accept-encoding')) return headers;
  const accepted = scheme === 'https:' ? ACCEPTED_CONTENT_CODINGS_HTTPS : ACCEPTED_CONTENT_CODINGS_HTTP;
  return [...headers, ['accept-encoding', names.has('range') ? 'identity' : accepted]];
}

/** "deflate" names a zlib stream, or the bare DEFLATE data some servers send. */
function decodeDeflate(body, options) {
  const isZlib = body.length >= 2 && (body[0] & 0x0f) === 8 && body[0] >> 4 <= 7 && ((body[0] << 8) | body[1]) % 31 === 0;
  return isZlib ? zlib.inflateSync(body, options) : zlib.inflateRawSync(body, options);
}

const GZIP_HEADER_BYTES = 10;
const GZIP_FLAGS_OFFSET = 3;
const GZIP_FLAG_HEADER_CRC = 0x02;
const GZIP_FLAG_EXTRA = 0x04;
const GZIP_FLAG_NAME = 0x08;
const GZIP_FLAG_COMMENT = 0x10;
const GZIP_TRAILER_BYTES = 8;

/** Where the gzip member at `start` ends (RFC 1952 section 2.3), and how many bytes it decodes to. */
function readGzipMember(body, start, options) {
  const flags = body[start + GZIP_FLAGS_OFFSET];
  let position = start + GZIP_HEADER_BYTES;
  if (flags & GZIP_FLAG_EXTRA) position += 2 + (body[position] | (body[position + 1] << 8));
  for (const text of [GZIP_FLAG_NAME, GZIP_FLAG_COMMENT]) {
    if (flags & text) position = body.indexOf(0, position) + 1 || body.length;
  }
  if (flags & GZIP_FLAG_HEADER_CRC) position += 2;
  const { buffer, engine } = zlib.inflateRawSync(body.subarray(position), { ...options, info: true });
  return { end: position + engine.bytesWritten + GZIP_TRAILER_BYTES, size: buffer.length };
}

/** Every gzip member. What follows the last one is ignored, where zlib's own loop over them refuses it. The members
 * share the limit, so finding the last one decodes no more than the limit either. */
function decodeGzip(body, options) {
  let end = 0;
  let left = options.maxOutputLength;
  while (left >= 0 && body[end] === 0x1f && body[end + 1] === 0x8b) {
    // zlib takes no limit of 0: gunzipSync refuses the byte too many
    const member = readGzipMember(body, end, { maxOutputLength: Math.max(left, 1) });
    left -= member.size;
    end = member.end;
  }
  return zlib.gunzipSync(end === 0 ? body : body.subarray(0, end), options);
}

const CONTENT_DECODERS = new Map([
  ['gzip', decodeGzip],
  ['x-gzip', decodeGzip],
  ['deflate', decodeDeflate],
  ['br', zlib.brotliDecompressSync],
  ['identity', (body) => body],
]);
export const CONTENT_CODINGS = [...CONTENT_DECODERS.keys()];

/** The body with its content codings undone, as the built-in client does it (HTTPClient.ContentCodings), but with zlib's
 * words for what is wrong with a body that does not decode. */
function decodeContentCodings(contentEncoding, body, limit) {
  const codings = contentEncoding
    .split(',')
    .map((name) => name.trim().toLowerCase())
    .filter((name) => name !== '');
  if (body.length === 0 || codings.some((name) => !CONTENT_DECODERS.has(name))) return body;
  if (codings.length > MAXIMUM_CONTENT_CODINGS) {
    throw new DeviceError(CLIENT_MESSAGES.undecodableBody(`it has more than ${MAXIMUM_CONTENT_CODINGS} content codings`));
  }
  try {
    let decoded = body;
    for (const name of codings.reverse()) decoded = CONTENT_DECODERS.get(name)(decoded, { maxOutputLength: limit });
    return new Uint8Array(decoded);
  } catch (error) {
    if (error.code === 'ERR_BUFFER_TOO_LARGE') throw new DeviceError(CLIENT_MESSAGES.bodyLimit(limit));
    throw new DeviceError(CLIENT_MESSAGES.undecodableBody(error.message));
  }
}

/** A request the device refuses or fails, in the client's words. */
export class DeviceError extends Error {
  /** @param {string} message @param {string} [deniedScope] */
  constructor(message, deniedScope) {
    super(message);
    this.deniedScope = deniedScope;
  }
}

/** @param {URL} url */
const bareHost = (url) => url.hostname.replace(/^\[(.*)\]$/, '$1');

/** @param {URL} url */
const portOf = (url) => (url.port ? Number(url.port) : url.protocol === 'https:' ? 443 : 80);

/** `promise`'s result, unless `signal` aborts first: a name lookup itself cannot be stopped. */
function beforeAbort(promise, signal) {
  if (!signal) return promise;
  return new Promise((resolve, reject) => {
    const timedOut = () => reject(new DeviceError(CLIENT_MESSAGES.timedOut));
    if (signal.aborted) timedOut();
    signal.addEventListener('abort', timedOut, { once: true });
    promise.then(resolve, reject).finally(() => signal.removeEventListener('abort', timedOut));
  });
}

/** The addresses a hop may connect to: every one the name resolves to that the net rules allow. */
async function allowedAddresses(net, url, method, signal) {
  const host = bareHost(url);
  const port = portOf(url);
  if (netVerdict(net, host, port, undefined, method) !== 'allowed') {
    const scope =
      method && netVerdict(net, host, port) === 'allowed'
        ? `${method} ${destinationScope(url)}`
        : destinationScope(url);
    throw new DeviceError(CLIENT_MESSAGES.destinationRefused, scope);
  }
  let candidates;
  const name = stripTrailingDot(host);
  if (parseIPAddress(host)) candidates = [host];
  else if (name === 'localhost' || name.endsWith('.localhost')) candidates = LOCALHOST_ADDRESSES;
  else if (name === 'invalid' || name.endsWith('.invalid')) throw new DeviceError(CLIENT_MESSAGES.invalidName(host));
  else {
    try {
      const entries = await beforeAbort(dns.lookup(host, { all: true, verbatim: true }), signal);
      candidates = entries.map((entry) => entry.address);
    } catch (error) {
      if (error instanceof DeviceError) throw error;
      throw new DeviceError(CLIENT_MESSAGES.resolveFailed(host));
    }
  }
  const allowed = candidates.filter((address) => netVerdict(net, host, port, address, method) === 'allowed');
  if (allowed.length === 0) {
    const scope =
      method && candidates.some((address) => netVerdict(net, host, port, address) === 'allowed')
        ? `${method} ${destinationScope(url)}`
        : destinationScope(url);
    throw new DeviceError(CLIENT_MESSAGES.destinationRefused, scope);
  }
  return allowed;
}

/** One request to one address; resolves with the response, its body unread. */
function requestOnce(url, address, method, headers, body, signal, transports = { http, https }) {
  const transport = url.protocol === 'https:' ? transports.https : transports.http;
  const family = address.includes(':') ? 6 : 4;
  const headerObj = Object.fromEntries(headers);
  // the built-in client's rule (HTTPClient): DELETE states only the length of a body it has
  if (body.length > 0 || (method !== 'DELETE' && !isReadOnlyMethod(method))) {
    headerObj['content-length'] = String(body.length);
  }
  return new Promise((resolve, reject) => {
    let connected = false;
    const request = transport.request({
      protocol: url.protocol,
      host: bareHost(url),
      port: portOf(url),
      path: `${url.pathname}${url.search}`,
      method,
      headers: headerObj,
      signal,
      // the connection goes to the address the rules allowed, never to a second lookup's answer
      lookup: (_hostname, options, callback) =>
        options && options.all ? callback(null, [{ address, family }]) : callback(null, address, family),
    });
    request.on('socket', (socket) => {
      if (!socket.connecting) connected = true;
      else socket.once('connect', () => { connected = true; });
    });
    request.on('response', resolve);
    request.on('error', (error) => {
      // Tag whether TCP connect completed (so request bytes may have been sent):
      // a request that may change something must never be retried on another address after connect.
      const tagged = error instanceof Error ? error : new Error(String(error));
      /** @type {Error & { afterConnect?: boolean }} */ (tagged).afterConnect = connected;
      reject(tagged);
    });
    if (body.length > 0) request.end(body);
    else request.end();
  });
}

async function readBody(response, limit) {
  const chunks = [];
  let total = 0;
  for await (const chunk of response) {
    total += chunk.length;
    if (total > limit) {
      response.destroy();
      throw new DeviceError(CLIENT_MESSAGES.bodyLimit(limit));
    }
    chunks.push(chunk);
  }
  return new Uint8Array(Buffer.concat(chunks));
}

/** Performs a parsed request. `deps.signal` ends it before its own deadline. */
export async function perform(request, deps = {}) {
  const resolveAddresses = deps.allowedAddresses ?? allowedAddresses;
  const sendRequest = deps.requestOnce ?? ((...args) => requestOnce(...args, deps.transports));
  const signals = deps.signal ? [deps.signal] : [];
  if (request.timeoutMs > 0) signals.push(AbortSignal.timeout(request.timeoutMs));
  const signal = signals.length > 0 ? AbortSignal.any(signals) : undefined;
  const origin = new URL(request.url).origin;
  let url = new URL(request.url);
  let method = request.method;
  let body = request.body;
  let headers = clientHeaders(request.headers);
  let redirects = 0;
  for (;;) {
    if (url.protocol !== 'http:' && url.protocol !== 'https:') {
      throw new DeviceError(CLIENT_MESSAGES.unsupportedScheme(url.protocol.slice(0, -1)));
    }
    if (url.origin !== origin) headers = headers.filter(([name]) => !CREDENTIAL_HEADERS.has(name.toLowerCase()));
    const addresses = await resolveAddresses(request.net, url, method, signal);
    let response = null;
    let failure = '';
    for (const address of addresses) {
      try {
        response = await sendRequest(
          url, address, method, withAcceptEncoding(headers, url.protocol), body, signal,
        );
        break;
      } catch (error) {
        if (signal?.aborted) throw new DeviceError(CLIENT_MESSAGES.timedOut);
        failure = CLIENT_MESSAGES.connectFailed(url.hostname.replace(/^\[|\]$/g, ''), portOf(url), error.code ?? error.message);
        // Never retry a request that may change something on another resolved address once
        // the TCP connection succeeded (request bytes may already be transmitted).
        if (!isReadOnlyMethod(method) && error && error.afterConnect) break;
      }
    }
    if (!response) throw new DeviceError(failure);
    const location = response.headers.location;
    if (REDIRECT_STATUSES.has(response.statusCode) && request.redirect === 'error') {
      response.destroy();
      throw new DeviceError(CLIENT_MESSAGES.redirectRefused);
    }
    if (REDIRECT_STATUSES.has(response.statusCode) && location !== undefined && request.redirect !== 'manual') {
      response.destroy();
      if (++redirects > MAX_REDIRECTS) throw new DeviceError(CLIENT_MESSAGES.redirectLimit(MAX_REDIRECTS));
      if (
        ((response.statusCode === 301 || response.statusCode === 302) && method === 'POST') ||
        (response.statusCode === 303 && !isReadOnlyMethod(method))
      ) {
        method = 'GET';
        body = new Uint8Array(0);
        headers = headers.filter(([name]) => !BODY_HEADERS.has(name.toLowerCase()));
      }
      // a header's bytes arrive one character each; the built-in client reads Location as UTF-8
      const target = Buffer.from(location, 'latin1').toString('utf8');
      if (!URL.canParse(target, url)) throw new DeviceError(CLIENT_MESSAGES.malformedLocation);
      url = new URL(target, url);
      if (url.username || url.password) throw new DeviceError(CLIENT_MESSAGES.userinfo);
      continue;
    }
    let responseBody;
    try {
      if (method === 'HEAD') {
        // nothing follows a HEAD response's headers: let the connection go
        // rather than wait for the server's keep-alive timeout
        response.resume();
        responseBody = new Uint8Array(0);
      } else {
        responseBody = await readBody(response, request.maxResponseBytes);
        // a 205 has no body to decode, whatever came with it
        if (response.statusCode !== 205) {
          responseBody = decodeContentCodings(
            response.headers['content-encoding'] ?? '',
            responseBody,
            request.maxResponseBytes,
          );
        }
      }
    } catch (error) {
      if (error instanceof DeviceError) throw error;
      if (signal?.aborted) throw new DeviceError(CLIENT_MESSAGES.timedOut);
      throw new DeviceError(`HTTP response failed: ${error.message}`);
    }
    const pairs = [];
    for (let i = 0; i < response.rawHeaders.length; i += 2) {
      pairs.push([response.rawHeaders[i].toLowerCase(), response.rawHeaders[i + 1]]);
    }
    return {
      ok: true,
      status: response.statusCode,
      statusText: response.statusMessage ?? '',
      url: redirects > 0 ? url.href : request.url,
      redirected: redirects > 0,
      finalMethod: method,
      headers: pairs,
      body: responseBody,
    };
  }
}

/** The answer's bytes for a request's bytes: the response, or the network error that ended it. `deps.net` holds rules
 * of the host's own, which a request meets besides those it carries.
 * @param {Uint8Array} bytes
 * @param {{ net?: import('./fetch-device-codec.mjs').NetLayer[], signal?: AbortSignal }} [deps] */
export async function answer(bytes, deps = {}) {
  let request;
  try {
    request = parseFetchDeviceRequest(bytes);
  } catch (error) {
    return networkErrorAnswer(CLIENT_MESSAGES.malformedRequest(error.message));
  }
  try {
    request.net.push(...(deps.net ?? []));
    return encodeFetchDeviceAnswer(await perform(request, deps));
  } catch (error) {
    if (error instanceof DeviceError) return networkErrorAnswer(error.message, error.deniedScope);
    return networkErrorAnswer(CLIENT_MESSAGES.deviceFailed);
  }
}
