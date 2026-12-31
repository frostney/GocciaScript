// The net capability's verdict on one destination, for a fetch-device host
// that follows redirects and resolves names itself (fetch-device-perform.mjs):
// a port of the engine's rules (source/units/Goccia.Capabilities.pas,
// NetRequestVerdict, and lwpt's HTTPClient.NetworkAddress) over the net rules
// a request carries (its `net` field, TGocciaCapabilities.NetRulesJSON), so the
// host refuses a redirect hop or a resolved address as the built-in client
// does. The scopes arrive in NetRulesJSON's plain form: lower case, a host
// name in its ASCII form, ports and prefixes in decimal. A deny scope this
// port cannot read denies every destination. net-capability-vectors.tsv holds
// verdicts that this port and Goccia.Capabilities.Test.pas both check.
//
//   netVerdict(layers, host, port)            before the name is looked up
//   netVerdict(layers, host, port, address)   for one address it resolved to
//
// Each answers 'allowed', 'denied', 'notAllowed' or 'privateNotNamed'.

import { FETCH_DEVICE_METHODS } from './fetch-device-codec.mjs';

/** @typedef {{ family: 4 | 6, bytes: number[] }} Address */
/** @typedef {import('./fetch-device-codec.mjs').NetLayer} NetLayer */

const PRIVATE_SCOPE = 'private';
const MAX_PORT = 65535;
const NET_METHOD_SET = new Set(FETCH_DEVICE_METHODS);

/** @param {string} text @returns {Set<string> | null} */
function parseNetMethods(text) {
  if (text === '') return null;
  const parts = text.split('+');
  const methods = new Set();
  for (const part of parts) {
    const upper = part.toUpperCase();
    if (!NET_METHOD_SET.has(upper) || methods.has(upper)) return null;
    methods.add(upper);
  }
  return methods.size > 0 ? methods : null;
}

/** @param {string} text @returns {number[] | null} */
function parseIPv4(text) {
  const parts = text.split('.');
  if (parts.length !== 4) return null;
  const octets = [];
  for (const part of parts) {
    // other parsers read an octet with a leading zero as octal
    if (!/^(0|[1-9][0-9]{0,2})$/.test(part)) return null;
    const value = Number(part);
    if (value > 255) return null;
    octets.push(value);
  }
  return octets;
}

/** @param {string} value @returns {number[] | null} */
function parseIPv6(value) {
  let text = value;
  if (text.length >= 2 && text.startsWith('[') && text.endsWith(']')) text = text.slice(1, -1);
  // a zone identifier is refused
  if (!text.includes(':') || text.includes('%')) return null;
  /** @param {string} part @param {boolean} allowIPv4Tail @returns {number[] | null} */
  const groups = (part, allowIPv4Tail) => {
    if (part === '') return [];
    const pieces = part.split(':');
    const out = [];
    for (let i = 0; i < pieces.length; i++) {
      const piece = pieces[i];
      if (piece === '') return null;
      if (i === pieces.length - 1 && allowIPv4Tail && piece.includes('.')) {
        const octets = parseIPv4(piece);
        if (!octets) return null;
        out.push((octets[0] << 8) | octets[1], (octets[2] << 8) | octets[3]);
      } else {
        if (!/^[0-9a-fA-F]{1,4}$/.test(piece)) return null;
        out.push(Number.parseInt(piece, 16));
      }
    }
    return out.length > 8 ? null : out;
  };
  let all;
  const compression = text.indexOf('::');
  if (compression >= 0) {
    if (text.indexOf('::', compression + 2) >= 0) return null;
    const head = groups(text.slice(0, compression), false);
    const tail = groups(text.slice(compression + 2), true);
    if (!head || !tail || head.length + tail.length > 7) return null;
    all = [...head, ...new Array(8 - head.length - tail.length).fill(0), ...tail];
  } else {
    all = groups(text, true);
    if (!all || all.length !== 8) return null;
  }
  return all.flatMap((group) => [group >> 8, group & 0xff]);
}

/** @param {Address} address */
function isIPv4Mapped(address) {
  return (
    address.family === 6 &&
    address.bytes.slice(0, 10).every((b) => b === 0) &&
    address.bytes[10] === 0xff &&
    address.bytes[11] === 0xff
  );
}

/** @param {Address} address @param {number} offset @returns {Address} */
const embeddedIPv4 = (address, offset) => ({ family: 4, bytes: address.bytes.slice(offset, offset + 4) });

/** @param {string} text @returns {Address | null} */
function parseRawIPAddress(text) {
  const v4 = parseIPv4(text);
  if (v4) return { family: 4, bytes: v4 };
  const v6 = parseIPv6(text);
  return v6 ? { family: 6, bytes: v6 } : null;
}

/** An address literal, an IPv4-mapped one given as IPv4. @param {string} text */
export function parseIPAddress(text) {
  const address = parseRawIPAddress(text);
  if (address && isIPv4Mapped(address)) return embeddedIPv4(address, 12);
  return address;
}

/** @param {Address} address @param {Address} network @param {number} prefix */
function inNetwork(address, network, prefix) {
  if (address.family !== network.family) return false;
  const full = Math.floor(prefix / 8);
  for (let i = 0; i < full; i++) if (address.bytes[i] !== network.bytes[i]) return false;
  const rest = prefix % 8;
  if (rest > 0) {
    const mask = (0xff << (8 - rest)) & 0xff;
    if ((address.bytes[full] & mask) !== (network.bytes[full] & mask)) return false;
  }
  return true;
}

/** @param {Address} a @param {Address} b */
const sameAddress = (a, b) => a.family === b.family && a.bytes.every((byte, i) => byte === b.bytes[i]);

/** The IPv4 host a NAT64 (64:ff9b::/96), 6to4 (2002::/16) or IPv4-compatible (::/96) address stands for. @param {Address} address */
function translatedIPv4(address) {
  if (address.family !== 6) return null;
  const b = address.bytes;
  if (b[0] === 0x00 && b[1] === 0x64 && b[2] === 0xff && b[3] === 0x9b) {
    return b.slice(4, 12).every((x) => x === 0) ? embeddedIPv4(address, 12) : null;
  }
  if (b[0] === 0x20 && b[1] === 0x02) return embeddedIPv4(address, 2);
  // :: and ::1 are addresses of their own
  if (b.slice(0, 12).every((x) => x === 0) && (b[12] | b[13] | b[14] || b[15] > 1)) return embeddedIPv4(address, 12);
  return null;
}

/** @param {Address} address @param {number} prefix @param {number[]} bytes */
function ipv6Prefix(address, prefix, bytes) {
  const network = { family: /** @type {6} */ (6), bytes: [...bytes, ...new Array(16 - bytes.length).fill(0)] };
  return inNetwork(address, network, prefix);
}

/** @param {Address} address */
function isGlobalIETFIPv6(address) {
  return (
    (ipv6Prefix(address, 120, [0x20, 0x01, 0, 1]) && address.bytes[15] >= 1 && address.bytes[15] <= 3) ||
    ipv6Prefix(address, 32, [0x20, 0x01, 0, 3]) ||
    ipv6Prefix(address, 48, [0x20, 0x01, 0, 4, 0x01, 0x12]) ||
    ipv6Prefix(address, 27, [0x20, 0x01, 0, 0x20])
  );
}

/** An address that is not globally reachable (IsPrivateIPAddress). @param {Address} address @returns {boolean} */
export function isPrivateAddress(address) {
  const b = address.bytes;
  if (address.family === 4) {
    if (b[0] === 192 && b[1] === 0 && b[2] === 0) return b[3] !== 9 && b[3] !== 10;
    return (
      b[0] === 10 ||
      b[0] === 127 ||
      b[0] === 0 ||
      (b[0] === 172 && b[1] >= 16 && b[1] <= 31) ||
      (b[0] === 192 && b[1] === 168) ||
      (b[0] === 169 && b[1] === 254) ||
      (b[0] === 100 && b[1] >= 64 && b[1] <= 127) ||
      (b[0] === 192 && b[1] === 0 && b[2] === 2) ||
      (b[0] === 192 && b[1] === 88 && b[2] === 99) ||
      (b[0] === 198 && (b[1] === 18 || b[1] === 19)) ||
      (b[0] === 198 && b[1] === 51 && b[2] === 100) ||
      (b[0] === 203 && b[1] === 0 && b[2] === 113) ||
      b[0] >= 224
    );
  }
  if (isIPv4Mapped(address)) return isPrivateAddress(embeddedIPv4(address, 12));
  // NAT64 and IPv4-compatible addresses are judged as the IPv4 address in them
  if (ipv6Prefix(address, 96, [0x00, 0x64, 0xff, 0x9b])) return isPrivateAddress(embeddedIPv4(address, 12));
  if (ipv6Prefix(address, 96, [])) {
    const loopbackOrUnspecified = b.slice(12, 15).every((x) => x === 0) && b[15] <= 1;
    return loopbackOrUnspecified || isPrivateAddress(embeddedIPv4(address, 12));
  }
  if (!ipv6Prefix(address, 3, [0x20])) return true;
  if (ipv6Prefix(address, 23, [0x20, 0x01])) return !isGlobalIETFIPv6(address);
  return (
    ipv6Prefix(address, 32, [0x20, 0x01, 0x0d, 0xb8]) ||
    ipv6Prefix(address, 16, [0x20, 0x02]) ||
    ipv6Prefix(address, 20, [0x3f, 0xff])
  );
}

/** The rules of a host that allows these scopes and nothing else. @param {readonly string[]} allow @returns {NetLayer} */
export const onlyTo = (allow) => ({ allowAll: false, allow: [...allow], denyAll: false, deny: [] });

/**
 * @typedef {({ kind: 'private' }
 *   | { kind: 'cidr', address: Address, prefix: number, port: number }
 *   | { kind: 'address', address: Address, port: number }
 *   | { kind: 'host' | 'wildcard', host: string, port: number }) & { methods?: Set<string> }} NetScope
 */

/** @param {string} text */
function parsePort(text) {
  if (!/^[0-9]+$/.test(text)) return null;
  const port = Number(text);
  return port >= 1 && port <= MAX_PORT ? port : null;
}

/** @param {string} host */
export const stripTrailingDot = (host) => (host.length > 1 && host.endsWith('.') ? host.slice(0, -1) : host);

/** The URL Standard's check: such a host is an IPv4 address or refused, never a name. @param {string} host */
const endsInANumber = (host) => /(^|\.)([0-9]+|0x[0-9a-f]*)\.?$/i.test(host);

/** A stored net scope, or null for one that does not parse. @param {string} scope @returns {NetScope | null} */
export function parseNetScope(scope) {
  const raw = scope.trim();
  if (raw === '') return null;
  /** @type {Set<string> | null} */
  let methods = null;
  let text = raw.toLowerCase();
  const space = raw.indexOf(' ');
  if (space >= 0) {
    methods = parseNetMethods(raw.slice(0, space));
    if (!methods) return null;
    text = raw.slice(space + 1).trimStart().toLowerCase();
    if (text === '') return null;
  }
  /** @template {object} T @param {T} parsed @returns {T & { methods?: Set<string> }} */
  const withMethods = (parsed) => (methods ? { ...parsed, methods } : parsed);
  if (text === PRIVATE_SCOPE) return withMethods({ kind: 'private' });
  if (text.includes('/')) {
    const slash = text.indexOf('/');
    let address = parseRawIPAddress(text.slice(0, slash));
    const prefixText = text.slice(slash + 1);
    if (!address || !/^[0-9]+$/.test(prefixText)) return null;
    let prefix = Number(prefixText);
    if (prefix > (address.family === 4 ? 32 : 128)) return null;
    if (isIPv4Mapped(address) && prefix >= 96) {
      address = embeddedIPv4(address, 12);
      prefix -= 96;
    }
    return withMethods({ kind: 'cidr', address, prefix, port: 0 });
  }
  let host = text;
  let port = 0;
  if (text.startsWith('[')) {
    const close = text.indexOf(']');
    if (close < 2) return null;
    host = text.slice(1, close);
    if (close < text.length - 1) {
      if (text[close + 1] !== ':') return null;
      const parsed = parsePort(text.slice(close + 2));
      if (parsed === null) return null;
      port = parsed;
    }
  } else if (text.split(':').length === 2) {
    const colon = text.indexOf(':');
    host = text.slice(0, colon);
    const parsed = parsePort(text.slice(colon + 1));
    if (parsed === null) return null;
    port = parsed;
  }
  const wildcard = host.startsWith('*.');
  if (wildcard) host = host.slice(2);
  if (!wildcard) {
    const address = parseIPAddress(stripTrailingDot(host));
    if (address) return withMethods({ kind: 'address', address, port });
  }
  if (host.includes(':') || /\s/.test(host) || endsInANumber(host)) return null;
  return withMethods({ kind: wildcard ? 'wildcard' : 'host', host: stripTrailingDot(host), port });
}

/** @param {NetScope} scope @param {Address} address @param {boolean} forDeny */
function coversAddress(scope, address, forDeny) {
  /** @param {Address} a */
  const exact = (a) =>
    scope.kind === 'address' ? sameAddress(a, scope.address) : scope.kind === 'cidr' && inNetwork(a, scope.address, scope.prefix);
  if (exact(address)) return true;
  const translated = forDeny ? translatedIPv4(address) : null;
  return translated !== null && exact(translated);
}

/**
 * @typedef {{ host: string, hostAddress: Address | null, port: number, method: string, address: Address | null }} NetRequest
 */

/** @param {NetScope} scope @param {string} method */
function allowMethodMatches(scope, method) {
  if (!scope.methods || method === '') return true;
  return scope.methods.has(method);
}

/** @param {NetScope} scope @param {string} method */
function denyMethodMatches(scope, method) {
  if (!scope.methods) return true;
  if (method === '') return scope.methods.size === NET_METHOD_SET.size;
  return scope.methods.has(method);
}

/** @param {NetScope} scope @param {NetRequest} request @param {boolean} forDeny */
function matchesHost(scope, request, forDeny) {
  if (scope.kind === 'private') return false;
  if (scope.port !== 0 && scope.port !== request.port) return false;
  if (scope.kind === 'host') return !request.hostAddress && request.host === scope.host;
  if (scope.kind === 'wildcard') {
    const suffix = `.${scope.host}`;
    return !request.hostAddress && request.host.length > suffix.length && request.host.endsWith(suffix);
  }
  return request.hostAddress !== null && coversAddress(scope, request.hostAddress, forDeny);
}

/** @param {NetLayer} layer @param {NetRequest} request */
function layerDenies(layer, request) {
  if (layer.denyAll) return true;
  for (const text of layer.deny) {
    const scope = parseNetScope(text);
    // a deny this port cannot read denies everything: failing open would let a
    // hop through that the engine refuses
    if (!scope) return true;
    if (!denyMethodMatches(scope, request.method)) continue;
    if (scope.kind === 'private') {
      if (request.address && isPrivateAddress(request.address)) return true;
    } else if (matchesHost(scope, request, true)) {
      return true;
    } else if (request.address && (scope.port === 0 || request.port <= 0 || scope.port === request.port) &&
      coversAddress(scope, request.address, true)) {
      return true;
    }
  }
  return false;
}

/** @param {NetLayer} layer @param {NetRequest} request @param {boolean} addressIsPrivate */
function layerAllows(layer, request, addressIsPrivate) {
  let hostMatches = layer.allowAll;
  let hasPrivate = false;
  let namesAddress = false;
  for (const text of layer.allow) {
    const scope = parseNetScope(text);
    if (!scope || !allowMethodMatches(scope, request.method)) continue;
    if (scope.kind === 'private') {
      hasPrivate = true;
      continue;
    }
    if (!hostMatches && matchesHost(scope, request, false)) hostMatches = true;
    if (request.address && !namesAddress && (scope.port === 0 || scope.port === request.port) &&
      coversAddress(scope, request.address, false)) {
      namesAddress = true;
    }
  }
  if (!request.address) return hostMatches || hasPrivate;
  if (addressIsPrivate) return hasPrivate || (hostMatches && namesAddress);
  return hostMatches;
}

/**
 * The verdict on `host`:`port`, and on one address it resolved to when one is
 * given. An address-literal host is its own address.
 * @param {NetLayer[]} layers
 * @param {string} host
 * @param {number} port
 * @param {string} [resolvedAddress]
 * @param {string} [method]
 * @returns {'allowed' | 'denied' | 'notAllowed' | 'privateNotNamed'}
 */
export function netVerdict(layers, host, port, resolvedAddress, method) {
  let name = host.trim().toLowerCase();
  if (name.length >= 2 && name.startsWith('[') && name.endsWith(']')) name = name.slice(1, -1);
  name = stripTrailingDot(name);
  if (name === '' || layers.length === 0) return 'notAllowed';
  const hostAddress = parseIPAddress(name);
  if (!hostAddress && endsInANumber(name)) return 'notAllowed';
  let address = hostAddress;
  if (resolvedAddress !== undefined) {
    address = parseIPAddress(resolvedAddress.trim().toLowerCase());
    // an address that does not parse is refused, not classified
    if (!address) return 'notAllowed';
  }
  const normalizedMethod = method ? method.trim().toUpperCase() : '';
  /** @type {NetRequest} */
  const request = { host: name, hostAddress, port, method: normalizedMethod, address };
  if (layers.some((layer) => layerDenies(layer, request))) return 'denied';
  const isPrivate = address !== null && isPrivateAddress(address);
  for (const layer of layers) {
    if (!layerAllows(layer, request, isPrivate)) {
      if (address && isPrivate && layerAllows(layer, request, false)) return 'privateNotNamed';
      return 'notAllowed';
    }
  }
  return 'allowed';
}
