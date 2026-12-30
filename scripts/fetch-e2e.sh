#!/usr/bin/env bash
#
# End-to-end CLI tests for fetch().
# Spins up a local HTTP server, makes real requests, validates responses.
#
# Usage: bash scripts/fetch-e2e.sh
# Requires: ./build/GocciaRunner, python3; on Linux also node and openssl

set -euo pipefail

RUNNER="./build/GocciaRunner"
PASS=0
FAIL=0
TMPFILE="/tmp/goccia-fetch-e2e-$$.js"
MODULE_FILE="/tmp/goccia-fetch-e2e-module-$$.js"
PORT_FILE="/tmp/goccia-fetch-port-$$.txt"
IPV6_PORT_FILE="/tmp/goccia-fetch-ipv6-port-$$.txt"
# CI sets this to a hosts-file fixture whose only address is ::1.
IPV6_FIXTURE_HOST="${GOCCIA_FETCH_IPV6_HOST:-}"
HTTP2_DIR=""
SERVER_PID=""
HTTP2_SERVER_PID=""

cleanup() {
  [ -n "$SERVER_PID" ] && kill "$SERVER_PID" 2>/dev/null || true
  [ -n "$HTTP2_SERVER_PID" ] && kill "$HTTP2_SERVER_PID" 2>/dev/null || true
  rm -f "$TMPFILE" "$MODULE_FILE" "$PORT_FILE" "$IPV6_PORT_FILE"
  [ -n "$HTTP2_DIR" ] && rm -rf "$HTTP2_DIR" || true
}
trap cleanup EXIT

# --- Start test server ---

# Waits until the server with process $1 has written its ports to the file $2; $3 names the server. Loaded CI hosts can
# take more than five seconds to start it, so the wait is bounded generously, and a server that ended is told from a slow
# one.
wait_for_ports() {
  for _ in $(seq 1 300); do
    [ -s "$2" ] && return 0
    if ! kill -0 "$1" 2>/dev/null; then
      echo "FAIL: the $3 test server exited before writing its port" >&2
      return 1
    fi
    sleep 0.1
  done
  echo "FAIL: the $3 test server did not write its port within 30 seconds" >&2
  return 1
}

python3 scripts/fetch_test_server.py "$PORT_FILE" "$IPV6_PORT_FILE" &
SERVER_PID=$!
wait_for_ports "$SERVER_PID" "$PORT_FILE" fetch || exit 1
PORT="$(cat "$PORT_FILE")"
BASE="http://127.0.0.1:${PORT}"

echo "=== fetch CLI end-to-end tests (server on port $PORT) ==="
echo ""

# The net capability is denied by default, so every invocation names the test
# server's address. An explicit IP scope also reaches that private address
# (ADR 0122), so no `private` grant is needed for 127.0.0.1 itself.
ALLOW_HOST="--allow-net=127.0.0.1"

run_js() {
  echo "$1" > "$TMPFILE"
  "$RUNNER" "$ALLOW_HOST" "$TMPFILE" --compat-asi 2>&1
}

# Same as run_js, but with extra loader flags before the script path, so the
# policy flags can be exercised against the same live server. Extra flags that
# grant net themselves replace the default grant.
run_js_with() {
  local extra="$1"
  local grant="$ALLOW_HOST"
  case "$extra" in
    *--allow-net*) grant="" ;;
  esac
  echo "$2" > "$TMPFILE"
  # $extra and $grant are deliberate flag lists, so word splitting is wanted.
  # shellcheck disable=SC2086
  "$RUNNER" $grant $extra "$TMPFILE" --compat-asi 2>&1
}

assert_fetch_result() {
  local desc="$1"
  local expected_exit="$2"
  local exit_code="$3"
  local actual="$4"
  local expected_output="$5"
  local announce_pass="$6"

  if [ "$exit_code" -ne "$expected_exit" ]; then
    echo "FAIL: $desc (exit code: expected $expected_exit, got $exit_code)"
    echo "  output: $actual"
    FAIL=$((FAIL + 1))
    return
  fi

  if [ -n "$expected_output" ]; then
    if grep -qF -- "$expected_output" <<< "$actual"; then
      [ "$announce_pass" = "1" ] && echo "PASS: $desc"
      PASS=$((PASS + 1))
    else
      echo "FAIL: $desc (output mismatch)"
      echo "  expected to contain: $expected_output"
      echo "  actual: $actual"
      FAIL=$((FAIL + 1))
    fi
  else
    [ "$announce_pass" = "1" ] && echo "PASS: $desc"
    PASS=$((PASS + 1))
  fi
}

check_with() {
  local desc="$1"
  local extra="$2"
  local expected_exit="$3"
  local source="$4"
  shift 4
  local expected_output="${1:-}"
  local actual
  local exit_code

  actual="$(run_js_with "$extra" "$source")" && exit_code=0 || exit_code=$?
  assert_fetch_result "$desc" "$expected_exit" "$exit_code" "$actual" "$expected_output" 0
}

check_args() {
  local desc="$1"
  local expected_exit="$2"
  local source="$3"
  local expected_output="$4"
  shift 4
  local actual
  local exit_code

  echo "$source" > "$TMPFILE"
  actual="$("$RUNNER" "$@" "$TMPFILE" --compat-asi 2>&1)" && exit_code=0 || exit_code=$?
  assert_fetch_result "$desc" "$expected_exit" "$exit_code" "$actual" "$expected_output" 1
}

check() {
  local desc="$1"
  local expected_exit="$2"
  local source="$3"
  shift 3
  local expected_output="${1:-}"
  local actual
  local exit_code

  set +e
  actual="$(run_js "$source")"
  exit_code=$?
  set -e
  assert_fetch_result "$desc" "$expected_exit" "$exit_code" "$actual" "$expected_output" 1
}

if [ -s "$IPV6_PORT_FILE" ]; then
  IPV6_PORT="$(cat "$IPV6_PORT_FILE")"
  IPV6_BASE="http://[::1]:${IPV6_PORT}"
  IPV6_HOST_BASE="http://localhost:${IPV6_PORT}"
  check_with "IPv6 loopback is connected with a bracketed Host header" \
    "--allow-net=[::1]:${IPV6_PORT}" 0 "
const r = await fetch('${IPV6_BASE}/echo-headers')
console.log(r.status, (await r.json()).headers.Host)
" "200 [::1]:${IPV6_PORT}"
  check_with "IPv4 loopback falls back to IPv6 loopback" \
    "--allow-net=localhost,private" 0 "
const r = await fetch('${IPV6_HOST_BASE}/text', { signal: AbortSignal.timeout(2000) })
console.log(r.status, await r.text())
" "200 hello world"
  check_with "A hostname-only grant refuses both loopback families" \
    "--allow-net=localhost" 0 "
try {
  await fetch('${IPV6_HOST_BASE}/text', { signal: AbortSignal.timeout(2000) })
  console.log('unexpected success')
} catch (error) {
  console.log(error.name)
}
" "PermissionDenied"
  # the URL Standard refuses a zone identifier in an IPv6 literal, so fetch() rejects the URL once net allows its host
  # (ADR 0374); the client's own refusal of it stays behind that
  check_with "a scoped IPv6 literal is an invalid URL" \
    "--allow-net" 0 "
try {
  await fetch('http://[::1%25lo]:${IPV6_PORT}/text')
} catch (error) {
  console.log(error.message)
}
" "Invalid fetch URL: 'http://[::1%25lo]:${IPV6_PORT}/text' is not a valid URL without credentials"
  check_with "an address grant does not cover the address with a zone" \
    "--allow-net=[::1]:${IPV6_PORT}" 0 "
try {
  await fetch('http://[::1%25lo]:${IPV6_PORT}/text')
} catch (error) {
  console.log(error.name)
}
" "PermissionDenied"
  if [ -n "$IPV6_FIXTURE_HOST" ]; then
    check_with "the system resolver returns IPv6 for a hostname" \
      "--allow-net=${IPV6_FIXTURE_HOST}:${IPV6_PORT},[::1]:${IPV6_PORT}" 0 "
const r = await fetch('http://${IPV6_FIXTURE_HOST}:${IPV6_PORT}/echo-headers')
console.log(r.status, (await r.json()).headers.Host)
" "200 ${IPV6_FIXTURE_HOST}:${IPV6_PORT}"
  fi
elif [ -n "$IPV6_FIXTURE_HOST" ]; then
  echo "FAIL: the IPv6 hostname fixture requires a loopback listener"
  FAIL=$((FAIL + 1))
else
  echo "SKIP: IPv6 loopback listener is unavailable"
fi

# --- GET text ---
check "GET /text returns 200 with body" 0 "
const r = await fetch('${BASE}/text')
const t = await r.text()
console.log(r.status, r.ok, t)
" "200 true hello world"

# --- GET JSON ---
check "Response.json() parses body" 0 "
const r = await fetch('${BASE}/json')
const data = await r.json()
console.log(data.method, data.url)
" "GET /json"

# --- Custom headers ---
check "custom headers are sent" 0 "
const r = await fetch('${BASE}/echo-headers', {
  headers: { 'X-Goccia-Test': 'hello123' },
})
const data = await r.json()
const val = data.headers['X-Goccia-Test'] || data.headers['x-goccia-test']
console.log(val)
" "hello123"

check "a request names GocciaScript as its User-Agent unless the script names one" 0 "
const agent = async (init) => {
  const { headers } = await (await fetch('${BASE}/echo-headers', init)).json()
  return Object.entries(headers).filter(([name]) => name.toLowerCase() === 'user-agent').map(([, value]) => value).join()
}
console.log(await agent(), await agent({ headers: { 'user-agent': 'own/2' } }))
" "GocciaScript/1.0 own/2"

# --- Headers init: pairs and a record's enumerable keys (WHATWG Fetch HeadersInit) ---
check "headers given as name/value pairs are sent by name" 0 "
const r = await fetch('${BASE}/echo-headers', { headers: [['X-One', '1'], ['x-two', '2'], ['X-One', '3']] })
const h = Object.fromEntries(Object.entries((await r.json()).headers).map(([k, v]) => [k.toLowerCase(), v]))
console.log(h['x-one'], h['x-two'], '0' in h, 'length' in h)
" "1, 3 2 false false"

check "a record's non-enumerable keys are not sent" 0 "
const init = { 'X-Shown': 'yes' }
Object.defineProperty(init, 'X-Hidden', { value: 'no', enumerable: false })
const r = await fetch('${BASE}/echo-headers', { headers: init })
const h = Object.fromEntries(Object.entries((await r.json()).headers).map(([k, v]) => [k.toLowerCase(), v]))
console.log(h['x-shown'], 'x-hidden' in h)
" "yes false"

# a ByteString's U+0080..U+00FF are sent as the bytes 80..FF, as browsers send them; the server reads header bytes as
# ISO-8859-1, so UTF-8 bytes would echo back as two characters each
check "a header value from U+0080 to U+00FF is sent one byte per character" 0 "
const r = await fetch('${BASE}/echo-headers', { headers: { 'X-Latin': '\\u00e9 \\u00ff' } })
const h = Object.fromEntries(Object.entries((await r.json()).headers).map(([k, v]) => [k.toLowerCase(), v]))
console.log([...h['x-latin']].map((c) => c.codePointAt(0).toString(16)).join(' '))
" "e9 20 ff"

check "a response header value with a NUL rejects the fetch" 0 "
const outcome = await fetch('${BASE}/nul-header').then(() => 'fulfilled', (e) => e.name)
console.log(outcome)
" "TypeError"

# --- HEAD ---
check "HEAD returns empty body" 0 "
const r = await fetch('${BASE}/', { method: 'HEAD' })
const t = await r.text()
console.log(r.status, t.length)
" "200 0"

# --- Response headers ---
check "response headers.get returns content-type" 0 "
const r = await fetch('${BASE}/text')
console.log(r.headers.get('content-type'))
" "text/plain"

# --- Compressed responses (ADR 0311) ---
check "a compressed body is read decoded, its headers unchanged" 0 "
const read = async (coding) => {
  const r = await fetch('${BASE}/coded/' + coding)
  return r.headers.get('content-encoding') + ' ' + await r.text()
}
console.log(await read('gzip'), await read('deflate'))
" "gzip decoded text deflate decoded text"

check "a compressed body cut short rejects with TypeError" 0 "
try { await fetch('${BASE}/coded/gzip/bad') } catch (e) { console.log(e.name, e.message) }
" "TypeError HTTP response body could not be decoded: the data ends too early"

check "a response with wrong framing rejects with the TypeError docs/built-ins-fetch.md names" 0 "
for (const name of ['short', 'chunk-cut', 'chunk-size', 'chunk-end', 'length', 'lengths']) {
  try { await fetch('${BASE}/broken/' + name); console.log(name) } catch (e) { console.log(e.name + ': ' + e.message) }
}
" "TypeError: Invalid HTTP response: truncated fixed-length body
TypeError: Invalid HTTP response: truncated chunked body
TypeError: Invalid HTTP chunk size: zz
TypeError: Invalid HTTP response: malformed chunked body
TypeError: Invalid HTTP Content-Length: 1x
TypeError: Invalid HTTP response: conflicting Content-Length headers"

check "the client's Accept-Encoding, a script's own, and identity for a Range" 0 "
const sent = async (headers) => {
  const seen = (await (await fetch('${BASE}/echo-headers', { headers })).json()).headers
  return Object.entries(seen).filter(([name]) => name.toLowerCase() === 'accept-encoding').map(([, value]) => value).join('|')
}
console.log(await sent({}), await sent({ 'Accept-Encoding': 'br' }), await sent({ Range: 'bytes=0-1' }), 'end')
" "gzip, deflate br identity end"

# --- arrayBuffer ---
check "arrayBuffer() has correct byteLength" 0 "
const r = await fetch('${BASE}/text')
const buf = await r.arrayBuffer()
console.log(buf instanceof ArrayBuffer, buf.byteLength)
" "true 11"

# --- bodyUsed ---
check "bodyUsed lifecycle" 0 "
const r = await fetch('${BASE}/text')
const before = r.bodyUsed
await r.text()
console.log(before, r.bodyUsed)
" "false true"

# --- Redirect ---
check "302 redirect is followed" 0 "
const r = await fetch('${BASE}/redirect')
const data = await r.json()
console.log(r.status, r.redirected, data.method)
" "200 true GET"

# Redirect modes (WHATWG Fetch, HTTP fetch): "manual" answers with the
# redirect response itself and "error" refuses any redirect.
check "redirect: manual answers with the redirect response" 0 "
const r = await fetch('${BASE}/redirect', { redirect: 'manual' })
console.log(r.status, r.ok, r.redirected, r.headers.get('location'),
  r.url === '${BASE}/redirect')
" "302 false false /json true"

check "redirect: error rejects a redirect with TypeError" 0 "
try {
  await fetch('${BASE}/redirect', { redirect: 'error' })
  console.log('followed')
} catch (e) {
  console.log(e.name, e.message)
}
" "TypeError redirect refused"

check "redirect: error answers a response that is not a redirect" 0 "
const r = await fetch('${BASE}/text', { redirect: 'error' })
console.log(r.status, await r.text())
" "200 hello world"

# HTTP-redirect fetch: twenty redirects are followed; a twenty-first is a
# network error. /redirect-chain/19 is twenty redirects, the last to /json.
check "twenty redirects are followed" 0 "
const r = await fetch('${BASE}/redirect-chain/19')
console.log(r.status, r.redirected, (await r.json()).url)
" "200 true /json"

check "a twenty-first redirect is a TypeError" 0 "
try {
  await fetch('${BASE}/redirect-chain/20')
  console.log('followed')
} catch (e) {
  console.log(e.name, e.message)
}
" "TypeError redirect limit exceeded: more than 20 redirects"

# A redirect within one origin keeps caller credentials. A redirect to the
# same listener under another host name drops them but keeps ordinary headers.
check "same-origin redirect keeps credentials" 0 "
const r = await fetch('${BASE}/redirect-headers', {
  headers: { Authorization: 'Bearer test-secret', Cookie: 'session=test-secret',
    'Proxy-Authorization': 'Basic test-secret', 'X-Trace': 'keep-me' },
})
const lower = {}
for (const [name, value] of Object.entries((await r.json()).headers))
  lower[name.toLowerCase()] = value
console.log(Boolean(lower.authorization), Boolean(lower.cookie),
  Boolean(lower['proxy-authorization']), lower['x-trace'])
" "true true true keep-me"

check_with "cross-host redirect drops credentials" \
  "--allow-net=127.0.0.1,localhost,private" 0 "
const r = await fetch('${BASE}/redirect-host', {
  headers: { Authorization: 'Bearer test-secret', Cookie: 'session=test-secret',
    'Proxy-Authorization': 'Basic test-secret', 'X-Trace': 'keep-me' },
})
const lower = {}
for (const [name, value] of Object.entries((await r.json()).headers))
  lower[name.toLowerCase()] = value
console.log(Boolean(lower.authorization), Boolean(lower.cookie),
  Boolean(lower['proxy-authorization']), lower['x-trace'])
" "false false false keep-me"

# --- Non-200 status ---
check "404 returns ok=false" 0 "
const r = await fetch('${BASE}/status/404')
console.log(r.status, r.ok)
" "404 false"

check "500 returns ok=false" 0 "
const r = await fetch('${BASE}/status/500')
console.log(r.status, r.ok)
" "500 false"

# --- POST, PUT, PATCH and DELETE requests and method restriction ---
check "OPTIONS is rejected" 1 \
  "fetch('${BASE}/', { method: 'OPTIONS' })" \
  "TypeError"

check "PUT, PATCH and DELETE send their method, headers and body" 0 "
const out = []
for (const method of ['PUT', 'PATCH', 'DELETE']) {
  const d = await (await fetch('${BASE}/echo', { method, headers: { 'X-Test': method }, body: '{\"a\":1}' })).json()
  out.push([d.method, d.body, d.headers['content-length'], d.headers['x-test']].join(':'))
}
console.log(out.join('|'))
" 'PUT:{"a":1}:7:PUT|PATCH:{"a":1}:7:PATCH|DELETE:{"a":1}:7:DELETE'

check "PUT and PATCH without a body state Content-Length 0, DELETE none" 0 "
const out = []
for (const method of ['PUT', 'PATCH', 'DELETE']) {
  const d = await (await fetch('${BASE}/echo', { method })).json()
  out.push(d.method + ':' + (d.headers['content-length'] ?? 'none') + ':' + (d.headers['content-type'] ?? 'none'))
}
console.log(out.join('|'))
" "PUT:0:none|PATCH:0:none|DELETE:none:none"

check "PUT, PATCH and DELETE redirects: 301, 302, 307 and 308 keep the method and body; 303 becomes GET" 0 "
const out = []
for (const method of ['PUT', 'PATCH', 'DELETE']) {
  const line = []
  for (const status of [301, 302, 303, 307, 308]) {
    const d = await (await fetch('${BASE}/redirect-' + status, { method, body: 'b' })).json()
    line.push(d.method + ':' + d.body + ':' + (d.headers['content-type'] ? 'typed' : 'none'))
  }
  out.push(line.join(' '))
}
console.log(out.join('|'))
" "PUT:b:typed PUT:b:typed GET::none PUT:b:typed PUT:b:typed|PATCH:b:typed PATCH:b:typed GET::none PATCH:b:typed PATCH:b:typed|DELETE:b:typed DELETE:b:typed GET::none DELETE:b:typed DELETE:b:typed"

check "POST sends string body with default text/plain Content-Type" 0 "
const r = await fetch('${BASE}/echo', { method: 'POST', body: 'hello post' })
const d = await r.json()
console.log(r.status, d.method, d.body, d.headers['content-type'], d.headers['content-length'])
" "200 POST hello post text/plain;charset=UTF-8 10"

check "POST preserves explicit Content-Type and sends JSON body" 0 "
const payload = JSON.stringify({ ok: true, n: 42 })
const r = await fetch('${BASE}/echo', {
  method: 'POST',
  headers: { 'Content-Type': 'application/json', 'X-Test': 'post' },
  body: payload,
})
const d = await r.json()
console.log(r.status, d.method, d.headers['content-type'], d.headers['x-test'], d.body)
" '200 POST application/json post {"ok":true,"n":42}'

check "POST sends empty body with Content-Length 0" 0 "
const a = await (await fetch('${BASE}/echo', { method: 'POST' })).json()
const b = await (await fetch('${BASE}/echo', { method: 'POST', body: '' })).json()
console.log(a.headers['content-length'], a.headers['content-type'] ?? 'none', b.headers['content-length'], b.headers['content-type'])
" "0 none 0 text/plain;charset=UTF-8"

check "POST sends binary Uint8Array (including NUL bytes) without clobbering on caller mutation" 0 "
const bytes = new Uint8Array([0, 1, 127, 128, 255])
const p = fetch('${BASE}/echo', { method: 'POST', body: bytes })
bytes[0] = 99
const d = await (await p).json()
console.log(d.bodyHex, d.headers['content-length'], d.headers['content-type'] ?? 'none')
" "00017f80ff 5 none"

check "POST sends ArrayBuffer and offset Uint8Array/DataView slices accurately" 0 "
const backing = new Uint8Array([10, 20, 30, 40, 50])
const ab = await (await fetch('${BASE}/echo', { method: 'POST', body: backing.buffer })).json()
const slice = await (await fetch('${BASE}/echo', { method: 'POST', body: new Uint8Array(backing.buffer, 1, 3) })).json()
const view = await (await fetch('${BASE}/echo', { method: 'POST', body: new DataView(backing.buffer, 2, 2) })).json()
console.log(ab.bodyHex, slice.bodyHex, view.bodyHex)
" "0a141e2832 141e28 1e28"

check "POST sends a string body as UTF-8, an unpaired surrogate as U+FFFD" 0 "
const d = await (await fetch('${BASE}/echo', { method: 'POST', body: 'é😀\udc00x\ud800' })).json()
console.log(d.bodyHex, d.headers['content-length'])
" "c3a9f09f9880efbfbd78efbfbd 13"

check "POST sends URLSearchParams and Blob with inferred Content-Type" 0 "
const u = await (await fetch('${BASE}/echo', { method: 'POST', body: new URLSearchParams({ a: '1', b: 'two words' }) })).json()
const b = await (await fetch('${BASE}/echo', { method: 'POST', body: new Blob(['bin'], { type: 'application/octet-stream' }) })).json()
console.log(u.body, u.headers['content-type'], b.body, b.headers['content-type'])
" "a=1&b=two+words application/x-www-form-urlencoded;charset=UTF-8 bin application/octet-stream"

check "POST ignores caller Content-Length and Transfer-Encoding headers" 0 "
const d = await (await fetch('${BASE}/echo', {
  method: 'POST',
  headers: { 'Content-Length': '999', 'Transfer-Encoding': 'chunked' },
  body: 'abc',
})).json()
console.log(d.body, d.headers['content-length'], d.headers['transfer-encoding'] ?? 'none')
" "abc 3 none"

check "POST redirects: 301/302/303 become GET without body or Content-Type; 307/308 preserve POST and body" 0 "
const req = (path) => fetch('${BASE}' + path, {
  method: 'POST',
  headers: { 'Content-Type': 'application/json', 'X-Keep': 'yes' },
  body: '{\"a\":1}',
}).then((r) => r.json())
const r301 = await req('/redirect-301')
const r302 = await req('/redirect-302')
const r303 = await req('/redirect-303')
const r307 = await req('/redirect-307')
const r308 = await req('/redirect-308')
console.log([
  r301.method + ':' + (r301.headers['content-type'] ?? 'none') + ':' + r301.headers['x-keep'],
  r302.method + ':' + (r302.headers['content-type'] ?? 'none') + ':' + r302.headers['x-keep'],
  r303.method + ':' + (r303.headers['content-type'] ?? 'none') + ':' + r303.headers['x-keep'],
  r307.method + ':' + r307.headers['content-type'] + ':' + r307.body,
  r308.method + ':' + r308.headers['content-type'] + ':' + r308.body,
].join('|'))
" 'GET:none:yes|GET:none:yes|GET:none:yes|POST:application/json:{"a":1}|POST:application/json:{"a":1}'

check "a redirect that becomes GET drops every header about the body; one that keeps the body keeps them" 0 "
const names = ['content-digest', 'content-disposition', 'content-encoding', 'content-language', 'content-location',
  'content-md5', 'content-range', 'content-type', 'digest', 'last-modified', 'repr-digest']
const kept = []
for (const status of [303, 307]) {
  const headers = Object.fromEntries(names.map((name) => [name, 'x']))
  const d = await (await fetch('${BASE}/redirect-' + status, { method: 'POST', headers, body: 'b' })).json()
  kept.push(names.filter((name) => d.headers[name] === 'x').length)
}
console.log(kept.join(' '))
" "0 11"

check_with "POST 307 cross-origin drops credentials while preserving method and body" "--allow-net=127.0.0.1,localhost,private" 0 "
const r = await fetch('${BASE}/redirect-307-cross', {
  method: 'POST',
  headers: { Authorization: 'Bearer s', Cookie: 'c=1', 'Content-Type': 'text/plain', 'X-Keep': 'ok' },
  body: 'secret-free',
})
const d = await r.json()
console.log(d.method, d.body, d.headers['authorization'] ?? 'none', d.headers['cookie'] ?? 'none', d.headers['x-keep'])
" "POST secret-free none none ok"

check "POST with redirect manual and error" 0 "
const m = await fetch('${BASE}/redirect-307', { method: 'POST', body: 'hi', redirect: 'manual' })
let err = ''
try { await fetch('${BASE}/redirect-307', { method: 'POST', body: 'hi', redirect: 'error' }) } catch (e) { err = e.name }
console.log(m.status, m.redirected, m.headers.get('location'), err)
" "307 false /echo TypeError"

check_args "method-scoped allow GET+HEAD permits GET and HEAD" 0 "
const g = await fetch('${BASE}/text')
const h = await fetch('${BASE}/text', { method: 'HEAD' })
console.log(g.status, h.status)
" "200 200" \
  "--allow-net=GET+HEAD 127.0.0.1"

check_args "method-scoped allow GET+HEAD refuses POST with PermissionDenied" 0 "
try {
  await fetch('${BASE}/echo', { method: 'POST', body: 'no' })
  console.log('allowed')
} catch (e) {
  console.log(e.name + '|' + e.message)
}
" "PermissionDenied|net: POST 127.0.0.1:${PORT}" \
  "--allow-net=GET+HEAD 127.0.0.1"

check_args "method-scoped allow GET+PATCH permits PATCH and refuses PUT and DELETE" 0 "
const p = await (await fetch('${BASE}/echo', { method: 'PATCH', body: 'x' })).json()
const refused = []
for (const method of ['PUT', 'DELETE'])
  await fetch('${BASE}/echo', { method }).catch((e) => { refused.push(e.name + '|' + e.message) })
console.log(p.method, refused.join(' '))
" "PATCH PermissionDenied|net: PUT 127.0.0.1:${PORT} PermissionDenied|net: DELETE 127.0.0.1:${PORT}" \
  "--allow-net=GET+PATCH 127.0.0.1"

check_args "method-scoped allow GET+HEAD still rejects unsupported OPTIONS with TypeError" 0 "
try {
  await fetch('${BASE}/echo', { method: 'OPTIONS' })
  console.log('allowed')
} catch (e) {
  console.log(e.name)
}
" "TypeError" \
  "--allow-net=GET+HEAD 127.0.0.1"

check_args "method-scoped deny POST blocks POST while allowing GET on the same host" 0 "
const g = await fetch('${BASE}/text')
let postErr = ''
try { await fetch('${BASE}/echo', { method: 'POST', body: 'no' }) } catch (e) { postErr = e.name + '|' + e.message }
console.log(g.status, postErr)
" "200 PermissionDenied|net: POST 127.0.0.1:${PORT}" \
  "--allow-net=127.0.0.1" "--deny-net=POST 127.0.0.1"

check_args "307 cross-host redirect checks POST on the target and refuses GET+HEAD-only host" 0 "
try {
  await fetch('${BASE}/redirect-307-cross', { method: 'POST', body: 'hi' })
  console.log('allowed')
} catch (e) {
  console.log(e.name + '|' + e.message)
}
" "PermissionDenied|net: POST localhost:${PORT}" \
  "--allow-net=POST 127.0.0.1,GET+HEAD localhost,GET+HEAD private"

check_args "303 cross-host redirect downgrades POST to GET and succeeds on GET+HEAD-only host" 0 "
const r303 = await (await fetch('${BASE}/redirect-303-cross', { method: 'POST', body: 'hi' })).json()
console.log(r303.method)
" "GET" \
  "--allow-net=POST 127.0.0.1,GET+HEAD localhost,GET+HEAD private"

check_with "POST request body past --max-memory rejects with RangeError" "--max-memory=5MiB" 0 "
const big = new Uint8Array(2 * 1024 * 1024)
try {
  await fetch('${BASE}/echo', { method: 'POST', body: big })
  console.log('sent')
} catch (e) {
  console.log(e.name)
}
" "RangeError"

# --- Private ranges (ADR 0122) ---
#
# The test server listens on loopback, so it is itself a private target. An
# explicit IP allow reaches it; a host name that resolves to it needs
# `private`; and a `private` deny refuses it whatever allows it.

LOCAL_BASE="http://localhost:${PORT}"

check_with "an explicit IP allow reaches loopback" "" 0 "
const r = await fetch('${BASE}/text')
console.log(r.status)
" "200"

check_with "loopback refused with --deny-net=private" \
  "--deny-net=private" 1 "
await fetch('${BASE}/text')
" "PermissionDenied"

check_with "a deny names the refused host" \
  "--deny-net=private" 0 "
try {
  await fetch('${BASE}/text')
} catch (e) {
  console.log(e.message)
}
" "net: 127.0.0.1"

check_with "a host name resolving privately is refused without private" \
  "--allow-net=localhost" 0 "
try {
  await fetch('${LOCAL_BASE}/text')
  console.log('reached')
} catch (e) {
  console.log(e.name + ' ' + e.message)
}
" "PermissionDenied net: localhost:${PORT}"

check_with "private lets an allowed host name resolve privately" \
  "--allow-net=localhost,private" 0 "
const r = await fetch('${LOCAL_BASE}/text')
console.log(r.status)
" "200"

check_with "private alone reaches a private destination" \
  "--allow-net=private" 0 "
const r = await fetch('${LOCAL_BASE}/text')
console.log(r.status)
" "200"

check_with "private does not reach a public destination" \
  "--allow-net=private" 1 "
await fetch('http://93.184.216.34/')
" "PermissionDenied"

# A redirect hop must be resolved and validated exactly like the first
# request; validating only the initial target would leave the hole open.
#
# The initial request goes to loopback (allowed), so it is NOT rejected up
# front — the 302 then points at a private, off-allowlist address. Only per-hop
# revalidation can catch that, and the PermissionDenied must name the redirect
# target (10.255.255.1:1), not the initial host, proving the hop itself was
# checked. A regression that validates only the first request would instead
# attempt to connect to the redirect target and fail with a different,
# connect-level error.
#
# --timeout bounds that regression: the fetch connect timeout derives from the
# run's remaining time (Goccia.Fetch StartWorker: the worker's TimeoutMs is
# LimitRemainingMs plus a little slack), so a hard loader timeout caps an
# otherwise-unbounded blocking connect to 10.255.255.1:1 if per-hop validation
# regresses. In the passing case the hop is rejected before any connect, so the
# timeout never fires.
check_with "redirect hop is policy-checked, not just the initial request" \
  "--timeout=15000" 0 "
try {
  await fetch('${BASE}/redirect-external')
} catch (e) {
  console.log(e.message)
}
" "net: 10.255.255.1:1"

# --- Response body cap (WP-2) ---

check_with "response under the cap succeeds" \
  "--max-fetch-bytes=1MiB" 0 "
const r = await fetch('${BASE}/text')
console.log((await r.text()).trim())
" "hello world"

check_with "response over the cap is refused" \
  "--max-fetch-bytes=4" 1 "
await fetch('${BASE}/text')
" "TypeError"

# --- Response bodies count against the memory limit ---
#
# A body is reserved against --max-memory when its fetch settles and given
# back when it is consumed or collected, so a body that does not fit rejects
# with the catchable memory-limit RangeError, whatever --max-fetch-bytes
# allows.

check_with "a body over the memory limit rejects with RangeError" \
  "--max-memory=8MiB --max-fetch-bytes=16MiB" 0 "
try {
  await fetch('${BASE}/bytes/12582912')
  console.log('delivered')
} catch (e) {
  console.log(e.name, e.message)
}
" "RangeError Allocation failed: GC heap size exceeds the configured memory limit"

check_with "bodies held at once count together" \
  "--max-memory=8MiB --max-fetch-bytes=16MiB" 0 "
const held = []
const results = []
for (const _ of [1, 2, 3]) {
  try {
    held.push(await fetch('${BASE}/bytes/3145728'))
    results.push('ok')
  } catch (e) {
    results.push(e.name)
  }
}
console.log(results.join(','))
" "ok,ok,RangeError"

check_with "a consumed body gives its bytes back" \
  "--max-memory=8MiB --max-fetch-bytes=16MiB" 0 "
let total = 0
for (const _ of [1, 2, 3, 4]) {
  const buffer = await (await fetch('${BASE}/bytes/3145728')).arrayBuffer()
  total += buffer.byteLength
}
console.log(total)
" "12582912"

check_with "a body is in memory once while arrayBuffer() and bytes() read it" \
  "--max-memory=10MiB --max-fetch-bytes=16MiB" 0 "
let total = 0
for (const read of ['arrayBuffer', 'bytes']) {
  const body = await (await fetch('${BASE}/bytes/6291456'))[read]()
  total += body.byteLength
}
console.log(total)
" "12582912"

check "a body's buffer keeps the realm's ArrayBuffer.prototype when the global is replaced" 0 "
const realPrototype = ArrayBuffer.prototype
globalThis.ArrayBuffer = class ArrayBuffer { then(resolve) { resolve('replaced') } }
const buffer = await (await fetch('${BASE}/text')).arrayBuffer()
const bytes = await (await fetch('${BASE}/text')).bytes()
console.log(Object.getPrototypeOf(buffer) === realPrototype, Object.getPrototypeOf(bytes.buffer) === realPrototype, buffer.byteLength)
" "true true 11"

check_with "an uncaught over-limit body ends the run with RangeError" \
  "--max-memory=8MiB --max-fetch-bytes=16MiB" 1 "
await fetch('${BASE}/bytes/12582912')
" "RangeError"

check_with "new Response(body) is charged too" \
  "--max-memory=8MiB" 0 "
const text = 'a'.repeat(1258291)
const held = []
try {
  for (const _ of [1, 2, 3, 4, 5, 6, 7, 8]) held.push(new Response(text))
  console.log('held', held.length)
} catch (e) {
  console.log(e.name)
}
" "RangeError"

# --- More than 16 concurrent requests (docs/built-ins-fetch.md) ---
# A thread runs 16 requests at once; later ones wait their turn in call order.
# /wave answers request i only once 16 * (i // 16 + 1) requests have arrived, so
# with the cap and FIFO each wave of 16 holds exactly the next 16 requests.

check "requests past the 16-worker cap wait their turn, in order, and all complete" 0 "
await fetch('${BASE}/arrivals-reset')
const responses = await Promise.all(Array.from({ length: 96 }, (_, i) => fetch('${BASE}/wave/' + i)))
const bodies = await Promise.all(responses.map((r) => r.text()))
const seen = await (await fetch('${BASE}/arrivals')).json()
const fifo = seen.arrivals.length === 96 && seen.arrivals.every((tag, at) => Math.floor(Number(tag) / 16) === Math.floor(at / 16))
console.log('done', bodies.filter((b) => b === 'ok').length, 'peak', seen.peak, 'fifo', fifo)
" "done 96 peak 16 fifo true"

check "an abort or a signal timeout drops a waiting request before it starts" 0 "
await fetch('${BASE}/arrivals-reset')
const busy = Array.from({ length: 16 }, (_, i) => fetch('${BASE}/sleep/1500/busy' + i))
const controller = new AbortController()
const aborted = fetch('${BASE}/sleep/0/aborted', { signal: controller.signal }).then(() => 'answered', (e) => e.name)
const t0 = Date.now()
const timed = fetch('${BASE}/sleep/0/timed', { signal: AbortSignal.timeout(200) }).then(() => 'answered', (e) => e.name + (Date.now() - t0 < 1200 ? ' early' : ' late'))
const after = fetch('${BASE}/sleep/0/after').then((r) => r.status)
controller.abort()
const results = [await aborted, await timed, await after]
await Promise.all(busy)
const seen = await (await fetch('${BASE}/arrivals')).json()
console.log(results.join(','), seen.arrivals.includes('aborted') || seen.arrivals.includes('timed') ? 'started' : 'never started')
" "AbortError,TimeoutError early,200 never started"

check "a waiting request whose signal timed out while the script was busy never starts" 0 "
await fetch('${BASE}/arrivals-reset')
const quick = Array.from({ length: 16 }, (_, i) => fetch('${BASE}/sleep/50/quick' + i))
const late = fetch('${BASE}/sleep/0/late', { signal: AbortSignal.timeout(100) }).then(() => 'answered', (e) => e.name)
const until = Date.now() + 400
// busy without yielding: an iterator that ends once the time has passed
for (const _ of { [Symbol.iterator]: () => ({ next: () => ({ done: Date.now() >= until }) }) }) {}
const result = await late
await Promise.all(quick)
const seen = await (await fetch('${BASE}/arrivals')).json()
console.log(result, seen.arrivals.includes('late') ? 'started' : 'never started')
" "TimeoutError never started"

check "an abort listener's fetch does not start another waiting request whose signal timed out" 0 "
await fetch('${BASE}/arrivals-reset')
const quick = Array.from({ length: 16 }, (_, i) => fetch('${BASE}/sleep/50/quick' + i))
const first = AbortSignal.timeout(100)
let fromListener = null
first.addEventListener('abort', () => { fromListener = fetch('${BASE}/sleep/0/listener').then((r) => r.status) })
const a = fetch('${BASE}/sleep/0/first', { signal: first }).then(() => 'answered', (e) => e.name)
const b = fetch('${BASE}/sleep/0/second', { signal: AbortSignal.timeout(100) }).then(() => 'answered', (e) => e.name)
const until = Date.now() + 400
// busy without yielding: an iterator that ends once the time has passed
for (const _ of { [Symbol.iterator]: () => ({ next: () => ({ done: Date.now() >= until }) }) }) {}
const results = [await a, await b]
await Promise.all(quick)
results.push(fromListener === null ? 'no listener fetch' : await fromListener)
const seen = await (await fetch('${BASE}/arrivals')).json()
console.log(results.join(','), seen.arrivals.includes('first') || seen.arrivals.includes('second') ? 'started' : 'never started')
" "TimeoutError,TimeoutError,200 never started"

# A request in flight keeps its signal's deadline as the bound on its I/O, since the virtual timer queue does not move
# while it waits (ADR 0258). A signal AbortSignal.any() made takes the nearest deadline of its sources (#2635).
check "a request in flight times out through AbortSignal.any() as through the timeout signal itself" 0 "
const t0 = Date.now()
const settle = (p) => p.then(() => 'answered', (e) => e.name + (Date.now() - t0 < 1500 ? ' early' : ' late'))
const direct = settle(fetch('${BASE}/sleep/3000/direct', { signal: AbortSignal.timeout(200) }))
const any = settle(fetch('${BASE}/sleep/3000/any', { signal: AbortSignal.any([new AbortController().signal, AbortSignal.timeout(200)]) }))
const nested = settle(fetch('${BASE}/sleep/3000/nested', { signal: AbortSignal.any([AbortSignal.any([AbortSignal.timeout(5000), AbortSignal.timeout(300)])]) }))
console.log([await direct, await any, await nested].join(','))
" "TimeoutError early,TimeoutError early,TimeoutError early"

check "a request whose AbortSignal.any() signal outlived two timeout sources is aborted by the one due first, then the other times out" 0 "
const later = AbortSignal.timeout(400)
const sooner = AbortSignal.timeout(100)
const combined = AbortSignal.any([later, sooner])
const events = []
later.onabort = () => events.push('later')
sooner.onabort = () => events.push('sooner')
combined.onabort = () => events.push('combined')
const request = fetch('${BASE}/sleep/3000/two', { signal: combined }).then(() => 'answered', (e) => e === sooner.reason ? 'sooner reason' : 'other reason')
const until = Date.now() + 600
// busy without yielding past both deadlines: an iterator that ends once the time has passed
for (const _ of { [Symbol.iterator]: () => ({ next: () => ({ done: Date.now() >= until }) }) }) {}
const result = await request
console.log(result, events.join(','), later.aborted)
" "sooner reason sooner,combined,later true"

check "requests sharing a timeout source past its deadline are aborted in deadline order, not request order" 0 "
const sooner = AbortSignal.timeout(100)
const later = AbortSignal.timeout(400)
const onlyLater = AbortSignal.any([later])
const both = AbortSignal.any([later, sooner])
const events = []
for (const [name, s] of [['sooner', sooner], ['later', later], ['onlyLater', onlyLater], ['both', both]]) s.onabort = () => events.push(name)
const reasonOf = (e) => e === sooner.reason ? 'sooner' : e === later.reason ? 'later' : 'other'
const first = fetch('${BASE}/sleep/3000/only-later', { signal: onlyLater }).then(() => 'answered', reasonOf)
const second = fetch('${BASE}/sleep/3000/both', { signal: both }).then(() => 'answered', reasonOf)
const until = Date.now() + 600
for (const _ of { [Symbol.iterator]: () => ({ next: () => ({ done: Date.now() >= until }) }) }) {}
console.log(await first, await second, events.join(','))
" "later sooner sooner,both,later,onlyLater"

check "timeout sources with the same deadline abort in the order they were made, whatever order AbortSignal.any() lists them" 0 "
const first = AbortSignal.timeout(100)
const second = AbortSignal.timeout(100)
const combined = AbortSignal.any([second, first])
const events = []
first.onabort = () => events.push('first')
second.onabort = () => events.push('second')
combined.onabort = () => events.push('combined')
const request = fetch('${BASE}/sleep/3000/tie', { signal: combined }).then(() => 'answered', (e) => e === first.reason ? 'first reason' : 'other reason')
const until = Date.now() + 400
for (const _ of { [Symbol.iterator]: () => ({ next: () => ({ done: Date.now() >= until }) }) }) {}
console.log(await request, events.join(','))
" "first reason first,combined,second"

check "slow answers past two seconds arrive, with no signal, a controller's signal, or after waiting" 0 "
await fetch('${BASE}/arrivals-reset')
const controller = new AbortController()
const first = fetch('${BASE}/sleep/2500/signal', { signal: controller.signal })
const plain = Array.from({ length: 15 }, (_, i) => fetch('${BASE}/sleep/2500/plain' + i))
const waiting = fetch('${BASE}/sleep/2500/waiting')
const all = await Promise.allSettled([first, ...plain, waiting])
console.log(all.map((r) => r.status === 'fulfilled' ? r.value.status : r.reason.message).join(' ') === Array(17).fill(200).join(' '))
" "true"

# fetchCheck keeps the URL it normalized for fetchStart (#2466). Script that runs between them, here an init getter,
# can check another URL that never starts (OPTIONS is refused after its check); the outer fetch still goes to its own.
check "a fetch started from an init getter between the check and the start does not change the outer URL" 0 "
const outer = await fetch('${BASE}/text', { get method() { fetch('${BASE}/json', { method: 'OPTIONS' }).catch(() => {}); return 'GET' } })
console.log('outer', new URL(outer.url).pathname)
" "outer /text"

# A GET or HEAD request takes a connection an earlier request left open (ADR 0315); the server answers with the
# client's port.
check "requests to one origin share their connections" 0 "
const port = async (path = '/connection') => (await fetch('${BASE}' + path)).text()
await fetch('${BASE}/arrivals-reset')
const first = await port()
const second = await port()
const together = new Set(await Promise.all(Array.from({ length: 4 }, () => port('/connection/4'))))
const later = new Set([await port(), await port(), await port()])
console.log(first === second, together.has(first), together.size, [...later].every((p) => together.has(p)))
" "true true 4 true"

check "interim responses are read past, and a response may have no header lines" 0 "
const report = async (path) => {
  const r = await fetch('${BASE}' + path)
  return [r.status, r.redirected, [...r.headers.keys()].join(), await r.text()].join('|')
}
console.log(await report('/interim'), await report('/bare'), await report('/interim'))
" "200|false|content-length|final 204|false|| 200|false|content-length|final"

# --- A module the host loads before the script awaits a request as a script does (#3917) ---
echo "const text = await (await fetch('${BASE}/text')).text();
export default { 'app:remote': { content: 'export const text = ' + JSON.stringify(text) } };" > "$MODULE_FILE"
check_args "a --modules manifest awaits a request" 0 \
  "import { text } from 'app:remote'; console.log(text);" "hello world" "$ALLOW_HOST" "--modules=$MODULE_FILE"
check_args "a host the script may not reach is refused to its manifest too" 1 \
  "console.log('ran');" "PermissionDenied" --allow-net=example.test "--modules=$MODULE_FILE"
echo "export const text = await (await fetch('${BASE}/text')).text();" > "$MODULE_FILE"
check_args "a --globals module awaits a request" 0 \
  "console.log(text);" "hello world" "$ALLOW_HOST" "--globals=$MODULE_FILE"
echo "await fetch('${BASE}/sleep/5000/globals');" > "$MODULE_FILE"
check_args "the time limit ends a --globals module's wait for a request" 1 \
  "console.log('ran');" "file timed out after 300ms" "$ALLOW_HOST" --timeout=300 "--globals=$MODULE_FILE"
echo "await fetch('${BASE}/text'); await new Promise(() => {});" > "$MODULE_FILE"
check_args "a --globals module that awaits what nothing settles is an error" 1 \
  "console.log('ran');" "did not finish evaluating" "$ALLOW_HOST" "--globals=$MODULE_FILE"

# Two files are two engines, and each has its own connections. The second starts once the first one's is idle.
echo "console.log('port', await (await fetch('${BASE}/connection')).text())" > "$TMPFILE"
PORTS="$("$RUNNER" "$ALLOW_HOST" --jobs=1 "$TMPFILE" "$TMPFILE" --compat-asi 2>&1 | sed -n 's/^port //p' | sort -u | wc -l || true)"
if [ "$PORTS" -eq 2 ]; then
  echo "  PASS: engines do not share connections"
  PASS=$((PASS + 1))
else
  echo "  FAIL: engines do not share connections ($PORTS client ports for two engines)"
  FAIL=$((FAIL + 1))
fi

# HTTP/2 (ADR 0316), against Node.js's server. Only the OpenSSL backend offers it, which also trusts the certificate
# made here through SSL_CERT_FILE.
if [ "$(uname -s)" = "Linux" ]; then
  HTTP2_DIR="$(mktemp -d)"
  openssl req -x509 -newkey rsa:2048 -nodes -days 2 -subj /CN=localhost -addext subjectAltName=DNS:localhost \
    -keyout "$HTTP2_DIR/key.pem" -out "$HTTP2_DIR/certificate.pem" 2>/dev/null
  node scripts/fetch-http2-test-server.mjs "$HTTP2_DIR/ports" "$HTTP2_DIR/certificate.pem" "$HTTP2_DIR/key.pem" &
  HTTP2_SERVER_PID=$!
  if wait_for_ports "$HTTP2_SERVER_PID" "$HTTP2_DIR/ports" HTTP/2; then
    read -r HTTP2_PORT HTTP2_LIMITED_PORT < "$HTTP2_DIR/ports"
    HTTP2_BASE="https://localhost:$HTTP2_PORT"
    export SSL_CERT_FILE="$HTTP2_DIR/certificate.pem"

    HTTP2_FLAGS="--allow-net=localhost --allow-net=private"
    check_with "requests at once share one HTTP/2 connection" "$HTTP2_FLAGS" 0 "
const together = await Promise.all(Array.from({ length: 12 }, () => fetch('${HTTP2_BASE}/together?count=12').then((r) => r.text())))
const about = await fetch('${HTTP2_BASE}/about', { method: 'POST', headers: { 'X-Name': 'value' }, body: 'x'.repeat(200000) })
const { method, name, bytes, port } = await about.json()
console.log(new Set(together).size, port === together[0], about.headers.get('x-version'), method, name, bytes, about.status + '[' + about.statusText + ']')
" "1 true 2.0 POST value 200000 200[]"

    check_with "HTTP/2 responses are followed, decoded and read whole" "$HTTP2_FLAGS" 0 "
const responses = await Promise.all(['/moved', '/gzip', '/large'].map((path) => fetch('${HTTP2_BASE}' + path)))
const [moved, gzip, large] = responses
console.log(responses.map((r) => r.headers.get('x-version')).join(), moved.redirected, (await moved.json()).method, await gzip.text(), (await large.text()).length)
" "2.0,2.0,2.0 true GET unpacked 3145728"

    check_with "a server that allows one HTTP/2 request at a time answers many" "$HTTP2_FLAGS" 0 "
const answers = await Promise.all(Array.from({ length: 16 }, () => fetch('https://localhost:${HTTP2_LIMITED_PORT}/slow').then(async (r) => r.headers.get('x-version') + ' ' + await r.text())))
console.log(answers.length, [...new Set(answers)].join())
" "16 2.0 slow"
    unset SSL_CERT_FILE
  else
    FAIL=$((FAIL + 1))
  fi
fi

echo ""
echo "=== Results: $PASS passed, $FAIL failed ==="

if [ "$FAIL" -gt 0 ]; then
  exit 1
fi
