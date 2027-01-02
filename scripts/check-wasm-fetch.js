#!/usr/bin/env node
// Checks fetch() in the wasm32-wasip1 build of GocciaRunner through the fetch
// device (docs/webassembly.md#fetch-through-the-host), against a local HTTP
// server: the module runs under scripts/run-wasi.js with --fetch-device, whose
// device performs each request through Node.
//
// - a 200 with its headers and body, a gzip body, a 404, a followed redirect,
//   redirect "error", a body over the ceiling and a request past its signal's
//   timeout answer as the built-in client answers them, and a request still
//   waiting at the run's --timeout ends the run;
// - a short answer arrives under the largest --max-fetch-bytes, and a device
//   whose read fails is a network error;
// - a host the net capability refuses is refused before the device sees a
//   request; the device refuses a redirect hop the capability refuses before
//   it requests it, even in the middle of a chain, and an address a name
//   resolves to that the capability does not name; and a name only the
//   private scope allows is refused before the device sees it, since a
//   browser's device could not check its address;
// - HEAD answers at once from a server that keeps the connection open, a
//   redirect that leaves the origin drops Authorization, Cookie and
//   Proxy-Authorization, twenty redirects are followed and a twenty-first is
//   refused, and a redirect to another scheme is refused;
// - without the device, fetch() fails without connecting, as before;
// - .invalid and localhost names, a trailing dot included, get the same
//   answer with the device and without it.
//
//   node scripts/check-wasm-fetch.js <GocciaRunner module>
//
// check-wasm-modules.js runs it too.

'use strict';

const { spawn } = require('child_process');
const fs = require('fs');
const http = require('http');
const os = require('os');
const path = require('path');
const zlib = require('zlib');

const RUN_WASI = path.join(__dirname, 'run-wasi.js');
const DEVICE_LIBRARY = path.join(__dirname, 'lib', 'wasi-fetch-device.js');
const RUN_TIMEOUT_MS = 60000;
const CEILING = 1024;
const LARGEST_CEILING = 2 ** 31 - 1;
const SIGNAL_TIMEOUT_MS = 300;
const RUN_DEADLINE_MS = 1000;

// The fixture server: each path answers one way. /hang never answers.
function startServer() {
  const hanging = new Set();
  // each request as host and path, to tell which hops were requested
  const requested = [];
  const server = http.createServer((request, response) => {
    const url = new URL(request.url, 'http://fixture');
    requested.push(`${request.headers.host}${url.pathname}`);
    const port = server.address().port;
    switch (url.pathname) {
      case '/ok':
        response.writeHead(200, 'OK', { 'content-type': 'text/plain', 'x-fixture': 'device' });
        response.end('hello device');
        return;
      case '/redirect':
        response.writeHead(302, 'Found', { location: '/ok' });
        response.end();
        return;
      case '/redirect-away':
        // the same server under another name, which the run does not allow
        response.writeHead(302, 'Found', { location: `http://localhost:${server.address().port}/ok` });
        response.end();
        return;
      case '/start':
        // a chain whose middle hop names the server as localhost, which the run does not allow
        response.writeHead(302, 'Found', { location: `http://localhost:${port}/mid` });
        response.end();
        return;
      case '/mid':
        response.writeHead(302, 'Found', { location: `http://127.0.0.1:${port}/end` });
        response.end();
        return;
      case '/end':
        response.writeHead(200, 'OK', { 'content-type': 'text/plain' });
        response.end('end of the chain');
        return;
      case '/cross':
        response.writeHead(302, 'Found', { location: `http://localhost:${port}/echo` });
        response.end();
        return;
      case '/same':
        response.writeHead(302, 'Found', { location: '/echo' });
        response.end();
        return;
      case '/echo':
        // which of the request's headers arrived
        response.writeHead(200, 'OK', { 'content-type': 'application/json' });
        response.end(JSON.stringify(Object.fromEntries(['authorization', 'cookie', 'proxy-authorization', 'x-other']
          .map((name) => [name, name in request.headers]))));
        return;
      case '/utf8':
        // a Location's bytes are UTF-8, written one character each
        response.writeHead(302, 'Found', { location: Buffer.from('/caf\u00e9', 'utf8').toString('latin1') });
        response.end();
        return;
      case '/caf%C3%A9':
        response.writeHead(200, 'OK', { 'content-type': 'text/plain' });
        response.end('utf-8 path');
        return;
      case '/host':
        // the Host and User-Agent the request arrived with
        response.writeHead(200, 'OK', { 'content-type': 'text/plain' });
        response.end(`${request.headers.host} ${request.headers['user-agent']}`);
        return;
      case '/tabbed':
        // a tab is the one control character a header value can hold, and no part of the URL
        response.writeHead(302, 'Found', { location: `http://127.0.\t0.1:${port}/o\tk` });
        response.end();
        return;
      case '/bad-host':
        response.writeHead(302, 'Found', { location: `http://127.0.0.1%00:${port}/ok` });
        response.end();
        return;
      case '/ftp':
        response.writeHead(302, 'Found', { location: `ftp://127.0.0.1:${port}/file` });
        response.end();
        return;
      case '/gzip':
        response.writeHead(200, 'OK', { 'content-type': 'text/plain', 'content-encoding': 'gzip' });
        response.end(zlib.gzipSync('hello decoded device'));
        return;
      case '/big':
        response.writeHead(200, 'OK', { 'content-type': 'application/octet-stream' });
        response.end(Buffer.alloc(CEILING + 1, 0x61));
        return;
      case '/hang':
        hanging.add(response);
        return;
      default:
        if (url.pathname.startsWith('/chain/')) {
          // /chain/<n> takes n redirects to reach its end
          const left = Number(url.pathname.slice('/chain/'.length));
          if (left > 0) response.writeHead(302, 'Found', { location: `/chain/${left - 1}` });
          else response.writeHead(200, 'OK', { 'content-type': 'text/plain' });
          response.end(left > 0 ? '' : 'end of the chain');
          return;
        }
        response.writeHead(404, 'Not Found', { 'content-type': 'text/plain' });
        response.end('nope');
    }
  });
  return new Promise((resolve) => {
    server.listen(0, '127.0.0.1', () => resolve({
      port: server.address().port,
      requested,
      close: () => {
        for (const response of hanging) response.destroy();
        server.closeAllConnections();
        return new Promise((done) => server.close(done));
      },
    }));
  });
}

// Runs the module without blocking this process, which serves the requests. hostOptions are run-wasi.js's
// options for every run, such as --icu-data, whose directory the host then preopens beside the device's.
let hostOptions = [];
function runModule(runner, dir, wasiOptions, args, nodeOptions = []) {
  return new Promise((resolve) => {
    const child = spawn(process.execPath,
      ['--no-warnings', ...nodeOptions, RUN_WASI, '--dir', dir, ...hostOptions, ...wasiOptions, path.resolve(runner), ...args],
      { stdio: ['ignore', 'pipe', 'pipe'] });
    let output = '';
    child.stdout.on('data', (chunk) => { output += chunk; });
    child.stderr.on('data', (chunk) => { output += chunk; });
    const timer = setTimeout(() => child.kill('SIGKILL'), RUN_TIMEOUT_MS);
    child.on('close', (status) => {
      clearTimeout(timer);
      resolve({ status, output });
    });
  });
}

function expectLines(name, output, expected) {
  for (const line of expected) {
    if (!output.includes(line)) {
      throw new Error(`${name}: expected the output to include\n  ${line}\nbut it was:\n${output}`);
    }
  }
}

async function checkFetch(runner, options = []) {
  hostOptions = options;
  const server = await startServer();
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'goccia-wasm-fetch-'));
  try {
    const base = `http://127.0.0.1:${server.port}`;
    const log = path.join(dir, 'device.log');
    const script = path.join(dir, 'fetch.js');
    fs.writeFileSync(script, [
      'const show = async (label, request) => {',
      '  try {',
      '    const r = await request;',
      '    console.log(label, r.status, r.statusText, r.url, r.redirected, r.headers.get("x-fixture"), await r.text());',
      '  } catch (e) {',
      '    console.log(label, e.name, e.message);',
      '  }',
      '};',
      `await show("ok", fetch("${base}/ok"));`,
      `await show("missing", fetch("${base}/missing"));`,
      `await show("redirect", fetch("${base}/redirect"));`,
      `await show("refused", fetch("${base}/redirect", { redirect: "error" }));`,
      `await show("gzip", fetch("${base}/gzip"));`,
      `await show("big", fetch("${base}/big"));`,
      `await show("hang", fetch("${base}/hang", { signal: AbortSignal.timeout(${SIGNAL_TIMEOUT_MS}) }));`,
      `await show("away", fetch("${base}/redirect-away"));`,
      'await show("denied", fetch("http://not-allowed.invalid/"));',
      `await show("tabs", fetch(" http://127.0.\\t0.1:${server.port}/o\\r\\nk\\t"));`,
      `await show("tabbed", fetch("${base}/tabbed"));`,
      `await show("bad", fetch("http://127.0.0.1%00:${server.port}/ok"));`,
      `await show("bad-host", fetch("${base}/bad-host"));`,
      '',
    ].join('\n'));
    const engineArgs = [`--allow-net=127.0.0.1:${server.port}`, `--max-fetch-bytes=${CEILING}`, script];

    const started = Date.now();
    const withDevice = await runModule(runner, dir, ['--fetch-device', '--fetch-device-log', log], engineArgs);
    expectLines('with the device', withDevice.output, [
      `ok 200 OK ${base}/ok false device hello device`,
      `missing 404 Not Found ${base}/missing false null nope`,
      `redirect 200 OK ${base}/ok true device hello device`,
      'refused TypeError redirect refused: the request\'s redirect mode is "error"',
      `gzip 200 OK ${base}/gzip false null hello decoded device`,
      `big TypeError HTTP response body exceeds ${CEILING} byte limit`,
      'hang TimeoutError',
      `away PermissionDenied net: localhost:${server.port}`,
      'denied PermissionDenied net: not-allowed.invalid',
      `tabs 200 OK ${base}/ok false device hello device`,
      `tabbed 200 OK ${base}/ok true device hello device`,
      `bad TypeError Invalid fetch URL: 'http://127.0.0.1%00:${server.port}/ok' is not a valid URL`,
      'bad-host TypeError Invalid URL: malformed redirect location',
    ]);
    const requests = fs.readFileSync(log, 'utf8').trim().split('\n').map((line) => JSON.parse(line));
    const urls = requests.map((request) => request.url);
    if (urls.some((url) => url.includes('not-allowed.invalid'))) {
      throw new Error(`the device received a request the engine should have refused:\n${urls.join('\n')}`);
    }
    if (urls.some((url) => /[\0-\x20\x7f]|%00/.test(url))) {
      throw new Error(`the device received a URL as the script wrote it, not as it parses:\n${JSON.stringify(urls)}`);
    }
    if (requests[0].maxResponseBytes !== CEILING || requests[0].redirect !== 'follow' || requests[0].method !== 'GET') {
      throw new Error(`the device received an unexpected request: ${JSON.stringify(requests[0])}`);
    }
    console.log(`${runner}: fetch() through the device answers as the built-in client (${Date.now() - started} ms); ` +
      `the device received ${requests.length} requests and none for a refused host`);

    // a 32-bit sum with a ceiling this high is negative, and then the shortest answer counts as too long
    const unlimited = path.join(dir, 'unlimited.js');
    fs.writeFileSync(unlimited, `const r = await fetch("${base}/ok");\nconsole.log("largest", r.status, await r.text());\n`);
    const largest = await runModule(runner, dir, ['--fetch-device'],
      [`--allow-net=127.0.0.1:${server.port}`, `--max-fetch-bytes=${LARGEST_CEILING}`, unlimited]);
    expectLines('the largest ceiling', largest.output, ['largest 200 hello device']);
    console.log(`${runner}: an answer arrives under the largest --max-fetch-bytes`);

    // the device's descriptors start at 0x40000000, and 29 is WASI's errno io
    const brokenDevice = path.join(dir, 'broken-device.cjs');
    fs.writeFileSync(brokenDevice, [
      `const library = require(${JSON.stringify(DEVICE_LIBRARY)});`,
      'const create = library.createFetchDevice;',
      'library.createFetchDevice = (options) => {',
      '  const device = create(options);',
      '  const wrap = (imports) => {',
      '    const wrapped = device.wrap(imports);',
      '    const wasi = wrapped.wasi_snapshot_preview1;',
      '    const read = wasi.fd_read;',
      '    wasi.fd_read = (fd, ...rest) => (fd >= 0x40000000 ? 29 : read(fd, ...rest));',
      '    return wrapped;',
      '  };',
      '  return { ...device, wrap };',
      '};',
      '',
    ].join('\n'));
    const broken = path.join(dir, 'broken.js');
    fs.writeFileSync(broken, `try { await fetch("${base}/ok"); } catch (e) { console.log("broken", e.name, e.message); }\n`);
    const failed = await runModule(runner, dir, ['--fetch-device'], [`--allow-net=127.0.0.1:${server.port}`, broken],
      ['--require', brokenDevice]);
    expectLines('a device whose read fails', failed.output, ['broken TypeError fetch device failed while answering']);
    console.log(`${runner}: a device whose read fails is a network error`);

    const hops = path.join(dir, 'hops.js');
    fs.writeFileSync(hops, [
      'const show = async (label, request) => {',
      '  try { const r = await request; console.log(label, r.status, r.url, await r.text()); }',
      '  catch (e) { console.log(label, e.name, e.message); }',
      '};',
      `await show("chain", fetch("${base}/start"));`,
      `await show("named", fetch("http://localhost:${server.port}/ok"));`,
      '',
    ].join('\n'));
    server.requested.length = 0;
    const middle = await runModule(runner, dir, ['--fetch-device'], [`--allow-net=127.0.0.1:${server.port}`, hops]);
    expectLines('a refused middle hop', middle.output, [`chain PermissionDenied net: localhost:${server.port}`]);
    if (server.requested.some((hop) => hop.endsWith('/mid') || hop.endsWith('/end'))) {
      throw new Error(`the device requested a hop the net capability refuses: ${server.requested.join(', ')}`);
    }
    // localhost resolves to a loopback address, which a host allow alone does not name
    server.requested.length = 0;
    const unnamed = await runModule(runner, dir, ['--fetch-device'], [`--allow-net=localhost:${server.port}`, hops]);
    expectLines('a private address the capability does not name', unnamed.output,
      [`named PermissionDenied net: localhost:${server.port}`]);
    if (server.requested.length > 0) {
      throw new Error(`the device connected to an address the net capability refuses: ${server.requested.join(', ')}`);
    }
    console.log(`${runner}: the device refuses a middle redirect hop and an unnamed private address before ` +
      'requesting them');

    // a name only the private scope allows: no device could vouch for its address
    const privateLog = path.join(dir, 'private.log');
    const privateOnly = await runModule(runner, dir, ['--fetch-device', '--fetch-device-log', privateLog],
      ['--allow-net=private', hops]);
    expectLines('a name only the private scope allows', privateOnly.output,
      [`named PermissionDenied net: localhost:${server.port}`]);
    if (fs.existsSync(privateLog) && fs.readFileSync(privateLog, 'utf8').includes('localhost')) {
      throw new Error('the device received a request for a name only the private scope allows');
    }
    console.log(`${runner}: a name only the private scope allows is refused before the device sees it`);

    // the server keeps each connection open (Node's keep-alive), which a HEAD response must not wait for
    const redirects = path.join(dir, 'redirects.js');
    const credentials = '{ Authorization: "a", Cookie: "c", "Proxy-Authorization": "p", "X-Other": "o" }';
    fs.writeFileSync(redirects, [
      'const show = async (label, request) => {',
      '  try { const r = await request; console.log(label, r.status, r.statusText, JSON.stringify(await r.text())); }',
      '  catch (e) { console.log(label, e.name, e.message); }',
      '};',
      `await show("head", fetch("${base}/ok", { method: "HEAD", signal: AbortSignal.timeout(3000) }));`,
      `await show("same", fetch("${base}/same", { headers: ${credentials} }));`,
      `await show("cross", fetch("${base}/cross", { headers: ${credentials} }));`,
      `await show("twenty", fetch("${base}/chain/20"));`,
      `await show("twenty-one", fetch("${base}/chain/21"));`,
      `await show("scheme", fetch("${base}/ftp"));`,
      `await show("utf8", fetch("${base}/utf8"));`,
      `await show("host", fetch("${base}/host", { headers: { Host: "elsewhere.test" } }));`,
      '',
    ].join('\n'));
    const followed = await runModule(runner, dir, ['--fetch-device'],
      [`--allow-net=127.0.0.1:${server.port},localhost:${server.port},127.0.0.1`, redirects]);
    const allArrived = JSON.stringify({ authorization: true, cookie: true, 'proxy-authorization': true, 'x-other': true });
    const credentialsDropped = JSON.stringify(
      { authorization: false, cookie: false, 'proxy-authorization': false, 'x-other': true });
    expectLines('HEAD and redirects', followed.output, [
      'head 200 OK ""',
      `same 200 OK ${JSON.stringify(allArrived)}`,
      `cross 200 OK ${JSON.stringify(credentialsDropped)}`,
      'twenty 200 OK "end of the chain"',
      'twenty-one TypeError redirect limit exceeded: more than 20 redirects',
      'scheme TypeError Unsupported scheme: ftp',
      'utf8 200 OK "utf-8 path"',
      `host 200 OK ${JSON.stringify(`127.0.0.1:${server.port} GocciaScript/1.0`)}`,
    ]);
    console.log(`${runner}: HEAD answers at once; a redirect off the origin drops credentials; twenty redirects ` +
      'are followed, a twenty-first and one to another scheme refused; a script\'s Host is not sent');

    const stuck = path.join(dir, 'stuck.js');
    fs.writeFileSync(stuck, `await fetch("${base}/hang");\nconsole.log("answered");\n`);
    const deadline = await runModule(runner, dir, ['--fetch-device'],
      [`--allow-net=127.0.0.1:${server.port}`, `--timeout=${RUN_DEADLINE_MS}`, stuck]);
    if (deadline.status !== 1) throw new Error(`a run stuck in fetch() exited ${deadline.status}:\n${deadline.output}`);
    expectLines('a run stuck in fetch()', deadline.output, [`timed out after ${RUN_DEADLINE_MS}ms`]);
    console.log(`${runner}: a run waiting on the device ends at its --timeout`);

    const withoutDevice = await runModule(runner, dir, [], engineArgs);
    expectLines('without the device', withoutDevice.output, [
      `ok TypeError Failed to connect to host: 127.0.0.1 (this build has no network sockets)`,
    ]);
    console.log(`${runner}: without the device, fetch() fails without connecting`);

    // hosts whose answer needs no lookup get it with the device and without: RFC 6761's names, a trailing dot included
    const known = path.join(dir, 'known.js');
    const knownUrls = ['http://never.invalid/', 'http://never.invalid./', `http://localhost:${server.port}/ok`,
      `http://localhost.:${server.port}/ok`];
    fs.writeFileSync(known, [
      `for (const url of ${JSON.stringify(knownUrls)}) {`,
      '  try { console.log(url, (await fetch(url)).status); }',
      '  catch (e) { console.log(url, e.name, e.message); }',
      '}',
      '',
    ].join('\n'));
    for (const [host, deviceOptions] of [['with the device', ['--fetch-device']], ['without the device', []]]) {
      const answers = await runModule(runner, dir, deviceOptions, ['--allow-net=never.invalid,localhost', known]);
      expectLines(`names known without a lookup, ${host}`, answers.output, [
        `${knownUrls[0]} TypeError Failed to resolve host: never.invalid (an .invalid name never resolves)`,
        `${knownUrls[1]} TypeError Failed to resolve host: never.invalid. (an .invalid name never resolves)`,
        `${knownUrls[2]} PermissionDenied net: localhost:${server.port}`,
        `${knownUrls[3]} PermissionDenied net: localhost.:${server.port}`,
      ]);
    }
    console.log(`${runner}: .invalid and localhost names are answered alike with and without the device`);
  } finally {
    fs.rmSync(dir, { recursive: true, force: true });
    await server.close();
  }
}

module.exports = { checkFetch };

if (require.main === module) {
  const [runner] = process.argv.slice(2);
  if (!runner) {
    console.error('usage: node scripts/check-wasm-fetch.js <GocciaRunner module>');
    process.exitCode = 1;
  } else {
    checkFetch(runner).catch((error) => {
      console.error(error.message ?? error);
      process.exitCode = 1;
    });
  }
}
