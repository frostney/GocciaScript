#!/usr/bin/env node
// Performs one fetch-device request (wasi-fetch-device.js) with Node's fetch:
// the request's JSON on stdin, the device's answer on stdout. A separate
// process, so the WASI host that waits for it can block its own thread.
//
// It applies the request's redirect mode, its timeout and its response
// ceiling as the built-in client does, with the client's messages, following
// redirects itself so that "error" and "manual" mean what they mean there. It
// checks no hop against an allowlist: the engine checks the request's URL
// before the device sees it and the final URL after.

'use strict';

const REDIRECT_STATUSES = new Set([301, 302, 303, 307, 308]);
const MAX_REDIRECTS = 20;

function answer(head, body = Buffer.alloc(0)) {
  process.stdout.write(Buffer.concat([Buffer.from(`${JSON.stringify(head)}\n`), body]));
}

function fail(message) {
  answer({ ok: false, error: message });
}

async function readStdin() {
  const chunks = [];
  for await (const chunk of process.stdin) chunks.push(chunk);
  return Buffer.concat(chunks).toString('utf8');
}

async function readBody(response, limit) {
  const chunks = [];
  let total = 0;
  if (!response.body) return Buffer.alloc(0);
  for await (const chunk of response.body) {
    total += chunk.length;
    if (total > limit) {
      throw Object.assign(new Error(`HTTP response body exceeds ${limit} byte limit`), { network: true });
    }
    chunks.push(Buffer.from(chunk));
  }
  return Buffer.concat(chunks);
}

async function main() {
  const request = JSON.parse(await readStdin());
  const signal = request.timeoutMs > 0 ? AbortSignal.timeout(request.timeoutMs) : undefined;
  let url = request.url;
  let redirected = false;
  let redirects = 0;
  for (;;) {
    let response;
    try {
      response = await fetch(url, {
        method: request.method,
        headers: request.headers,
        redirect: 'manual',
        signal,
      });
    } catch (error) {
      if (signal?.aborted) return fail('HTTP request timed out');
      return fail(`Failed to connect to host: ${new URL(url).hostname}`);
    }
    const location = response.headers.get('location');
    if (REDIRECT_STATUSES.has(response.status) && location !== null && request.redirect !== 'manual') {
      await response.body?.cancel();
      if (request.redirect === 'error') return fail('redirect refused: the request\'s redirect mode is "error"');
      if (++redirects > MAX_REDIRECTS) return fail(`redirect limit exceeded: more than ${MAX_REDIRECTS} redirects`);
      url = new URL(location, url).href;
      redirected = true;
      continue;
    }
    let body;
    try {
      body = await readBody(response, request.maxResponseBytes);
    } catch (error) {
      if (error.network) return fail(error.message);
      if (signal?.aborted) return fail('HTTP request timed out');
      return fail(`HTTP response failed: ${error.message}`);
    }
    return answer({
      ok: true,
      status: response.status,
      statusText: response.statusText,
      url,
      redirected,
      headers: [...response.headers],
      bodyLength: body.length,
    }, body);
  }
}

main().catch((error) => {
  fail(`fetch device failed: ${error.message}`);
});
