#!/usr/bin/env node
// Performs one fetch-device request (wasi-fetch-device.js): the request on
// stdin, the device's answer on stdout. A separate process, so the WASI host
// that waits for it can block its own thread; fetch-device-perform.mjs does the
// work.

import { answer } from './fetch-device-perform.mjs';

const chunks = [];
for await (const chunk of process.stdin) chunks.push(chunk);
process.stdout.write(await answer(new Uint8Array(Buffer.concat(chunks))));
