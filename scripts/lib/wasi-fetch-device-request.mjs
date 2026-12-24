#!/usr/bin/env node
// Performs one fetch-device request (wasi-fetch-device.js): the request on
// stdin, the device's answer on stdout. A separate process, so the WASI host
// that waits for it can block its own thread; fetch-device-perform.mjs does the
// work.

import {
  CLIENT_MESSAGES,
  networkErrorAnswer,
  parseFetchDeviceRequest,
} from './fetch-device-codec.mjs';
import { answer } from './fetch-device-perform.mjs';

const chunks = [];
for await (const chunk of process.stdin) chunks.push(chunk);
let request = null;
let malformed = '';
try {
  request = parseFetchDeviceRequest(new Uint8Array(Buffer.concat(chunks)));
} catch (error) {
  malformed = error.message;
}
process.stdout.write(
  request ? await answer(request) : networkErrorAnswer(CLIENT_MESSAGES.malformedRequest(malformed)),
);
