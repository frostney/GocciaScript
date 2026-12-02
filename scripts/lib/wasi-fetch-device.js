// The fetch device (docs/webassembly.md#fetch-through-the-host, ADR 0237) for
// a module run under Node's node:wasi: the host side of the file
// /.goccia/fetch that the wasm32-wasip1 builds of GocciaRunner and
// GocciaTestRunner write a request to and read the answer from.
//
// node:wasi serves real files only, so this wraps its imports: the directory
// /.goccia is a preopened scratch directory holding an empty file named
// fetch, which lets the module find the device, and opening that file gives
// a descriptor this module serves itself. The request it receives is
// performed by a child Node process (wasi-fetch-device-request.mjs), which
// blocks this thread until it answers, as a WASI call must, and checks each
// redirect hop and resolved address against the request's net rules. The
// contract's codec is fetch-device-codec.mjs, which the browser's host shares.
//
//   const device = createFetchDevice({ log, directoryFd: 3 + yourPreopenCount });
//   const preopens = { ...yourPreopens, ...device.preopens };   // device last
//   const imports = device.wrap(wasi.getImportObject());
//   ... instantiate, then device.setMemory(instance.exports.memory) ...
//   device.close();

'use strict';

const { execFileSync } = require('child_process');
const fs = require('fs');
const os = require('os');
const path = require('path');

const {
  FETCH_DEVICE_DIRECTORY: DEVICE_DIRECTORY,
  FETCH_DEVICE_NAME: DEVICE_NAME,
  networkErrorAnswer,
  parseFetchDeviceRequest,
} = require('./fetch-device-codec.mjs');

const REQUEST_HELPER = path.join(__dirname, 'wasi-fetch-device-request.mjs');
// The device's descriptors, far above what node:wasi hands out.
const FIRST_DEVICE_FD = 0x40000000;
// How long past the request's own deadline the helper process may take
// before it is stopped: it ends the request at that deadline itself.
const HELPER_GRACE_MS = 5000;
// Room for the answer line beside a body at the ceiling.
const ANSWER_HEAD_ROOM = 1024 * 1024;

const ERRNO = { SUCCESS: 0, BADF: 8, SPIPE: 70 };
const FILETYPE_REGULAR_FILE = 4;
const ALL_RIGHTS = BigInt('0x1fffffff');

function networkError(message) {
  return Buffer.from(networkErrorAnswer(message));
}

// Performs one request through the helper process; the answer's bytes.
function perform(requestBytes) {
  let request;
  try {
    request = parseFetchDeviceRequest(new Uint8Array(requestBytes));
  } catch (error) {
    return networkError(`fetch device received a malformed request: ${error.message}`);
  }
  const timeout = request.timeoutMs > 0 ? request.timeoutMs + HELPER_GRACE_MS : undefined;
  try {
    return execFileSync(process.execPath, [REQUEST_HELPER], {
      input: requestBytes,
      maxBuffer: (request.maxResponseBytes || 0) + ANSWER_HEAD_ROOM,
      timeout,
      stdio: ['pipe', 'pipe', 'inherit'],
    });
  } catch (error) {
    if (error.code === 'ETIMEDOUT') return networkError('HTTP request timed out');
    return networkError(`fetch device failed: ${error.message}`);
  }
}

function createFetchDevice(options = {}) {
  const scratch = fs.mkdtempSync(path.join(os.tmpdir(), 'goccia-fetch-device-'));
  fs.writeFileSync(path.join(scratch, DEVICE_NAME), '');
  const exchanges = new Map();
  let nextFd = FIRST_DEVICE_FD;
  let memory = null;
  // node:wasi numbers preopened directories from 3 in the order they are
  // given. The caller puts the device's last, since FreePascal's runtime
  // takes the first one as the current directory.
  const deviceDirectoryFd = options.directoryFd;

  const bytes = () => new Uint8Array(memory.buffer);
  const view = () => new DataView(memory.buffer);
  const iovecs = (ptr, count) => {
    const dv = view();
    const out = [];
    for (let i = 0; i < count; i++) {
      const buf = dv.getUint32(ptr + i * 8, true);
      const len = dv.getUint32(ptr + i * 8 + 4, true);
      out.push(bytes().subarray(buf, buf + len));
    }
    return out;
  };

  const served = {
    fd_write(exchange, iovs, count, nwritten) {
      // A request written after the answer was read is refused.
      if (exchange.answer) return ERRNO.BADF;
      let total = 0;
      for (const iov of iovecs(iovs, count)) {
        exchange.request.push(Buffer.from(iov));
        total += iov.length;
      }
      view().setUint32(nwritten, total, true);
      return ERRNO.SUCCESS;
    },
    fd_read(exchange, iovs, count, nread) {
      if (!exchange.answer) {
        const requestBytes = Buffer.concat(exchange.request);
        if (options.log) fs.appendFileSync(options.log, `${requestBytes.toString('utf8')}\n`);
        exchange.answer = perform(requestBytes);
      }
      let total = 0;
      for (const iov of iovecs(iovs, count)) {
        const chunk = exchange.answer.subarray(exchange.position, exchange.position + iov.length);
        iov.set(chunk);
        exchange.position += chunk.length;
        total += chunk.length;
        if (chunk.length < iov.length) break;
      }
      view().setUint32(nread, total, true);
      return ERRNO.SUCCESS;
    },
    fd_close(exchange, fd) {
      exchanges.delete(fd);
      return ERRNO.SUCCESS;
    },
    fd_fdstat_get(exchange, out) {
      const dv = view();
      dv.setUint8(out, FILETYPE_REGULAR_FILE);
      dv.setUint16(out + 2, 0, true);
      dv.setBigUint64(out + 8, ALL_RIGHTS, true);
      dv.setBigUint64(out + 16, ALL_RIGHTS, true);
      return ERRNO.SUCCESS;
    },
    fd_seek() {
      return ERRNO.SPIPE;
    },
    fd_tell() {
      return ERRNO.SPIPE;
    },
  };

  return {
    preopens: { [DEVICE_DIRECTORY]: scratch },
    wrap(importObject) {
      const real = importObject.wasi_snapshot_preview1;
      const wrapped = { ...real };
      for (const name of Object.keys(real)) {
        if (!name.startsWith('fd_')) continue;
        wrapped[name] = (fd, ...rest) => {
          const exchange = exchanges.get(fd);
          if (!exchange) return real[name](fd, ...rest);
          if (name === 'fd_close') return served.fd_close(exchange, fd);
          const handler = served[name];
          return handler ? handler(exchange, ...rest) : ERRNO.BADF;
        };
      }
      wrapped.path_open = (dirfd, dirflags, pathPtr, pathLen, ...rest) => {
        if (dirfd === deviceDirectoryFd) {
          const name = Buffer.from(bytes().subarray(pathPtr, pathPtr + pathLen)).toString('utf8');
          if (name === DEVICE_NAME) {
            const fd = nextFd++;
            exchanges.set(fd, { request: [], answer: null, position: 0 });
            view().setUint32(rest[rest.length - 1], fd, true);
            return ERRNO.SUCCESS;
          }
        }
        return real.path_open(dirfd, dirflags, pathPtr, pathLen, ...rest);
      };
      return { ...importObject, wasi_snapshot_preview1: wrapped };
    },
    setMemory(value) {
      memory = value;
    },
    close() {
      fs.rmSync(scratch, { recursive: true, force: true });
    },
  };
}

module.exports = { createFetchDevice, DEVICE_DIRECTORY, DEVICE_NAME };
