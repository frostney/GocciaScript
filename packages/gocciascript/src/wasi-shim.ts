/**
 * The WASI preview 1 host of the npm package and of the website's
 * playground, covering the `wasi_snapshot_preview1` imports
 * `GocciaRunner.wasm` and `GocciaTestRunner.wasm` use (`WASI_IMPORTS`) and
 * nothing else:
 *
 *   - stdin is a byte buffer; stdout and stderr are captured up to a cap.
 *     Past the cap on stdout the run is stopped, as the playground's API
 *     route kills the native binary, unless the caller asks to drop the rest
 *     (`stdoutOverflow`); past it on stderr the rest is dropped.
 *   - one preopened directory, held in memory, which starts with the files
 *     the caller gives and ends with whatever the module wrote there.
 *   - optionally a stop cell in shared memory, with which another thread
 *     ends the run (`stop`).
 *   - optionally ICU's data: a preopened directory, `/.goccia/icu`, holding
 *     one read-only file whose bytes the caller's loader gives when the
 *     module first opens it (`docs/webassembly.md#icu`).
 *   - optionally the fetch device (`fetch-device.ts`): a preopened
 *     directory, `/.goccia`, holding the file `fetch`. Each opening of it is
 *     one exchange: what the module writes is the request, and its first read
 *     hands that to the caller's handler and reads back the answer.
 *   - optionally the host device (`host-device.ts`): the file `host` beside
 *     it, through which the module reaches functions of the caller's.
 *   - clocks, randomness, `poll_oneoff` clock sleeps and `proc_exit`.
 *
 * There is no host filesystem or other process behind it: every path
 * resolves inside a preopened directory or fails, and the network and the
 * caller's functions are reached only through the devices' handlers.
 *
 * It uses only what both a Web Worker and Node provide (WebAssembly,
 * TextEncoder, `performance`, `crypto.getRandomValues`), so the browser
 * runner and its Node tests run the same code.
 */

import {
  createFetchDeviceExchange,
  FETCH_DEVICE_DIRECTORY,
  FETCH_DEVICE_NAME,
  type FetchDeviceHandler,
} from "./fetch-device";
import {
  createHostExchange,
  HOST_DEVICE_NAME,
  type HostDeviceHandler,
} from "./host-device";

const ERRNO = {
  SUCCESS: 0,
  BADF: 8,
  EXIST: 20,
  INVAL: 28,
  ISDIR: 31,
  NOENT: 44,
  NOSPC: 51,
  NOTDIR: 54,
  NOTEMPTY: 55,
  SPIPE: 70,
  NOTCAPABLE: 76,
};

const FILETYPE = {
  DIRECTORY: 3,
  REGULAR_FILE: 4,
  // What Node's WASI reports for a pipe, which is what the API route's
  // native binary gets for its stdin, stdout and stderr.
  SOCKET_STREAM: 6,
} as const;

const OFLAGS = { CREAT: 1, DIRECTORY: 2, EXCL: 4, TRUNC: 8 } as const;
const FDFLAGS_APPEND = 1;
const WHENCE = { SET: 0, CUR: 1, END: 2 } as const;
const CLOCK = { REALTIME: 0, MONOTONIC: 1 } as const;
const EVENTTYPE_CLOCK = 0;
const SUBCLOCKFLAGS_ABSTIME = 1;
const ALL_RIGHTS = BigInt("0x1fffffff");
/** Where a module that links ICU reads ICU's data from
 *  (`ICU_WASI_DATA_DIRECTORY` in `source/shared/Goccia.ICU.pas`). */
export const ICU_DATA_DIRECTORY = "/.goccia/icu";

/** `proc_exit` ends the run with this, carrying the exit code. */
export class WasiExit extends Error {
  constructor(readonly code: number) {
    super(`exit ${code}`);
  }
}

/** The host stopped the run: stdout went past its cap. */
export class WasiKill extends Error {
  constructor(readonly reason: string) {
    super(reason);
  }
}

type FileNode = { kind: "file"; ino: number; data: Uint8Array; size: number };
type DirNode = {
  kind: "dir";
  ino: number;
  entries: Map<string, Node>;
  /** Nothing in it may be created, renamed or removed (the device's). */
  readOnly?: boolean;
};
/** What an opened device file does with what is written to it and read. */
type DeviceExchange = {
  write(bytes: Uint8Array): boolean;
  read(length: number): Uint8Array;
  /** Performs a request that takes until later, before it is read from. */
  perform?(): Promise<void> | undefined;
};
type DeviceNode = { kind: "device"; ino: number; open: () => DeviceExchange };
/** A file whose bytes `load` gives the first time the module opens or
 *  stats it; it then becomes a plain file, or is gone when `load` has none. */
type LazyNode = { kind: "lazy"; ino: number; load: () => Uint8Array | null };
type Node = FileNode | DirNode | DeviceNode | LazyNode;
/** What a path resolves to: a lazy file is loaded on the way. */
type ResolvedNode = Exclude<Node, LazyNode>;

type Descriptor =
  | { kind: "stdin" }
  | { kind: "stdout" }
  | { kind: "stderr" }
  | { kind: "dir"; path: DirNode[]; preopen?: string }
  | { kind: "file"; node: FileNode; position: number; append: boolean }
  | {
      kind: "device";
      node: DeviceNode;
      exchange: DeviceExchange;
    };

export type WasiHostOptions = {
  /** `argv`, the program name first. */
  args: string[];
  env: Record<string, string>;
  stdin: Uint8Array;
  /** The one preopened directory: its guest path and starting files, by
   *  their paths inside it (`a/b.txt`). A path that ends in `/` is an empty
   *  directory. */
  preopen: { path: string; files: Record<string, Uint8Array> };
  stdoutLimit: number;
  stderrLimit: number;
  /** What happens to a run that writes more to stdout than `stdoutLimit`:
   *  the host stops it (the default), or drops the rest and lets it run. */
  stdoutOverflow?: "stop" | "drop";
  /** A cell of shared memory. Once another thread stores a value other than
   *  0 in it and wakes it (`Atomics.store`, `Atomics.notify`), the monotonic
   *  clock is far ahead at each reading and a sleep ends, so an engine that
   *  runs with a `--timeout` ends the run as at its time limit, with what it
   *  does then: sandbox mode still writes its diff. The cell may be set
   *  before the engine starts. */
  stop?: Int32Array<SharedArrayBuffer>;
  /** The most a file in the preopened directory may grow to. */
  fileSizeLimit: number;
  /** Offer the fetch device, answering each request with this handler. */
  fetchDevice?: FetchDeviceHandler;
  /** Offer the host device, performing its requests with this handler. */
  hostDevice?: HostDeviceHandler;
  /** Offer ICU's data file `name` (`icudt79l.dat`) at `/.goccia/icu`, whose
   *  bytes `load` gives on the module's first use of ICU, or `null` when it
   *  cannot: the module then runs without ICU. The time `load` takes, a
   *  download in the browser, is the host's, not the script's: the monotonic
   *  clock, which the engine's `--timeout` reads, does not advance across it,
   *  and `onHostWait` tells the caller when it starts and ends, so a
   *  wall-clock limit can pause too. */
  icuData?: { name: string; load: () => Uint8Array | null };
  onHostWait?: (waiting: boolean) => void;
  /** Called with each piece of stdout or stderr the host keeps, as the
   *  module writes it, so a caller can show what a run printed even when
   *  the run never returns. */
  onOutput?: (stream: "stdout" | "stderr", data: Uint8Array) => void;
};

export type WasiRunOptions = WasiHostOptions & {
  /** Suspend the module while a promise of `hostDevice`'s is pending
   *  (JavaScript Promise Integration). */
  suspends?: boolean;
  /** Called after instantiation, just before `_start` runs. */
  onStart?: () => void;
};

/** JavaScript Promise Integration, which TypeScript has no types for. */
type PromiseIntegration = {
  Suspending: new (call: (...args: number[]) => unknown) => unknown;
  promising(call: () => void): () => Promise<void>;
};

/** What the module left behind when it stopped. */
export type WasiOutput = {
  stdout: Uint8Array;
  stderr: Uint8Array;
  stdoutTruncated: boolean;
  stderrTruncated: boolean;
  /** The preopened directory's files, by their paths inside it. */
  files: Record<string, Uint8Array>;
};

export type WasiRunResult = WasiOutput & {
  /** The module's exit code, or `null` when it trapped or was stopped. */
  exitCode: number | null;
  /** Why the host stopped the run, or `null`. */
  killed: string | null;
  /** The error the module trapped with (e.g. a host stack overflow). */
  trap: Error | null;
};

class OutputSink {
  private chunks: Uint8Array[] = [];
  private bytes = 0;
  truncated = false;

  constructor(
    private readonly limit: number,
    private readonly onKeep?: (data: Uint8Array) => void,
  ) {}

  /** Keep what fits; return whether all of it did. */
  write(data: Uint8Array): boolean {
    const room = this.limit - this.bytes;
    const kept = data.length <= room ? data.slice() : data.slice(0, room);
    if (kept.length > 0) {
      this.chunks.push(kept);
      this.bytes += kept.length;
      this.onKeep?.(kept);
    }
    if (kept.length === data.length) return true;
    this.truncated = true;
    return false;
  }

  contents(): Uint8Array {
    const out = new Uint8Array(this.bytes);
    let offset = 0;
    for (const chunk of this.chunks) {
      out.set(chunk, offset);
      offset += chunk.length;
    }
    return out;
  }
}

/** How far each reading of the monotonic clock is ahead of the one before
 *  once a run is told to stop: 100 days, past any time limit a host can set
 *  a timer for. */
const STOP_STEP_NS = BigInt(100 * 86_400) * BigInt(1_000_000_000);
/** The readings that step ahead: 1000 make 274 years, and nanoseconds in 64
 *  signed bits end at 292. */
const STOP_STEPS = 1000;

function sleepUntil(
  deadline: () => boolean,
  remainingMs: () => number,
  stop?: Int32Array<SharedArrayBuffer>,
): void {
  // A worker may block. `Atomics.wait` sleeps without spinning where a
  // SharedArrayBuffer exists (Node, a cross-origin-isolated page); elsewhere
  // the wait spins on the clock. Waiting on the stop cell ends the sleep when
  // the run is told to stop.
  let cell =
    stop ??
    (typeof SharedArrayBuffer === "function"
      ? new Int32Array(new SharedArrayBuffer(4))
      : null);
  while (!deadline()) {
    if (!cell) continue;
    try {
      Atomics.wait(cell, 0, 0, Math.max(0, remainingMs()));
    } catch {
      // Atomics.wait is refused on this thread: spin instead.
      cell = null;
    }
  }
}

/** A fresh host for one instance of a module. The import functions are
 *  plain functions over `WebAssembly.Memory`, so they can be called, and
 *  tested, without a module. */
export function createWasiHost(options: WasiHostOptions) {
  const encoder = new TextEncoder();
  const decoder = new TextDecoder();
  let nextIno = 1;
  const now = () => BigInt(Date.now()) * BigInt(1_000_000);
  // The monotonic clock leaves out the time the host spent loading a file
  // for the module (`icuData`), which is not the script's to account for.
  let hostWaitNs = BigInt(0);
  const stopped = () =>
    options.stop !== undefined && Atomics.load(options.stop, 0) !== 0;
  // An engine that is told to stop while it starts reads its start time after
  // that. One jump would move this start with the clock and leave the whole
  // time limit to run, so each reading is a step ahead of the last.
  let stopSteps = 0;
  const monotonic = () => {
    if (stopSteps < STOP_STEPS && stopped()) stopSteps++;
    return (
      BigInt(Math.round(performance.now() * 1_000_000)) -
      hostWaitNs +
      BigInt(stopSteps) * STOP_STEP_NS
    );
  };
  const startedAt = now();

  const root: DirNode = { kind: "dir", ino: nextIno++, entries: new Map() };
  for (const [path, data] of Object.entries(options.preopen.files)) {
    const parts = path.split("/");
    const name = parts.pop() ?? "";
    let dir = root;
    for (const part of parts) {
      let next = dir.entries.get(part);
      if (next?.kind !== "dir") {
        next = { kind: "dir", ino: nextIno++, entries: new Map() };
        dir.entries.set(part, next);
      }
      dir = next;
    }
    if (name === "") continue;
    dir.entries.set(name, {
      kind: "file",
      ino: nextIno++,
      data: data.slice(),
      size: data.length,
    });
  }

  const stdout = new OutputSink(options.stdoutLimit, (data) =>
    options.onOutput?.("stdout", data),
  );
  const stderr = new OutputSink(options.stderrLimit, (data) =>
    options.onOutput?.("stderr", data),
  );
  let stdinPosition = 0;
  const fds: (Descriptor | undefined)[] = [
    { kind: "stdin" },
    { kind: "stdout" },
    { kind: "stderr" },
    { kind: "dir", path: [root], preopen: options.preopen.path },
  ];
  // The host's directories come after the caller's: FreePascal's runtime
  // takes the first preopened directory as the current one.
  if (options.icuData) {
    const icuDirectory: DirNode = {
      kind: "dir",
      ino: nextIno++,
      readOnly: true,
      entries: new Map([
        [
          options.icuData.name,
          { kind: "lazy", ino: nextIno++, load: options.icuData.load },
        ],
      ]),
    };
    fds.push({
      kind: "dir",
      path: [icuDirectory],
      preopen: ICU_DATA_DIRECTORY,
    });
  }
  const { fetchDevice, hostDevice } = options;
  if (fetchDevice || hostDevice) {
    const deviceDirectory: DirNode = {
      kind: "dir",
      ino: nextIno++,
      readOnly: true,
      entries: new Map(),
    };
    const offer = (name: string, open: () => DeviceExchange) =>
      deviceDirectory.entries.set(name, {
        kind: "device",
        ino: nextIno++,
        open,
      });
    if (fetchDevice)
      offer(FETCH_DEVICE_NAME, () => createFetchDeviceExchange(fetchDevice));
    if (hostDevice)
      offer(HOST_DEVICE_NAME, () => createHostExchange(hostDevice));
    fds.push({
      kind: "dir",
      path: [deviceDirectory],
      preopen: FETCH_DEVICE_DIRECTORY,
    });
  }
  const argBytes = options.args.map((arg) => encoder.encode(arg));
  const envBytes = Object.entries(options.env).map(([key, value]) =>
    encoder.encode(`${key}=${value}`),
  );

  let memory: WebAssembly.Memory | null = null;
  const view = () => new DataView((memory as WebAssembly.Memory).buffer);
  const bytes = () => new Uint8Array((memory as WebAssembly.Memory).buffer);
  const readString = (ptr: number, len: number) =>
    decoder.decode(bytes().slice(ptr, ptr + len));

  /** Gather the iovec array at `ptr` as views onto memory. */
  const iovecs = (ptr: number, count: number): Uint8Array[] => {
    const dv = view();
    const mem = bytes();
    const out: Uint8Array[] = [];
    for (let i = 0; i < count; i++) {
      const buf = dv.getUint32(ptr + i * 8, true);
      const len = dv.getUint32(ptr + i * 8 + 4, true);
      out.push(mem.subarray(buf, buf + len));
    }
    return out;
  };

  const writeStrings = (
    list: Uint8Array[],
    pointers: number,
    buffer: number,
  ) => {
    const dv = view();
    const mem = bytes();
    let offset = buffer;
    list.forEach((item, i) => {
      dv.setUint32(pointers + i * 4, offset, true);
      mem.set(item, offset);
      mem[offset + item.length] = 0;
      offset += item.length + 1;
    });
    return ERRNO.SUCCESS;
  };

  const writeSizes = (
    list: Uint8Array[],
    countPtr: number,
    sizePtr: number,
  ) => {
    const dv = view();
    dv.setUint32(countPtr, list.length, true);
    dv.setUint32(
      sizePtr,
      list.reduce((sum, item) => sum + item.length + 1, 0),
      true,
    );
    return ERRNO.SUCCESS;
  };

  const writeFilestat = (ptr: number, node: Node | null, filetype: number) => {
    const dv = view();
    dv.setBigUint64(ptr, BigInt(0), true); // dev
    dv.setBigUint64(ptr + 8, BigInt(node?.ino ?? 0), true);
    dv.setUint8(ptr + 16, filetype);
    dv.setBigUint64(ptr + 24, BigInt(1), true); // nlink
    dv.setBigUint64(
      ptr + 32,
      BigInt(node?.kind === "file" ? node.size : 0),
      true,
    );
    dv.setBigUint64(ptr + 40, startedAt, true);
    dv.setBigUint64(ptr + 48, startedAt, true);
    dv.setBigUint64(ptr + 56, startedAt, true);
  };

  const nodeType = (node: Node) =>
    node.kind === "dir" ? FILETYPE.DIRECTORY : FILETYPE.REGULAR_FILE;

  /** A resolved path: the chain of directories from the preopened one down
   *  to the one holding the last component, that component's name, and its
   *  node if it exists. A path naming a directory itself (`.`, `a/..`) comes
   *  back as `name: "."` with the chain ending at that directory. */
  type Resolved =
    | {
        ok: true;
        parent: DirNode[];
        name: string;
        node: ResolvedNode | undefined;
      }
    | { ok: false; errno: number };

  /** The entry `name` of `dir`, a lazy file loaded into a plain one (a copy,
   *  so a write never reaches the loader's bytes) or dropped when it has no
   *  bytes to give. */
  const materialize = (
    dir: DirNode,
    name: string,
  ): ResolvedNode | undefined => {
    const node = dir.entries.get(name);
    if (node?.kind !== "lazy") return node;
    options.onHostWait?.(true);
    const started = performance.now();
    let data: Uint8Array | null;
    try {
      data = node.load();
    } finally {
      hostWaitNs += BigInt(
        Math.round((performance.now() - started) * 1_000_000),
      );
      options.onHostWait?.(false);
    }
    if (!data) {
      dir.entries.delete(name);
      return undefined;
    }
    const file: FileNode = {
      kind: "file",
      ino: node.ino,
      data: data.slice(),
      size: data.length,
    };
    dir.entries.set(name, file);
    return file;
  };

  /** Resolve `path` against the directory descriptor `fd`. `..` never climbs
   *  above the preopened directory, and an absolute path is refused: WASI
   *  paths are relative to a descriptor. */
  const resolve = (fd: number, path: string): Resolved => {
    const base = fds[fd];
    if (!base) return { ok: false, errno: ERRNO.BADF };
    if (base.kind !== "dir") return { ok: false, errno: ERRNO.NOTDIR };
    // Node's WASI answers an empty path with EINVAL; the modules are tested
    // against it.
    if (path.length === 0) return { ok: false, errno: ERRNO.INVAL };
    if (path.startsWith("/")) return { ok: false, errno: ERRNO.NOTCAPABLE };
    const parts = path.split("/").filter((p) => p !== "" && p !== ".");
    const chain = [...base.path];
    for (let i = 0; i < parts.length; i++) {
      const part = parts[i];
      if (part === "..") {
        if (chain.length === 1) return { ok: false, errno: ERRNO.NOTCAPABLE };
        chain.pop();
        continue;
      }
      const node = materialize(chain[chain.length - 1], part);
      if (i === parts.length - 1) {
        return { ok: true, parent: chain, name: part, node };
      }
      if (!node) return { ok: false, errno: ERRNO.NOENT };
      if (node.kind !== "dir") return { ok: false, errno: ERRNO.NOTDIR };
      chain.push(node);
    }
    return {
      ok: true,
      parent: chain,
      name: ".",
      node: chain[chain.length - 1],
    };
  };

  const resolveString = (fd: number, ptr: number, len: number) =>
    resolve(fd, readString(ptr, len));

  /** Whether a path's directory refuses changes to its entries. */
  const readOnly = (parent: DirNode[]) =>
    parent.some((dir) => dir.readOnly === true);

  const fileOf = (fd: number) => {
    const d = fds[fd];
    return d?.kind === "file" ? d : null;
  };

  const writeFile = (
    d: Extract<Descriptor, { kind: "file" }>,
    data: Uint8Array,
  ): number => {
    const start = d.append ? d.node.size : d.position;
    const end = start + data.length;
    if (end > options.fileSizeLimit) return ERRNO.NOSPC;
    if (end > d.node.data.length) {
      const grown = new Uint8Array(Math.max(end, d.node.data.length * 2, 256));
      grown.set(d.node.data.subarray(0, d.node.size));
      d.node.data = grown;
    }
    // A write past the end leaves a hole that reads as zeros, never as what
    // the buffer held before a truncation.
    if (start > d.node.size) d.node.data.fill(0, d.node.size, start);
    d.node.data.set(data, start);
    d.node.size = Math.max(d.node.size, end);
    d.position = end;
    return ERRNO.SUCCESS;
  };

  const imports = {
    args_get: (argv: number, buf: number) => writeStrings(argBytes, argv, buf),
    args_sizes_get: (count: number, size: number) =>
      writeSizes(argBytes, count, size),
    environ_get: (environ: number, buf: number) =>
      writeStrings(envBytes, environ, buf),
    environ_sizes_get: (count: number, size: number) =>
      writeSizes(envBytes, count, size),

    clock_time_get: (id: number, _precision: bigint, out: number) => {
      let time: bigint;
      if (id === CLOCK.REALTIME) {
        time = now();
      } else {
        // Monotonic, and the CPU-time clocks, which a single-threaded run
        // cannot tell apart from it.
        time = monotonic();
      }
      view().setBigUint64(out, time, true);
      return ERRNO.SUCCESS;
    },

    fd_close: (fd: number) => {
      if (!fds[fd]) return ERRNO.BADF;
      fds[fd] = undefined;
      return ERRNO.SUCCESS;
    },

    fd_fdstat_get: (fd: number, out: number) => {
      const d = fds[fd];
      if (!d) return ERRNO.BADF;
      const dv = view();
      const type =
        d.kind === "dir"
          ? FILETYPE.DIRECTORY
          : d.kind === "file" || d.kind === "device"
            ? FILETYPE.REGULAR_FILE
            : FILETYPE.SOCKET_STREAM;
      dv.setUint8(out, type);
      dv.setUint16(
        out + 2,
        d.kind === "file" && d.append ? FDFLAGS_APPEND : 0,
        true,
      );
      dv.setBigUint64(out + 8, ALL_RIGHTS, true);
      dv.setBigUint64(out + 16, ALL_RIGHTS, true);
      return ERRNO.SUCCESS;
    },

    // wasi-libc's fcntl(F_SETFL), which the C code linked into the modules
    // (ICU) reaches: only a file's append flag means anything here.
    fd_fdstat_set_flags: (fd: number, flags: number) => {
      const d = fds[fd];
      if (!d) return ERRNO.BADF;
      if (d.kind === "file") d.append = (flags & FDFLAGS_APPEND) !== 0;
      else if (flags & FDFLAGS_APPEND) return ERRNO.INVAL;
      return ERRNO.SUCCESS;
    },

    fd_filestat_get: (fd: number, out: number) => {
      const d = fds[fd];
      if (!d) return ERRNO.BADF;
      if (d.kind === "file" || d.kind === "device")
        writeFilestat(out, d.node, FILETYPE.REGULAR_FILE);
      else if (d.kind === "dir")
        writeFilestat(out, d.path[d.path.length - 1], FILETYPE.DIRECTORY);
      else writeFilestat(out, null, FILETYPE.SOCKET_STREAM);
      return ERRNO.SUCCESS;
    },

    fd_filestat_set_size: (fd: number, size: bigint) => {
      const d = fileOf(fd);
      if (!d) return fds[fd] ? ERRNO.INVAL : ERRNO.BADF;
      // A u64 of 2^63 or more arrives as a negative i64.
      if (size < BigInt(0)) return ERRNO.INVAL;
      const length = Number(size);
      if (length > options.fileSizeLimit) return ERRNO.NOSPC;
      if (length > d.node.data.length) {
        const grown = new Uint8Array(length);
        grown.set(d.node.data.subarray(0, d.node.size));
        d.node.data = grown;
      } else if (length > d.node.size) {
        d.node.data.fill(0, d.node.size, length);
      }
      d.node.size = length;
      return ERRNO.SUCCESS;
    },

    fd_filestat_set_times: (fd: number) =>
      fds[fd] ? ERRNO.SUCCESS : ERRNO.BADF,

    fd_prestat_get: (fd: number, out: number) => {
      const d = fds[fd];
      if (!d) return ERRNO.BADF;
      if (d.kind !== "dir" || d.preopen === undefined) return ERRNO.BADF;
      const dv = view();
      dv.setUint8(out, 0); // preopentype dir
      dv.setUint32(out + 4, encoder.encode(d.preopen).length, true);
      return ERRNO.SUCCESS;
    },

    fd_prestat_dir_name: (fd: number, ptr: number, len: number) => {
      const d = fds[fd];
      if (!d || d.kind !== "dir" || d.preopen === undefined) {
        return ERRNO.BADF;
      }
      bytes().set(encoder.encode(d.preopen).subarray(0, len), ptr);
      return ERRNO.SUCCESS;
    },

    fd_read: (fd: number, iovs: number, count: number, nread: number) => {
      const d = fds[fd];
      if (!d) return ERRNO.BADF;
      let total = 0;
      if (d.kind === "stdin") {
        for (const iov of iovecs(iovs, count)) {
          const chunk = options.stdin.subarray(
            stdinPosition,
            stdinPosition + iov.length,
          );
          iov.set(chunk);
          stdinPosition += chunk.length;
          total += chunk.length;
          if (chunk.length < iov.length) break;
        }
      } else if (d.kind === "file") {
        for (const iov of iovecs(iovs, count)) {
          const chunk = d.node.data.subarray(
            d.position,
            Math.min(d.node.size, d.position + iov.length),
          );
          iov.set(chunk);
          d.position += chunk.length;
          total += chunk.length;
          if (chunk.length < iov.length) break;
        }
      } else if (d.kind === "device") {
        // The first read ends the request and performs it.
        const { exchange } = d;
        const read = () => {
          for (const iov of iovecs(iovs, count)) {
            const chunk = exchange.read(iov.length);
            iov.set(chunk);
            total += chunk.length;
            if (chunk.length < iov.length) break;
          }
          view().setUint32(nread, total, true);
          return ERRNO.SUCCESS;
        };
        return exchange.perform?.()?.then(read) ?? read();
      } else if (d.kind === "dir") {
        return ERRNO.ISDIR;
      } else {
        return ERRNO.BADF;
      }
      view().setUint32(nread, total, true);
      return ERRNO.SUCCESS;
    },

    fd_write: (fd: number, iovs: number, count: number, nwritten: number) => {
      const d = fds[fd];
      if (!d) return ERRNO.BADF;
      let total = 0;
      for (const iov of iovecs(iovs, count)) {
        if (d.kind === "stdout") {
          if (!stdout.write(iov) && options.stdoutOverflow !== "drop") {
            throw new WasiKill("stdout reached its limit");
          }
        } else if (d.kind === "stderr") {
          stderr.write(iov);
        } else if (d.kind === "file") {
          const errno = writeFile(d, iov);
          if (errno !== ERRNO.SUCCESS) return errno;
        } else if (d.kind === "device") {
          // One request per opening: once it is answered, no more.
          if (!d.exchange.write(iov)) return ERRNO.BADF;
        } else {
          return ERRNO.BADF;
        }
        total += iov.length;
      }
      view().setUint32(nwritten, total, true);
      return ERRNO.SUCCESS;
    },

    fd_seek: (fd: number, offset: bigint, whence: number, out: number) => {
      const d = fds[fd];
      if (!d) return ERRNO.BADF;
      if (d.kind !== "file")
        return d.kind === "dir" ? ERRNO.ISDIR : ERRNO.SPIPE;
      const base =
        whence === WHENCE.SET
          ? 0
          : whence === WHENCE.CUR
            ? d.position
            : whence === WHENCE.END
              ? d.node.size
              : -1;
      if (base < 0) return ERRNO.INVAL;
      const position = base + Number(offset);
      if (position < 0) return ERRNO.INVAL;
      d.position = position;
      view().setBigUint64(out, BigInt(position), true);
      return ERRNO.SUCCESS;
    },

    fd_tell: (fd: number, out: number) => {
      const d = fds[fd];
      if (!d) return ERRNO.BADF;
      if (d.kind !== "file") return ERRNO.SPIPE;
      view().setBigUint64(out, BigInt(d.position), true);
      return ERRNO.SUCCESS;
    },

    fd_readdir: (
      fd: number,
      buf: number,
      len: number,
      cookie: bigint,
      used: number,
    ) => {
      const d = fds[fd];
      if (!d) return ERRNO.BADF;
      if (d.kind !== "dir") return ERRNO.NOTDIR;
      const self = d.path[d.path.length - 1];
      const parent = d.path.length > 1 ? d.path[d.path.length - 2] : self;
      const entries: [string, Node][] = [
        [".", self],
        ["..", parent],
        ...self.entries,
      ];
      const mem = bytes();
      const dv = view();
      let offset = 0;
      for (let i = Number(cookie); i < entries.length; i++) {
        const [name, node] = entries[i];
        const nameBytes = encoder.encode(name);
        const record = new Uint8Array(24 + nameBytes.length);
        const rv = new DataView(record.buffer);
        rv.setBigUint64(0, BigInt(i + 1), true);
        rv.setBigUint64(8, BigInt(node.ino), true);
        rv.setUint32(16, nameBytes.length, true);
        rv.setUint8(20, nodeType(node));
        record.set(nameBytes, 24);
        const room = len - offset;
        mem.set(
          record.subarray(0, Math.min(room, record.length)),
          buf + offset,
        );
        if (record.length >= room) {
          // A full buffer tells the caller to read again from its cookie.
          offset = len;
          break;
        }
        offset += record.length;
      }
      dv.setUint32(used, offset, true);
      return ERRNO.SUCCESS;
    },

    path_create_directory: (fd: number, ptr: number, len: number) => {
      const r = resolveString(fd, ptr, len);
      if (!r.ok) return r.errno;
      if (r.node) return ERRNO.EXIST;
      if (readOnly(r.parent)) return ERRNO.NOTCAPABLE;
      r.parent[r.parent.length - 1].entries.set(r.name, {
        kind: "dir",
        ino: nextIno++,
        entries: new Map(),
      });
      return ERRNO.SUCCESS;
    },

    path_filestat_get: (
      fd: number,
      _flags: number,
      ptr: number,
      len: number,
      out: number,
    ) => {
      const r = resolveString(fd, ptr, len);
      if (!r.ok) return r.errno;
      if (!r.node) return ERRNO.NOENT;
      writeFilestat(out, r.node, nodeType(r.node));
      return ERRNO.SUCCESS;
    },

    path_filestat_set_times: (
      fd: number,
      _flags: number,
      ptr: number,
      len: number,
    ) => {
      const r = resolveString(fd, ptr, len);
      if (!r.ok) return r.errno;
      return r.node ? ERRNO.SUCCESS : ERRNO.NOENT;
    },

    path_open: (
      fd: number,
      _dirflags: number,
      ptr: number,
      len: number,
      oflags: number,
      _rightsBase: bigint,
      _rightsInheriting: bigint,
      fdflags: number,
      out: number,
    ) => {
      const r = resolveString(fd, ptr, len);
      if (!r.ok) return r.errno;
      let node = r.node;
      if (node) {
        if (oflags & OFLAGS.CREAT && oflags & OFLAGS.EXCL) return ERRNO.EXIST;
        if (oflags & OFLAGS.DIRECTORY && node.kind !== "dir") {
          return ERRNO.NOTDIR;
        }
      } else {
        if (!(oflags & OFLAGS.CREAT)) return ERRNO.NOENT;
        if (oflags & OFLAGS.DIRECTORY) return ERRNO.INVAL;
        if (readOnly(r.parent)) return ERRNO.NOTCAPABLE;
        node = {
          kind: "file",
          ino: nextIno++,
          data: new Uint8Array(0),
          size: 0,
        };
        r.parent[r.parent.length - 1].entries.set(r.name, node);
      }
      let descriptor: Descriptor;
      if (node.kind === "device") {
        descriptor = {
          kind: "device",
          node,
          exchange: node.open(),
        };
      } else if (node.kind === "dir") {
        descriptor = {
          kind: "dir",
          path: r.name === "." ? [...r.parent] : [...r.parent, node],
        };
      } else {
        if (oflags & OFLAGS.TRUNC) {
          node.data = new Uint8Array(0);
          node.size = 0;
        }
        descriptor = {
          kind: "file",
          node,
          position: 0,
          append: (fdflags & FDFLAGS_APPEND) !== 0,
        };
      }
      fds.push(descriptor);
      view().setUint32(out, fds.length - 1, true);
      return ERRNO.SUCCESS;
    },

    // Nothing here is a symbolic link, which readlink reports as EINVAL.
    path_readlink: (fd: number, ptr: number, len: number) => {
      const r = resolveString(fd, ptr, len);
      if (!r.ok) return r.errno;
      return r.node ? ERRNO.INVAL : ERRNO.NOENT;
    },

    path_remove_directory: (fd: number, ptr: number, len: number) => {
      const r = resolveString(fd, ptr, len);
      if (!r.ok) return r.errno;
      if (!r.node) return ERRNO.NOENT;
      if (r.node.kind !== "dir") return ERRNO.NOTDIR;
      if (r.name === ".") return ERRNO.INVAL;
      if (readOnly(r.parent)) return ERRNO.NOTCAPABLE;
      if (r.node.entries.size > 0) return ERRNO.NOTEMPTY;
      r.parent[r.parent.length - 1].entries.delete(r.name);
      return ERRNO.SUCCESS;
    },

    path_rename: (
      fd: number,
      oldPtr: number,
      oldLen: number,
      newFd: number,
      newPtr: number,
      newLen: number,
    ) => {
      const from = resolveString(fd, oldPtr, oldLen);
      if (!from.ok) return from.errno;
      if (!from.node) return ERRNO.NOENT;
      const to = resolveString(newFd, newPtr, newLen);
      if (!to.ok) return to.errno;
      if (from.name === "." || to.name === ".") return ERRNO.INVAL;
      if (readOnly(from.parent) || readOnly(to.parent)) {
        return ERRNO.NOTCAPABLE;
      }
      // A directory cannot move into its own subtree.
      if (from.node.kind === "dir" && to.parent.includes(from.node)) {
        return ERRNO.INVAL;
      }
      if (to.node?.kind === "dir") {
        if (from.node.kind !== "dir") return ERRNO.ISDIR;
        if (to.node.entries.size > 0) return ERRNO.NOTEMPTY;
      } else if (to.node && from.node.kind === "dir") {
        return ERRNO.NOTDIR;
      }
      from.parent[from.parent.length - 1].entries.delete(from.name);
      to.parent[to.parent.length - 1].entries.set(to.name, from.node);
      return ERRNO.SUCCESS;
    },

    path_unlink_file: (fd: number, ptr: number, len: number) => {
      const r = resolveString(fd, ptr, len);
      if (!r.ok) return r.errno;
      if (!r.node) return ERRNO.NOENT;
      if (r.node.kind === "dir") return ERRNO.ISDIR;
      if (readOnly(r.parent)) return ERRNO.NOTCAPABLE;
      r.parent[r.parent.length - 1].entries.delete(r.name);
      return ERRNO.SUCCESS;
    },

    poll_oneoff: (
      input: number,
      output: number,
      count: number,
      nevents: number,
    ) => {
      if (count === 0) return ERRNO.INVAL;
      const dv = view();
      const nowFor = (clock: number) =>
        clock === CLOCK.REALTIME ? now() : monotonic();
      type Sub = { userdata: bigint; type: number; clock: number; end: bigint };
      const subs: Sub[] = [];
      for (let i = 0; i < count; i++) {
        const base = input + i * 48;
        const userdata = dv.getBigUint64(base, true);
        const type = dv.getUint8(base + 8);
        if (type !== EVENTTYPE_CLOCK) {
          // An fd subscription: stdin and the in-memory files never block.
          subs.push({ userdata, type, clock: -1, end: BigInt(0) });
          continue;
        }
        const clock = dv.getUint32(base + 16, true);
        const timeout = dv.getBigUint64(base + 24, true);
        const flags = dv.getUint16(base + 40, true);
        const end =
          flags & SUBCLOCKFLAGS_ABSTIME ? timeout : nowFor(clock) + timeout;
        subs.push({ userdata, type, clock, end });
      }
      let ready = subs.filter((s) => s.type !== EVENTTYPE_CLOCK);
      if (ready.length === 0) {
        const first = subs.reduce((a, b) =>
          b.end - nowFor(b.clock) < a.end - nowFor(a.clock) ? b : a,
        );
        sleepUntil(
          () => stopped() || nowFor(first.clock) >= first.end,
          () => Number(first.end - nowFor(first.clock)) / 1_000_000,
          options.stop,
        );
        ready = subs.filter((s) => stopped() || nowFor(s.clock) >= s.end);
      }
      const mem = view();
      ready.forEach((s, i) => {
        const base = output + i * 32;
        mem.setBigUint64(base, s.userdata, true);
        mem.setUint16(base + 8, ERRNO.SUCCESS, true);
        mem.setUint8(base + 10, s.type);
        mem.setBigUint64(base + 16, BigInt(0), true);
        mem.setUint16(base + 24, 0, true);
      });
      mem.setUint32(nevents, ready.length, true);
      return ERRNO.SUCCESS;
    },

    proc_exit: (code: number) => {
      throw new WasiExit(code);
    },

    random_get: (buf: number, len: number) => {
      const target = bytes().subarray(buf, buf + len);
      for (let i = 0; i < len; i += 65536) {
        crypto.getRandomValues(target.subarray(i, Math.min(len, i + 65536)));
      }
      return ERRNO.SUCCESS;
    },
  };

  return {
    imports,
    setMemory: (value: WebAssembly.Memory) => {
      memory = value;
    },
    output: (): WasiOutput => {
      const files: Record<string, Uint8Array> = {};
      const collect = (dir: DirNode, prefix: string) => {
        for (const [name, node] of dir.entries) {
          if (node.kind === "file")
            files[prefix + name] = node.data.slice(0, node.size);
          else if (node.kind === "dir") collect(node, `${prefix}${name}/`);
        }
      };
      collect(root, "");
      return {
        stdout: stdout.contents(),
        stderr: stderr.contents(),
        stdoutTruncated: stdout.truncated,
        stderrTruncated: stderr.truncated,
        files,
      };
    },
  };
}

/** A host for one instance: its import functions, which read and write the
 *  instance's memory once `setMemory` names it, and what it captured. */
export type WasiHost = ReturnType<typeof createWasiHost>;

/** Instantiate `module` under a fresh WASI host and run its `_start`. Each
 *  call is a new instance, so a run that trapped leaves nothing behind. */
export async function runWasi(
  module: WebAssembly.Module,
  options: WasiRunOptions,
): Promise<WasiRunResult> {
  const host = createWasiHost(options);
  const { Suspending, promising } =
    WebAssembly as unknown as PromiseIntegration;
  const instance = await WebAssembly.instantiate(module, {
    wasi_snapshot_preview1: {
      ...host.imports,
      ...(options.suspends && {
        fd_read: new Suspending(host.imports.fd_read),
      }),
    } as WebAssembly.ModuleImports,
  });
  host.setMemory(instance.exports.memory as WebAssembly.Memory);

  let exitCode: number | null = null;
  let killed: string | null = null;
  let trap: Error | null = null;
  options.onStart?.();
  try {
    const start = instance.exports._start as () => void;
    if (options.suspends) await promising(start)();
    else start();
    exitCode = 0;
  } catch (error) {
    const WasmException = (
      WebAssembly as unknown as {
        Exception?: new (...args: never[]) => unknown;
      }
    ).Exception;
    if (error instanceof WasiExit) exitCode = error.code;
    else if (error instanceof WasiKill) killed = error.reason;
    else if (
      typeof WasmException === "function" &&
      error instanceof WasmException
    )
      trap = new Error("uncaught WebAssembly exception");
    else trap = error instanceof Error ? error : new Error(String(error));
  }

  return { ...host.output(), exitCode, killed, trap };
}

/** The `wasi_snapshot_preview1` functions this host provides, for checking
 *  a module's imports against. */
export const WASI_IMPORTS: readonly string[] = Object.keys(
  createWasiHost({
    args: [],
    env: {},
    stdin: new Uint8Array(0),
    preopen: { path: "/", files: {} },
    stdoutLimit: 0,
    stderrLimit: 0,
    fileSizeLimit: 0,
  }).imports,
);
