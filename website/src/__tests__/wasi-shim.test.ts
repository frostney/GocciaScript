import { describe, expect, test } from "bun:test";
import {
  createWasiHost,
  WASI_IMPORTS,
  WasiExit,
  type WasiHostOptions,
  WasiKill,
} from "../../../packages/gocciascript/src/wasi-shim";

const ERRNO = {
  SUCCESS: 0,
  EXIST: 20,
  INVAL: 28,
  NOENT: 44,
  NOSPC: 51,
  NOTDIR: 54,
  NOTEMPTY: 55,
  NOTCAPABLE: 76,
};
const OFLAGS = { CREAT: 1, DIRECTORY: 2, EXCL: 4, TRUNC: 8 };

const encoder = new TextEncoder();
const decoder = new TextDecoder();

/** A host over a fresh memory, with helpers to put data in and read it out.
 *  Scratch data starts at 1024; the low addresses hold out-parameters. */
function setup(overrides: Partial<WasiHostOptions> = {}) {
  const memory = new WebAssembly.Memory({ initial: 2 });
  const outputs: { stream: string; text: string }[] = [];
  const host = createWasiHost({
    args: ["GocciaRunner", "--output=json"],
    env: { NO_COLOR: "1" },
    stdin: encoder.encode("const a = 1;"),
    preopen: {
      path: "/tmp/guest",
      files: { "inline-test.js": encoder.encode("test()") },
    },
    stdoutLimit: 16,
    stderrLimit: 8,
    fileSizeLimit: 64,
    onOutput: (stream, data) =>
      outputs.push({ stream, text: decoder.decode(data) }),
    ...overrides,
  });
  host.setMemory(memory);
  const view = () => new DataView(memory.buffer);
  const bytes = () => new Uint8Array(memory.buffer);
  let next = 1024;
  /** Copy `data` into memory and return its address and length. */
  const put = (data: Uint8Array | string): [number, number] => {
    const raw = typeof data === "string" ? encoder.encode(data) : data;
    const at = next;
    bytes().set(raw, at);
    next += raw.length + 8;
    return [at, raw.length];
  };
  /** An iovec array over the given strings; returns [address, count]. */
  const iovs = (...parts: string[]): [number, number] => {
    const placed = parts.map((part) => put(part));
    const at = next;
    placed.forEach(([ptr, len], i) => {
      view().setUint32(at + i * 8, ptr, true);
      view().setUint32(at + i * 8 + 4, len, true);
    });
    next += placed.length * 8 + 8;
    return [at, placed.length];
  };
  /** An iovec of `len` bytes to read into; returns [iovs, buffer]. */
  const readBuffer = (len: number): [number, number] => {
    const buf = next;
    next += len + 8;
    const at = next;
    view().setUint32(at, buf, true);
    view().setUint32(at + 4, len, true);
    next += 16;
    return [at, buf];
  };
  const text = (ptr: number, len: number) =>
    decoder.decode(bytes().slice(ptr, ptr + len));
  const u32 = (ptr: number) => view().getUint32(ptr, true);
  const u64 = (ptr: number) => view().getBigUint64(ptr, true);
  const open = (path: string, oflags = 0, fdflags = 0) => {
    const [p, l] = put(path);
    const errno = host.imports.path_open(
      3,
      0,
      p,
      l,
      oflags,
      BigInt(0),
      BigInt(0),
      fdflags,
      16,
    );
    return { errno, fd: u32(16) };
  };
  return {
    host,
    imports: host.imports,
    outputs,
    put,
    iovs,
    readBuffer,
    text,
    u32,
    u64,
    view,
    open,
  };
}

describe("the import list", () => {
  test("is the 29 functions the host provides for the modules' imports", () => {
    expect([...WASI_IMPORTS].sort()).toEqual(
      [
        "args_get",
        "args_sizes_get",
        "clock_time_get",
        "environ_get",
        "environ_sizes_get",
        "fd_close",
        "fd_fdstat_get",
        "fd_fdstat_set_flags",
        "fd_filestat_get",
        "fd_filestat_set_size",
        "fd_filestat_set_times",
        "fd_prestat_dir_name",
        "fd_prestat_get",
        "fd_read",
        "fd_readdir",
        "fd_seek",
        "fd_tell",
        "fd_write",
        "path_create_directory",
        "path_filestat_get",
        "path_filestat_set_times",
        "path_open",
        "path_readlink",
        "path_remove_directory",
        "path_rename",
        "path_unlink_file",
        "poll_oneoff",
        "proc_exit",
        "random_get",
      ].sort(),
    );
  });
});

describe("arguments and environment", () => {
  test("sizes count UTF-8 bytes and strings are NUL-terminated", () => {
    const t = setup({ args: ["x", "é"], env: { A: "1" } });
    expect(t.imports.args_sizes_get(0, 4)).toBe(ERRNO.SUCCESS);
    expect(t.u32(0)).toBe(2);
    expect(t.u32(4)).toBe(2 + 3); // "x\0" + "é\0" (two bytes)
    t.imports.args_get(100, 200);
    expect(t.text(t.u32(100), 1)).toBe("x");
    expect(t.text(t.u32(104), 2)).toBe("é");
    expect(t.view().getUint8(t.u32(104) + 2)).toBe(0);
    t.imports.environ_sizes_get(0, 4);
    expect([t.u32(0), t.u32(4)]).toEqual([1, 4]);
    t.imports.environ_get(100, 200);
    expect(t.text(t.u32(100), 3)).toBe("A=1");
  });
});

describe("stdout and stderr", () => {
  test("stdout is captured and passed on as it is written", () => {
    const t = setup();
    const [iov, count] = t.iovs("hello ", "world\n");
    expect(t.imports.fd_write(1, iov, count, 0)).toBe(ERRNO.SUCCESS);
    expect(t.u32(0)).toBe(12);
    const out = t.host.output();
    expect(decoder.decode(out.stdout)).toBe("hello world\n");
    expect(out.stdoutTruncated).toBe(false);
    expect(t.outputs).toEqual([
      { stream: "stdout", text: "hello " },
      { stream: "stdout", text: "world\n" },
    ]);
  });

  test("stdout past its cap keeps what fits and stops the run", () => {
    const t = setup();
    const [iov, count] = t.iovs("0123456789", "abcdefghij");
    expect(() => t.imports.fd_write(1, iov, count, 0)).toThrow(WasiKill);
    const out = t.host.output();
    expect(decoder.decode(out.stdout)).toBe("0123456789abcdef");
    expect(out.stdoutTruncated).toBe(true);
  });

  test("stdout past its cap drops the rest where the caller asks for that", () => {
    const t = setup({ stdoutOverflow: "drop" });
    const [iov, count] = t.iovs("0123456789", "abcdefghij");
    expect(t.imports.fd_write(1, iov, count, 0)).toBe(ERRNO.SUCCESS);
    expect(t.u32(0)).toBe(20);
    const out = t.host.output();
    expect(decoder.decode(out.stdout)).toBe("0123456789abcdef");
    expect(out.stdoutTruncated).toBe(true);
    expect(out.stderrTruncated).toBe(false);
  });

  test("stderr is captured; past its cap the rest is dropped and the run goes on", () => {
    const t = setup();
    const [iov, count] = t.iovs("warn", "ing: too long");
    expect(t.imports.fd_write(2, iov, count, 0)).toBe(ERRNO.SUCCESS);
    expect(t.u32(0)).toBe(17);
    expect(decoder.decode(t.host.output().stderr)).toBe("warning:");
    expect(t.host.output().stderrTruncated).toBe(true);
    expect(t.outputs.map((o) => o.stream)).toEqual(["stderr", "stderr"]);
  });

  test("stdin reads across calls and then reports end of file", () => {
    const t = setup();
    const [iov, buf] = t.readBuffer(8);
    expect(t.imports.fd_read(0, iov, 1, 0)).toBe(ERRNO.SUCCESS);
    expect(t.text(buf, t.u32(0))).toBe("const a ");
    t.imports.fd_read(0, iov, 1, 0);
    expect(t.text(buf, t.u32(0))).toBe("= 1;");
    t.imports.fd_read(0, iov, 1, 0);
    expect(t.u32(0)).toBe(0);
  });

  test("the standard streams look like pipes, as under Node's WASI", () => {
    const t = setup();
    for (const fd of [0, 1, 2]) {
      expect(t.imports.fd_fdstat_get(fd, 0)).toBe(ERRNO.SUCCESS);
      expect(t.view().getUint8(0)).toBe(6);
    }
  });
});

describe("clocks, sleep, randomness and exit", () => {
  test("clock_time_get reports nanoseconds", () => {
    const t = setup();
    const before = BigInt(Date.now()) * BigInt(1_000_000);
    t.imports.clock_time_get(0, BigInt(1), 0);
    const realtime = t.u64(0);
    const after = BigInt(Date.now() + 1) * BigInt(1_000_000);
    expect(realtime >= before && realtime <= after).toBe(true);

    const mono = BigInt(Math.round(performance.now() * 1_000_000));
    t.imports.clock_time_get(1, BigInt(1), 0);
    const diff = t.u64(0) - mono;
    expect(diff >= BigInt(0) && diff < BigInt(1_000_000_000)).toBe(true);
  });

  test("poll_oneoff sleeps for a relative clock subscription and reports it", () => {
    const t = setup();
    const sub = 2048;
    t.view().setBigUint64(sub, BigInt(77), true); // userdata
    t.view().setUint8(sub + 8, 0); // clock
    t.view().setUint32(sub + 16, 1, true); // monotonic
    t.view().setBigUint64(sub + 24, BigInt(30_000_000), true); // 30 ms
    t.view().setUint16(sub + 40, 0, true);
    const started = performance.now();
    expect(t.imports.poll_oneoff(sub, 3072, 1, 0)).toBe(ERRNO.SUCCESS);
    expect(performance.now() - started).toBeGreaterThanOrEqual(29);
    expect(t.u32(0)).toBe(1);
    expect(t.u64(3072)).toBe(BigInt(77));
    expect(t.view().getUint16(3072 + 8, true)).toBe(ERRNO.SUCCESS);
    expect(t.view().getUint8(3072 + 10)).toBe(0);
  });

  test("poll_oneoff honours an absolute deadline and answers fd subscriptions at once", () => {
    const t = setup();
    const sub = 2048;
    const deadline =
      BigInt(Date.now()) * BigInt(1_000_000) + BigInt(20_000_000);
    t.view().setBigUint64(sub, BigInt(1), true);
    t.view().setUint8(sub + 8, 0);
    t.view().setUint32(sub + 16, 0, true); // realtime
    t.view().setBigUint64(sub + 24, deadline, true);
    t.view().setUint16(sub + 40, 1, true); // abstime
    t.imports.poll_oneoff(sub, 3072, 1, 0);
    expect(BigInt(Date.now() + 1) * BigInt(1_000_000) >= deadline).toBe(true);

    t.view().setBigUint64(sub, BigInt(9), true);
    t.view().setUint8(sub + 8, 1); // fd_read
    const started = performance.now();
    t.imports.poll_oneoff(sub, 3072, 1, 0);
    expect(performance.now() - started).toBeLessThan(20);
    expect(t.u32(0)).toBe(1);
    expect(t.u64(3072)).toBe(BigInt(9));
    expect(t.view().getUint8(3072 + 10)).toBe(1);
    expect(t.imports.poll_oneoff(sub, 3072, 0, 0)).toBe(ERRNO.INVAL);
  });

  test("a stop cell sets the monotonic clock far ahead and ends a sleep", () => {
    const stop = new Int32Array(new SharedArrayBuffer(4));
    const t = setup({ stop });
    const time = (clock: number) => {
      t.imports.clock_time_get(clock, BigInt(1), 0);
      return t.u64(0);
    };
    const year = BigInt(365 * 86_400) * BigInt(1_000_000_000);
    const real = time(0);
    const early = time(1);
    Atomics.store(stop, 0, 1);
    const month = BigInt(31 * 86_400) * BigInt(1_000_000_000);
    const stopped = time(1);
    expect(stopped - early > month).toBe(true);
    expect(time(0) - real < month).toBe(true);
    // an engine that starts only now passes its time limit too
    expect(time(1) - stopped > month).toBe(true);
    for (let i = 0; i < 2000; i++) time(1);
    expect(time(1) < BigInt(2) ** BigInt(63)).toBe(true);

    const sub = 2048;
    t.view().setUint8(sub + 8, 0); // clock
    t.view().setUint32(sub + 16, 0, true); // realtime
    t.view().setBigUint64(sub + 24, year, true);
    t.view().setUint16(sub + 40, 0, true);
    expect(t.imports.poll_oneoff(sub, 3072, 1, 0)).toBe(ERRNO.SUCCESS);
    expect(t.u32(0)).toBe(1);
  });

  test("random_get fills the buffer", () => {
    const t = setup();
    expect(t.imports.random_get(4096, 256)).toBe(ERRNO.SUCCESS);
    const filled = new Uint8Array(t.view().buffer, 4096, 256);
    expect(filled.some((b) => b !== 0)).toBe(true);
  });

  test("proc_exit ends the run with its code", () => {
    const t = setup();
    try {
      t.imports.proc_exit(3);
      throw new Error("proc_exit returned");
    } catch (error) {
      expect(error).toBeInstanceOf(WasiExit);
      expect((error as WasiExit).code).toBe(3);
    }
  });
});

describe("the preopened directory", () => {
  test("is fd 3 under its guest path", () => {
    const t = setup();
    expect(t.imports.fd_prestat_get(3, 0)).toBe(ERRNO.SUCCESS);
    expect(t.view().getUint8(0)).toBe(0);
    expect(t.u32(4)).toBe("/tmp/guest".length);
    t.imports.fd_prestat_dir_name(3, 64, 10);
    expect(t.text(64, 10)).toBe("/tmp/guest");
    expect(t.imports.fd_prestat_get(4, 0)).toBe(8); // BADF
  });

  test("starts with files in directories and gives back the ones it ends with", () => {
    const t = setup({
      preopen: {
        path: "/host",
        files: {
          "a/b/ü.txt": encoder.encode("deep"),
          "a/top.txt": encoder.encode("top"),
          "empty/": new Uint8Array(0),
        },
      },
    });
    const { errno, fd } = t.open("a/b/ü.txt");
    expect(errno).toBe(ERRNO.SUCCESS);
    const [iov, buf] = t.readBuffer(32);
    t.imports.fd_read(fd, iov, 1, 0);
    expect(t.text(buf, t.u32(0))).toBe("deep");
    expect(t.open("empty", OFLAGS.DIRECTORY).errno).toBe(ERRNO.SUCCESS);
    expect(t.open("empty/new", OFLAGS.CREAT).errno).toBe(ERRNO.SUCCESS);
    expect(Object.keys(t.host.output().files).sort()).toEqual([
      "a/b/ü.txt",
      "a/top.txt",
      "empty/new",
    ]);
  });

  test("path_open reads a given file and creates, appends and truncates others", () => {
    const t = setup();
    const input = t.open("inline-test.js");
    expect(input.errno).toBe(ERRNO.SUCCESS);
    const [iov, buf] = t.readBuffer(32);
    t.imports.fd_read(input.fd, iov, 1, 0);
    expect(t.text(buf, t.u32(0))).toBe("test()");

    expect(t.open("results.json").errno).toBe(ERRNO.NOENT);
    const created = t.open("results.json", OFLAGS.CREAT);
    expect(created.errno).toBe(ERRNO.SUCCESS);
    const [w, n] = t.iovs('{"ok":', "true}");
    t.imports.fd_write(created.fd, w, n, 0);
    t.imports.fd_close(created.fd);
    expect(decoder.decode(t.host.output().files["results.json"])).toBe(
      '{"ok":true}',
    );

    expect(t.open("results.json", OFLAGS.CREAT | OFLAGS.EXCL).errno).toBe(
      ERRNO.EXIST,
    );
    const appended = t.open("results.json", 0, 1);
    const [a, an] = t.iovs("!");
    t.imports.fd_write(appended.fd, a, an, 0);
    expect(decoder.decode(t.host.output().files["results.json"])).toBe(
      '{"ok":true}!',
    );

    const truncated = t.open("results.json", OFLAGS.TRUNC);
    t.imports.fd_filestat_get(truncated.fd, 0);
    expect(t.u64(32)).toBe(BigInt(0));
    expect(t.host.output().files["results.json"]).toHaveLength(0);
  });

  test("fd_fdstat_set_flags sets a file's append flag", () => {
    const t = setup();
    const file = t.open("log.txt", OFLAGS.CREAT);
    const [w, n] = t.iovs("ab");
    t.imports.fd_write(file.fd, w, n, 0);
    expect(t.imports.fd_fdstat_set_flags(file.fd, 1)).toBe(ERRNO.SUCCESS);
    t.imports.fd_fdstat_get(file.fd, 0);
    expect(t.view().getUint16(2, true)).toBe(1);
    t.imports.fd_seek(file.fd, BigInt(0), 0, 8);
    const [c, cn] = t.iovs("c");
    t.imports.fd_write(file.fd, c, cn, 0);
    expect(decoder.decode(t.host.output().files["log.txt"])).toBe("abc");
    expect(t.imports.fd_fdstat_set_flags(file.fd, 0)).toBe(ERRNO.SUCCESS);
    t.imports.fd_fdstat_get(file.fd, 0);
    expect(t.view().getUint16(2, true)).toBe(0);
    expect(t.imports.fd_fdstat_set_flags(3, 1)).toBe(ERRNO.INVAL);
    expect(t.imports.fd_fdstat_set_flags(99, 0)).toBe(8); // BADF
  });

  test("a file may not grow past its limit", () => {
    const t = setup();
    const { fd } = t.open("big", OFLAGS.CREAT);
    const [iov, count] = t.iovs("x".repeat(65));
    expect(t.imports.fd_write(fd, iov, count, 0)).toBe(ERRNO.NOSPC);
    expect(t.imports.fd_filestat_set_size(fd, BigInt(65))).toBe(ERRNO.NOSPC);
    expect(t.imports.fd_filestat_set_size(fd, BigInt(4))).toBe(ERRNO.SUCCESS);
    expect(t.host.output().files.big).toEqual(new Uint8Array(4));
  });

  test("a write past the end after O_TRUNC reads back zeros, not the old bytes", () => {
    const t = setup();
    const first = t.open("secret", OFLAGS.CREAT);
    const [w, n] = t.iovs("SECRETDATA!");
    t.imports.fd_write(first.fd, w, n, 0);
    const again = t.open("secret", OFLAGS.TRUNC);
    t.imports.fd_seek(again.fd, BigInt(5), 0, 0);
    const [x, xn] = t.iovs("x");
    t.imports.fd_write(again.fd, x, xn, 0);
    expect(t.host.output().files.secret).toEqual(
      new Uint8Array([0, 0, 0, 0, 0, 0x78]),
    );
  });

  test("a write past the end after shrinking the file reads back zeros", () => {
    const t = setup();
    const { fd } = t.open("secret", OFLAGS.CREAT);
    const [w, n] = t.iovs("SECRETDATA!");
    t.imports.fd_write(fd, w, n, 0);
    t.imports.fd_filestat_set_size(fd, BigInt(2));
    t.imports.fd_seek(fd, BigInt(5), 0, 0);
    const [x, xn] = t.iovs("x");
    t.imports.fd_write(fd, x, xn, 0);
    expect(decoder.decode(t.host.output().files.secret)).toBe(
      "SE\u0000\u0000\u0000x",
    );
  });

  test("a size of 2^63 or more is refused", () => {
    const t = setup();
    const { fd } = t.open("f", OFLAGS.CREAT);
    expect(t.imports.fd_filestat_set_size(fd, BigInt("-1"))).toBe(ERRNO.INVAL);
  });

  test("fd_seek and fd_tell move within a file", () => {
    const t = setup();
    const { fd } = t.open("inline-test.js");
    expect(t.imports.fd_seek(fd, BigInt(0), 2, 0)).toBe(ERRNO.SUCCESS);
    expect(t.u64(0)).toBe(BigInt(6));
    t.imports.fd_seek(fd, BigInt(-2), 1, 0);
    t.imports.fd_tell(fd, 8);
    expect(t.u64(8)).toBe(BigInt(4));
    expect(t.imports.fd_seek(fd, BigInt(-10), 0, 0)).toBe(ERRNO.INVAL);
    expect(t.imports.fd_seek(1, BigInt(0), 0, 0)).toBe(70); // SPIPE
  });

  test("fd_readdir lists the directory and resumes from a cookie", () => {
    const t = setup();
    t.open("b.txt", OFLAGS.CREAT);
    const buf = 4096;
    expect(t.imports.fd_readdir(3, buf, 512, BigInt(0), 0)).toBe(ERRNO.SUCCESS);
    const used = t.u32(0);
    const names: string[] = [];
    const types: number[] = [];
    let at = buf;
    let lastCookie = BigInt(0);
    while (at < buf + used) {
      lastCookie = t.u64(at);
      const len = t.u32(at + 16);
      types.push(t.view().getUint8(at + 20));
      names.push(t.text(at + 24, len));
      at += 24 + len;
    }
    expect(names).toEqual([".", "..", "inline-test.js", "b.txt"]);
    expect(types).toEqual([3, 3, 4, 4]);
    expect(lastCookie).toBe(BigInt(4));

    // A buffer too small for the next entry comes back full.
    t.imports.fd_readdir(3, buf, 30, BigInt(0), 0);
    expect(t.u32(0)).toBe(30);
    t.imports.fd_readdir(3, buf, 512, BigInt(3), 0);
    expect(t.text(buf + 24, t.u32(buf + 16))).toBe("b.txt");
  });

  test("paths stay inside the directory", () => {
    const t = setup();
    const stat = (path: string) => {
      const [p, l] = t.put(path);
      return t.imports.path_filestat_get(3, 0, p, l, 0);
    };
    expect(stat("inline-test.js")).toBe(ERRNO.SUCCESS);
    expect(t.view().getUint8(16)).toBe(4);
    expect(t.u64(32)).toBe(BigInt(6));
    expect(stat(".")).toBe(ERRNO.SUCCESS);
    expect(t.view().getUint8(16)).toBe(3);
    expect(stat("missing")).toBe(ERRNO.NOENT);
    expect(stat("../etc/passwd")).toBe(ERRNO.NOTCAPABLE);
    expect(stat("/etc/passwd")).toBe(ERRNO.NOTCAPABLE);
    expect(stat("")).toBe(ERRNO.INVAL);
    expect(stat("inline-test.js/x")).toBe(ERRNO.NOTDIR);
  });

  test("directories, renames and unlinks", () => {
    const t = setup();
    const call = (
      fn: (fd: number, ptr: number, len: number) => number,
      path: string,
    ) => {
      const [p, l] = t.put(path);
      return fn(3, p, l);
    };
    expect(call(t.imports.path_create_directory, "d")).toBe(ERRNO.SUCCESS);
    expect(call(t.imports.path_create_directory, "d")).toBe(ERRNO.EXIST);
    expect(t.open("d/f", OFLAGS.CREAT).errno).toBe(ERRNO.SUCCESS);
    expect(t.open("d", OFLAGS.DIRECTORY).errno).toBe(ERRNO.SUCCESS);
    expect(t.open("inline-test.js", OFLAGS.DIRECTORY).errno).toBe(ERRNO.NOTDIR);
    expect(call(t.imports.path_remove_directory, "d")).toBe(ERRNO.NOTEMPTY);
    const [dir, dirLen] = t.put("d");
    const [inner, innerLen] = t.put("d/e");
    expect(t.imports.path_rename(3, dir, dirLen, 3, inner, innerLen)).toBe(
      ERRNO.INVAL,
    );

    const [from, fromLen] = t.put("d/f");
    const [to, toLen] = t.put("g");
    expect(t.imports.path_rename(3, from, fromLen, 3, to, toLen)).toBe(
      ERRNO.SUCCESS,
    );
    expect(call(t.imports.path_remove_directory, "d")).toBe(ERRNO.SUCCESS);
    expect(call(t.imports.path_readlink, "g")).toBe(ERRNO.INVAL);
    expect(call(t.imports.path_unlink_file, "g")).toBe(ERRNO.SUCCESS);
    expect(call(t.imports.path_unlink_file, "g")).toBe(ERRNO.NOENT);
    expect(Object.keys(t.host.output().files)).toEqual(["inline-test.js"]);
    expect(t.imports.fd_filestat_set_times(3)).toBe(ERRNO.SUCCESS);
    const [p, l] = t.put("inline-test.js");
    expect(t.imports.path_filestat_set_times(3, 0, p, l)).toBe(ERRNO.SUCCESS);
  });
});

describe("the fetch device", () => {
  /** A host offering the device, whose handler echoes each request back
   *  with a prefix and records it. */
  function deviceSetup() {
    const requests: string[] = [];
    const t = setup({
      fetchDevice: (request) => {
        requests.push(decoder.decode(request));
        return encoder.encode(`answer to ${decoder.decode(request)}`);
      },
    });
    const openDevice = (path: string, oflags = 0) => {
      const [p, l] = t.put(path);
      const errno = t.imports.path_open(
        4,
        0,
        p,
        l,
        oflags,
        BigInt(0),
        BigInt(0),
        0,
        16,
      );
      return { errno, fd: t.u32(16) };
    };
    return { ...t, requests, openDevice };
  }

  test("is /.goccia, preopened after the caller's directory, holding the file fetch", () => {
    const t = deviceSetup();
    expect(t.imports.fd_prestat_get(4, 0)).toBe(ERRNO.SUCCESS);
    expect(t.u32(4)).toBe("/.goccia".length);
    t.imports.fd_prestat_dir_name(4, 64, 8);
    expect(t.text(64, 8)).toBe("/.goccia");
    expect(t.imports.fd_prestat_get(5, 0)).toBe(8); // BADF
    const [p, l] = t.put("fetch");
    expect(t.imports.path_filestat_get(4, 0, p, l, 128)).toBe(ERRNO.SUCCESS);
    expect(t.view().getUint8(128 + 16)).toBe(4); // a regular file
  });

  test("each opening is one exchange: the first read performs what was written", () => {
    const t = deviceSetup();
    const device = t.openDevice("fetch");
    expect(device.errno).toBe(ERRNO.SUCCESS);
    const [w, n] = t.iovs('{"url":', '"x"}');
    expect(t.imports.fd_write(device.fd, w, n, 0)).toBe(ERRNO.SUCCESS);
    expect(t.requests).toEqual([]);

    const [first, firstBuf] = t.readBuffer(10);
    expect(t.imports.fd_read(device.fd, first, 1, 0)).toBe(ERRNO.SUCCESS);
    expect(t.text(firstBuf, t.u32(0))).toBe("answer to ");
    const [rest, restBuf] = t.readBuffer(64);
    t.imports.fd_read(device.fd, rest, 1, 0);
    expect(t.text(restBuf, t.u32(0))).toBe('{"url":"x"}');
    t.imports.fd_read(device.fd, rest, 1, 0);
    expect(t.u32(0)).toBe(0); // end of file
    expect(t.requests).toEqual(['{"url":"x"}']);

    // A request written after the answer is refused; seeking is not offered.
    expect(t.imports.fd_write(device.fd, w, n, 0)).toBe(8); // BADF
    expect(t.imports.fd_seek(device.fd, BigInt(0), 0, 0)).toBe(70); // SPIPE
    expect(t.imports.fd_close(device.fd)).toBe(ERRNO.SUCCESS);

    const again = t.openDevice("fetch");
    t.imports.fd_write(again.fd, w, n, 0);
    t.imports.fd_read(again.fd, rest, 1, 0);
    expect(t.requests).toHaveLength(2);
  });

  test("its directory takes no new files, renames or removals", () => {
    const t = deviceSetup();
    expect(t.openDevice("other", OFLAGS.CREAT).errno).toBe(ERRNO.NOTCAPABLE);
    const [p, l] = t.put("fetch");
    expect(t.imports.path_unlink_file(4, p, l)).toBe(ERRNO.NOTCAPABLE);
    const [d, dl] = t.put("dir");
    expect(t.imports.path_create_directory(4, d, dl)).toBe(ERRNO.NOTCAPABLE);
    const [to, tl] = t.put("moved");
    expect(t.imports.path_rename(4, p, l, 3, to, tl)).toBe(ERRNO.NOTCAPABLE);
    expect(t.openDevice("fetch").errno).toBe(ERRNO.SUCCESS);
  });

  test("is not offered without a handler", () => {
    const t = setup();
    expect(t.imports.fd_prestat_get(4, 0)).toBe(8); // BADF
  });
});

describe("ICU's data directory", () => {
  /** A host offering ICU's data, whose loader counts its calls. */
  function icuSetup(data: Uint8Array | null, withDevice = false) {
    let loads = 0;
    const t = setup({
      icuData: {
        name: "icudt79l.dat",
        load: () => {
          loads++;
          return data;
        },
      },
      ...(withDevice ? { fetchDevice: () => new Uint8Array(0) } : {}),
    });
    const at = (fd: number, path: string, oflags = 0) => {
      const [p, l] = t.put(path);
      const errno = t.imports.path_open(
        fd,
        0,
        p,
        l,
        oflags,
        BigInt(0),
        BigInt(0),
        0,
        16,
      );
      return { errno, fd: t.u32(16) };
    };
    return { t, at, loads: () => loads };
  }

  test("is preopened at /.goccia/icu after the run's directory, before the fetch device's", () => {
    const { t } = icuSetup(new Uint8Array([1]), true);
    expect(t.imports.fd_prestat_get(4, 0)).toBe(ERRNO.SUCCESS);
    expect(t.u32(4)).toBe("/.goccia/icu".length);
    t.imports.fd_prestat_dir_name(4, 64, 12);
    expect(t.text(64, 12)).toBe("/.goccia/icu");
    t.imports.fd_prestat_get(5, 0);
    t.imports.fd_prestat_dir_name(5, 64, t.u32(4));
    expect(t.text(64, t.u32(4))).toBe("/.goccia");
  });

  test("loads the file when the module first opens it, then reads it like any other", () => {
    const { t, at, loads } = icuSetup(new Uint8Array([10, 20, 30, 40]));
    expect(loads()).toBe(0);
    const file = at(4, "icudt79l.dat");
    expect(file.errno).toBe(ERRNO.SUCCESS);
    expect(loads()).toBe(1);
    t.imports.fd_filestat_get(file.fd, 0);
    expect(t.u64(32)).toBe(BigInt(4));
    t.imports.fd_seek(file.fd, BigInt(1), 0, 8);
    const [iov, buf] = t.readBuffer(8);
    t.imports.fd_read(file.fd, iov, 1, 0);
    expect(t.u32(0)).toBe(3);
    expect(new Uint8Array(t.view().buffer, buf, 3)).toEqual(
      new Uint8Array([20, 30, 40]),
    );
    expect(at(4, "icudt79l.dat").errno).toBe(ERRNO.SUCCESS);
    expect(loads()).toBe(1);
  });

  test("nothing can be added to it, and a file the loader cannot give is not there", () => {
    const offered = icuSetup(new Uint8Array([1]));
    expect(offered.at(4, "other.dat", OFLAGS.CREAT).errno).toBe(
      ERRNO.NOTCAPABLE,
    );
    const missing = icuSetup(null);
    expect(missing.at(4, "icudt79l.dat").errno).toBe(ERRNO.NOENT);
    expect(missing.at(4, "icudt79l.dat").errno).toBe(ERRNO.NOENT);
    expect(missing.loads()).toBe(1);
  });

  test("the time the loader takes is the host's: the monotonic clock leaves it out", () => {
    const waits: boolean[] = [];
    const t = setup({
      icuData: {
        name: "icudt79l.dat",
        load: () => {
          const until = performance.now() + 200;
          while (performance.now() < until) {}
          return new Uint8Array([1]);
        },
      },
      onHostWait: (waiting) => waits.push(waiting),
    });
    t.imports.clock_time_get(1, BigInt(0), 0);
    const before = t.u64(0);
    const [p, l] = t.put("icudt79l.dat");
    t.imports.path_open(4, 0, p, l, 0, BigInt(0), BigInt(0), 0, 16);
    t.imports.clock_time_get(1, BigInt(0), 0);
    expect(t.u64(0) - before).toBeLessThan(BigInt(100_000_000));
    expect(waits).toEqual([true, false]);
  });

  test("a write to the open file never reaches the loader's bytes", () => {
    const data = new Uint8Array([1, 2]);
    const { t, at } = icuSetup(data);
    const file = at(4, "icudt79l.dat");
    const [w, n] = t.iovs("x");
    t.imports.fd_write(file.fd, w, n, 0);
    expect(data).toEqual(new Uint8Array([1, 2]));
  });
});
