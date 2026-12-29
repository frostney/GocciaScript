// TCP from the C library: `for await (const socket of listen(8787))`.
const isMac = Goccia.build.os === "darwin";
const libc = FFI.open(isMac ? "/usr/lib/libSystem.B.dylib" : "libc.so.6");
const bind = (name: string, ...args: string[]) => libc.bind(name, { args, returns: "i32" });

const c = {
  socket: bind("socket", "i32", "i32", "i32"),
  setsockopt: bind("setsockopt", "i32", "i32", "i32", "pointer", "u32"),
  bind: bind("bind", "i32", "pointer", "u32"),
  listen: bind("listen", "i32", "i32"),
  accept: bind("accept", "i32", "pointer", "pointer"),
  recv: bind("recv", "i32", "pointer", "u64", "i32"),
  send: bind("send", "i32", "pointer", "u64", "i32"),
  poll: bind("poll", "pointer", "u64", "i32"),
  close: bind("close", "i32"),
  signal: bind("signal", "i32", "i64"),
};
const AF_INET = 2;
const SOCK_STREAM = 1;
const [SOL_SOCKET, SO_REUSEADDR] = isMac ? [0xffff, 4] : [1, 2];
const [SIGPIPE, SIG_IGN] = [13, 1];
const POLLIN = 1;

// A client that hangs up must not end the program.
c.signal(SIGPIPE, SIG_IGN);

const open = new Set<number>();
const waiting = new Map<number, () => void>();
const readable = (fd: number) => new Promise((resolve) => waiting.set(fd, resolve));

// Lets the engine do its other work: first the promises, then a millisecond for answers to fetch.
const cell = new Int32Array(new SharedArrayBuffer(4));
const otherWork = async () => {
  await fetch("data:,");
  await Atomics.waitAsync(cell, 0, 0, 1).value;
};

// Sleeps in poll() until a socket has something to read, or only looks while a request is being answered.
const loop = async () => {
  while (true) {
    await otherWork();
    const isIdle = waiting.size === open.size;
    const fds = [...waiting.keys()];
    const polled = Int32Array.from(fds.flatMap((fd) => [fd, POLLIN]));
    c.poll(polled, fds.length, isIdle ? -1 : 0);

    for (const [index, fd] of fds.entries()) {
      const events = polled[2 * index + 1] >> 16;
      if (events === 0) continue;
      const wake = waiting.get(fd);
      waiting.delete(fd);
      wake();
    }
  }
};

class Socket {
  static #chunk = new Uint8Array(65536);
  static #utf8 = new TextEncoder();
  #fd: number;

  constructor(fd: number) {
    this.#fd = fd;
    open.add(fd);
  }
  async *[Symbol.asyncIterator]() {
    while (open.has(this.#fd)) {
      await readable(this.#fd);
      const size = c.recv(this.#fd, Socket.#chunk, Socket.#chunk.length, 0);
      if (size <= 0) return;
      yield Socket.#chunk.slice(0, size);
    }
  }
  write(data: string | Uint8Array) {
    const bytes = typeof data === "string" ? Socket.#utf8.encode(data) : data;
    c.send(this.#fd, bytes, bytes.length, 0);
  }
  close() {
    if (open.delete(this.#fd)) c.close(this.#fd);
  }
}

// Listens on 127.0.0.1 only: put a server with HTTPS in front to serve others.
export const listen = (port: number) => {
  const server = c.socket(AF_INET, SOCK_STREAM, 0);
  c.setsockopt(server, SOL_SOCKET, SO_REUSEADDR, new Int32Array([1]), 4);

  const family = isMac ? [16, AF_INET] : [AF_INET, 0];
  const address = Uint8Array.from([...family, port >> 8, port & 255, 127, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0]);
  if (c.bind(server, address, address.length) !== 0) throw new Error(`Port ${port} is taken`);
  c.listen(server, 512);

  open.add(server);
  loop();
  return {
    async *[Symbol.asyncIterator]() {
      while (true) {
        await readable(server);
        yield new Socket(c.accept(server, null, null));
      }
    },
  };
};
