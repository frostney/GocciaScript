// TCP from the system's own library: `for await (const socket of listen(8787))`.
const { os, arch } = Goccia.build;
const isWindows = os === "windows";
const isMac = os === "darwin";

const library = FFI.open(isWindows ? "ws2_32.dll" : isMac ? "/usr/lib/libSystem.B.dylib" : "libc.so.6");
const bind = (name: string, args: string[], returns = "i32") => library.bind(name, { args, returns });

// Windows has names of its own for some of it, and a socket as wide as a pointer, which may be a BigInt.
const is32Bit = arch === "x86";
const handle = !isWindows ? "i32" : is32Bit ? "u32" : "u64";
const size = isWindows ? "i32" : is32Bit ? "u32" : "u64";
const c = {
  socket: bind("socket", ["i32", "i32", "i32"], handle),
  setsockopt: bind("setsockopt", [handle, "i32", "i32", "pointer", "i32"]),
  bind: bind("bind", [handle, "pointer", "i32"]),
  listen: bind("listen", [handle, "i32"]),
  accept: bind("accept", [handle, "pointer", "pointer"], handle),
  recv: bind("recv", [handle, "pointer", size, "i32"]),
  send: bind("send", [handle, "pointer", size, "i32"]),
  poll: bind(isWindows ? "WSAPoll" : "poll", ["pointer", isMac || isWindows ? "u32" : size, "i32"]),
  close: bind(isWindows ? "closesocket" : "close", [handle]),
};
const [AF_INET, SOCK_STREAM] = [2, 1];
const POLLIN = isWindows ? 0x300 : 1;

if (isWindows) {
  bind("WSAStartup", ["u16", "pointer"])(0x202, new Uint8Array(512));
} else {
  // A client that hangs up must not end the program.
  const [SIGPIPE, SIG_IGN] = [13, 1];
  bind("signal", ["i32", size])(SIGPIPE, SIG_IGN);
}

// What poll() takes for each socket: the socket, two bytes to ask for, and two for the answer.
const wide = handle === "u64";
const entrySize = wide ? 16 : 8;
const poll = (sockets: number[], timeout: number) => {
  const entries = new DataView(new ArrayBuffer(sockets.length * entrySize));
  for (const [index, socket] of sockets.entries()) {
    entries.setUint32(index * entrySize, socket, true);
    entries.setInt16(index * entrySize + (wide ? 8 : 4), POLLIN, true);
  }
  c.poll(entries.buffer, sockets.length, timeout);
  return sockets.filter((_, index) => entries.getInt16(index * entrySize + (wide ? 10 : 6), true) !== 0);
};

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
    for (const fd of poll([...waiting.keys()], isIdle ? -1 : 0)) {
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
  const server = Number(c.socket(AF_INET, SOCK_STREAM, 0));
  // Free the port at once when the program ends, as Windows does by itself.
  const [SOL_SOCKET, SO_REUSEADDR] = isMac ? [0xffff, 4] : [1, 2];
  if (!isWindows) c.setsockopt(server, SOL_SOCKET, SO_REUSEADDR, new Int32Array([1]), 4);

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
        yield new Socket(Number(c.accept(server, null, null)));
      }
    },
  };
};
