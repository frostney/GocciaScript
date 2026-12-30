// Takes the place of tcp.ts in a web page, which has no sockets. The page writes what every
// connection has sent so far to events.json, runs the program again, and reads its answers.
import events from "./events.json" with { type: "json" };

const tell = (connection: number, bytes: string | null) =>
  console.log(`@page ${JSON.stringify({ connection, bytes })}`);

// Things to come, one after another: `for await (const thing of queue)`. null is the last.
class Queue {
  #things = [];
  #wake = () => {};

  push(thing) {
    this.#things.push(thing);
    this.#wake();
  }
  async *[Symbol.asyncIterator]() {
    while (true) {
      while (this.#things.length > 0) {
        const thing = this.#things.shift();
        if (thing === null) return;
        yield thing;
      }
      await new Promise((resolve) => {
        this.#wake = resolve;
      });
    }
  }
}

class Socket extends Queue {
  static #utf8 = new TextEncoder();
  #connection: number;

  constructor(connection: number) {
    super();
    this.#connection = connection;
  }
  write(data: string | Uint8Array) {
    const bytes = typeof data === "string" ? Socket.#utf8.encode(data) : data;
    if (bytes.length > 0) tell(this.#connection, bytes.toBase64());
  }
  close() {
    this.push(null);
    tell(this.#connection, null);
  }
}

// Lets the program finish with one event before it gets the next.
const cell = new Int32Array(new SharedArrayBuffer(4));
const settled = async () => {
  await fetch("data:,");
  await Atomics.waitAsync(cell, 0, 0, 1).value;
};

const replay = async (server: Queue) => {
  const sockets = new Map();
  for (const { connection, bytes } of events) {
    if (!sockets.has(connection)) {
      sockets.set(connection, new Socket(connection));
      server.push(sockets.get(connection));
    }
    sockets.get(connection).push(bytes === null ? null : Uint8Array.fromBase64(bytes));
    await settled();
  }
};

export const listen = () => {
  const server = new Queue();
  replay(server);
  return server;
};
