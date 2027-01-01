/**
 * Requests and WebSockets for a server that the Examples page replays: they
 * become the bytes a browser would send, and the server's bytes become an
 * answer or a message. Each event is `{ connection, bytes }`, with the bytes in
 * Base64, or null when that side has closed the connection. One of ours also
 * has `after`: how much the server had said when it was sent.
 */

import type { ShownExample } from "@/lib/example-folders";
import {
  type Execute,
  type Files,
  type Printed,
  Replay,
  replayOnce,
} from "@/lib/example-run";

type SocketEvent = { connection: number; bytes: string | null };

const isSocketEvent = (message: unknown): message is SocketEvent =>
  typeof message === "object" && message !== null && "connection" in message;

export type HttpAnswer = {
  /** The first line and the headers, as the server wrote them. */
  head: string;
  type: string;
  body: string;
};

/** What the page does with a WebSocket's messages. */
export type SocketListener = {
  onOpen: () => void;
  onMessage: (text: string) => void;
  onClose: () => void;
};
export type OpenSocket = { send: (text: string) => void; close: () => void };

const HEAD_END = "\r\n\r\n";
const encoder = new TextEncoder();
const decoder = new TextDecoder();

const toBase64 = (bytes: Uint8Array) =>
  btoa(Array.from(bytes, (byte) => String.fromCharCode(byte)).join(""));
const fromBase64 = (text: string) =>
  Uint8Array.from(atob(text), (character) => character.charCodeAt(0));

function concat(parts: readonly Uint8Array[]): Uint8Array {
  const whole = new Uint8Array(parts.reduce((sum, one) => sum + one.length, 0));
  let position = 0;
  for (const part of parts) {
    whole.set(part, position);
    position += part.length;
  }
  return whole;
}

/** The head of an answer and the bytes after it, or null when it is not all
 *  there. */
function readHead(
  bytes: Uint8Array,
): { head: string; rest: Uint8Array } | null {
  // One character for each byte, so that a position in one is one in the other.
  const text = Array.from(bytes, (byte) => String.fromCharCode(byte)).join("");
  const end = text.indexOf(HEAD_END);
  if (end < 0) return null;
  return {
    head: decoder.decode(bytes.subarray(0, end)).replaceAll("\r\n", "\n"),
    rest: bytes.slice(end + HEAD_END.length),
  };
}

const headerOf = (head: string, name: string) =>
  head
    .split("\n")
    .find((line) => line.toLowerCase().startsWith(`${name}:`))
    ?.slice(name.length + 1)
    .trim();

const LAST_FRAME = 0x80;
const MASKED = 0x80;
const TEXT_FRAME = 1;
const CLOSE_FRAME = 8;

/** A message as a browser sends it. A client has to mask its frames, and a mask
 *  of zeros leaves the text as it is. */
function textFrame(text: string): Uint8Array {
  const data = encoder.encode(text);
  const size = data.length;
  const mask = [0, 0, 0, 0];
  if (size < 126)
    return Uint8Array.of(
      LAST_FRAME | TEXT_FRAME,
      MASKED | size,
      ...mask,
      ...data,
    );
  const header = new DataView(new ArrayBuffer(10));
  header.setUint8(0, LAST_FRAME | TEXT_FRAME);
  header.setUint8(1, MASKED | 127);
  header.setBigUint64(2, BigInt(size));
  return concat([new Uint8Array(header.buffer), Uint8Array.from(mask), data]);
}

/** The first frame of a server, or null when it is not all there. */
function readFrame(bytes: Uint8Array) {
  if (bytes.length < 2) return null;
  const view = new DataView(bytes.buffer, bytes.byteOffset, bytes.length);
  const short = bytes[1] & 127;
  const start = short === 126 ? 4 : short === 127 ? 10 : 2;
  if (bytes.length < start) return null;
  const size =
    short === 126
      ? view.getUint16(2)
      : short === 127
        ? Number(view.getBigUint64(2))
        : short;
  const end = start + size;
  if (bytes.length < end) return null;
  return { opcode: bytes[0] & 15, data: bytes.slice(start, end), end };
}

/** What a connection does with all the server has sent on it so far. */
type Reader = (received: Uint8Array, isClosed: boolean) => void;

export class Connections {
  /** By connection, with the number of its first event. */
  private readonly readers = new Map<number, { since: number; read: Reader }>();
  private last = 0;
  private sent = 0;
  /** How many events of the server the visitor has seen. */
  private heard = 0;
  /** What no run has had yet. */
  private waiting: (SocketEvent & { after: number })[] = [];
  /** The server's address, as it prints it, for the Host header. */
  private host = "localhost";

  constructor(private readonly replay: Pick<Replay, "send">) {}

  /** Hands what a run on the first `seen` events told the page to the
   *  connections it is for. */
  receive({ lines, messages }: Printed, seen: number): void {
    this.host =
      lines.map(({ text }) => URL.parse(text)?.host).find(Boolean) ?? this.host;
    const sent = new Map<number, { parts: Uint8Array[]; isClosed: boolean }>();
    const said = messages.filter(isSocketEvent);
    this.heard = said.length;
    // The visitor sees the end of this run before the next one starts, so what
    // was sent meanwhile comes after all of it.
    this.waiting = this.waiting.slice(this.waiting.length - this.sent + seen);
    for (const event of this.waiting) event.after = this.heard;
    for (const { connection, bytes } of said) {
      const one = sent.get(connection) ?? { parts: [], isClosed: false };
      if (bytes === null) one.isClosed = true;
      else one.parts.push(fromBase64(bytes));
      sent.set(connection, one);
    }
    for (const [connection, { since, read }] of [...this.readers]) {
      if (since > seen) continue;
      const { parts, isClosed } = sent.get(connection) ?? {
        parts: [],
        isClosed: false,
      };
      read(concat(parts), isClosed);
    }
  }

  private open(first: string, read: Reader): number {
    const connection = ++this.last;
    this.readers.set(connection, { since: this.sent + 1, read });
    this.send(connection, encoder.encode(first));
    return connection;
  }

  private send(connection: number, bytes: Uint8Array | null): void {
    const event = {
      connection,
      bytes: bytes && toBase64(bytes),
      after: this.heard,
    };
    this.waiting.push(event);
    this.sent++;
    this.replay.send(event);
  }

  private head(method: string, path: string, headers: string[]): string {
    const lines = [`${method} ${path} HTTP/1.1`, `Host: ${this.host}`];
    return [...lines, ...headers].join("\r\n") + HEAD_END;
  }

  /** Sends a request on a connection of its own. */
  request(method: string, path: string, body = ""): Promise<HttpAnswer> {
    const head = this.head(method, path, [
      "Connection: close",
      // What a form and `curl -d` send.
      ...(method === "POST"
        ? [
            "Content-Type: application/x-www-form-urlencoded",
            `Content-Length: ${encoder.encode(body).length}`,
          ]
        : []),
    ]);
    const { promise, resolve, reject } = Promise.withResolvers<HttpAnswer>();
    // The run that has the request waits for all that the server does, so an
    // answer that is not there after it does not come.
    let connection = 0;
    connection = this.open(head + body, (received) => {
      this.readers.delete(connection);
      const answer = readHead(received);
      if (!answer) return reject(new Error("the server did not answer"));
      const size = Number(headerOf(answer.head, "content-length") ?? 0);
      if (answer.rest.length < size)
        return reject(new Error("the server sent only a part of its answer"));
      resolve({
        head: answer.head,
        type: headerOf(answer.head, "content-type") ?? "",
        body: decoder.decode(answer.rest),
      });
    });
    return promise;
  }

  /** Opens a WebSocket. */
  socket(path: string, listener: SocketListener): OpenSocket {
    /** How many bytes of the server have been read. */
    let read = 0;
    let isOpen = false;
    const end = () => {
      this.readers.delete(connection);
      listener.onClose();
    };
    const connection = this.open(
      this.head("GET", path, [
        "Connection: Upgrade",
        "Upgrade: websocket",
        "Sec-WebSocket-Version: 13",
        "Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==",
      ]),
      (received, isClosed) => {
        if (!isOpen) {
          const answer = readHead(received);
          if (!answer?.head.startsWith("HTTP/1.1 101")) return end();
          read = received.length - answer.rest.length;
          isOpen = true;
          listener.onOpen();
        }
        let frame = readFrame(received.subarray(read));
        while (frame) {
          read += frame.end;
          if (frame.opcode === CLOSE_FRAME) return end();
          if (frame.opcode === TEXT_FRAME)
            listener.onMessage(decoder.decode(frame.data));
          frame = readFrame(received.subarray(read));
        }
        if (isClosed) end();
      },
    );
    return {
      send: (text) => this.send(connection, textFrame(text)),
      close: () => {
        if (!this.readers.has(connection)) return;
        this.send(connection, null);
        end();
      },
    };
  }
}

/** A program that the page replays, and the way to its connections. */
export type Served = { replay: Replay; connections: Connections };

/** Starts an example's first program, which waits for events. */
export function serve(
  example: Pick<ShownExample, "runs">,
  files: Files,
  execute: Execute,
  onPrinted: (printed: Printed) => void,
  onFailed: (error: unknown) => void,
): Served {
  const replay = new Replay(
    (events) => replayOnce(example, files, events, execute),
    (printed, seen) => {
      onPrinted(printed);
      connections.receive(printed, seen);
    },
    onFailed,
  );
  const connections = new Connections(replay);
  return { replay, connections };
}
