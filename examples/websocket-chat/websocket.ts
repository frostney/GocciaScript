// The server's side of a WebSocket (RFC 6455): `for await (const text of upgrade(request, socket))`.
const isMac = Goccia.build.os === "darwin";
const crypto = FFI.open(isMac ? "/usr/lib/libSystem.B.dylib" : "libcrypto.so.3");
const digest = crypto.bind(isMac ? "CC_SHA1" : "SHA1", { args: ["utf8string", "u64", "pointer"], returns: "pointer" });
const sha1 = (text: string) => {
  const hash = new Uint8Array(20);
  digest(text, text.length, hash);
  return hash.toBase64();
};

const HANDSHAKE = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11";
const LAST = 0x80;
const OPCODE = { more: 0, text: 1, close: 8, ping: 9, pong: 10 };

const concat = (...parts) => {
  const whole = new Uint8Array(parts.reduce((size, part) => size + part.length, 0));
  let position = 0;
  for (const part of parts) {
    whole.set(part, position);
    position += part.length;
  }
  return whole;
};

// A frame: what it is, its length in one, three or nine bytes, and the data.
const frame = (opcode: number, data) => {
  const size = data.length;
  if (size < 126) return concat([LAST | opcode, size], data);

  const header = new DataView(new ArrayBuffer(size < 65536 ? 4 : 10));
  header.setUint8(0, LAST | opcode);
  header.setUint8(1, size < 65536 ? 126 : 127);
  if (size < 65536) header.setUint16(2, size);
  else header.setBigUint64(2, BigInt(size));
  return concat(new Uint8Array(header.buffer), data);
};

// The first frame in `input`, or null when more has to come. A client masks its data with four bytes.
const readFrame = (input: Uint8Array) => {
  if (input.length < 2) return null;
  const view = new DataView(input.buffer, input.byteOffset, input.length);
  const short = input[1] & 127;
  const maskStart = { 126: 4, 127: 10 }[short] ?? 2;
  if (input.length < maskStart + 4) return null;

  const size = match (short) {
    126: view.getUint16(2);
    127: Number(view.getBigUint64(2));
    default: short;
  };
  const start = maskStart + 4;
  if (input.length < start + size) return null;

  const mask = input.slice(maskStart, start);
  return {
    isLast: input[0] >= LAST,
    opcode: input[0] & 15,
    data: input.slice(start, start + size).map((byte, index) => byte ^ mask[index % 4]),
    end: start + size,
  };
};

class WebSocketConnection {
  #socket;
  constructor(socket) {
    this.#socket = socket;
  }
  send(text: string) {
    this.#socket.write(frame(OPCODE.text, new TextEncoder().encode(text)));
  }
  async *[Symbol.asyncIterator]() {
    let input = new Uint8Array(0);
    let message = new Uint8Array(0);
    for await (const chunk of this.#socket) {
      input = concat(input, chunk);
      let next;
      while ((next = readFrame(input))) {
        const { isLast, opcode, data, end } = next;
        input = input.slice(end);
        if (opcode === OPCODE.close) {
          this.#socket.write(frame(OPCODE.close, data));
          this.#socket.close();
          return;
        }
        if (opcode === OPCODE.ping) this.#socket.write(frame(OPCODE.pong, data));
        if (opcode !== OPCODE.text && opcode !== OPCODE.more) continue;
        message = concat(message, data);
        if (!isLast) continue;
        yield new TextDecoder().decode(message);
        message = new Uint8Array(0);
      }
    }
    this.#socket.close();
  }
}

export const upgrade = (request, socket) => {
  const key = request.headers.get("sec-websocket-key");
  socket.write([
    "HTTP/1.1 101 Switching Protocols",
    "upgrade: websocket",
    "connection: Upgrade",
    `sec-websocket-accept: ${sha1(key + HANDSHAKE)}`,
  ].join("\r\n") + "\r\n\r\n");
  return new WebSocketConnection(socket);
};
