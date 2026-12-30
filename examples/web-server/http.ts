// HTTP/1.1 over tcp.ts, for a handler that takes a Request and gives a Response.
import { listen } from "./tcp.ts";

const HEAD_END = "\r\n\r\n";
const toText = (bytes: Uint8Array) => String.fromCharCode(...bytes);
const toBytes = (text: string) => Uint8Array.from(text, (character) => character.charCodeAt(0));

// The engine has Response, and no Request: this is one, with the same methods to read the body.
globalThis.Request ??= class Request extends Response {
  constructor(url, { method = "GET", headers, body } = {}) {
    super(body);
    Object.defineProperties(this, {
      url: { value: String(url) },
      method: { value: method },
      headers: { value: new Headers(headers) },
    });
  }
};

// The first request in `input`, one character for each byte, or null when more has to come.
const readRequest = (input: string) => {
  const headEnd = input.indexOf(HEAD_END);
  if (headEnd < 0) return null;

  const [start, ...lines] = input.slice(0, headEnd).split("\r\n");
  const [method, path] = start.split(" ");
  const headers = new Headers(lines.map((line) => {
    const colon = line.indexOf(":");
    return [line.slice(0, colon), line.slice(colon + 1).trim()];
  }));

  const bodyStart = headEnd + HEAD_END.length;
  const length = headers.get("content-length") ?? "0";
  if (!/^\d+$/.test(length)) throw new Error(`"${length}" is not a Content-Length`);
  const end = bodyStart + Number(length);
  if (input.length < end) return null;

  const body = toBytes(input.slice(bodyStart, end));
  return { request: new Request(`http://${headers.get("host")}${path}`, { method, headers, body }), end };
};

const writeResponse = async (socket, response) => {
  const body = await response.bytes();
  const headers = new Headers(response.headers);
  // An answer of fetch still has these, and its body is no longer sent that way.
  for (const name of ["connection", "content-encoding", "transfer-encoding"]) headers.delete(name);
  headers.set("content-length", body.length);
  socket.write([
    `HTTP/1.1 ${response.status} ${response.statusText}`,
    ...[...headers].map(([name, value]) => `${name}: ${value}`),
  ].join("\r\n") + HEAD_END);
  socket.write(body);
};

const answer = async (socket, handler) => {
  let input = "";
  for await (const chunk of socket) {
    input += toText(chunk);
    let next;
    while ((next = readRequest(input))) {
      input = input.slice(next.end);
      const response = await Promise.try(handler, next.request, socket)
        .catch((error) => new Response(`${error}\n`, { status: 500 }));
      if (!response) return; // The handler keeps the socket, as a WebSocket does.
      await writeResponse(socket, response);
      if (next.request.headers.get("connection")?.toLowerCase() === "close") return socket.close();
    }
  }
  socket.close();
};

export const serve = async (port: number, handler) => {
  for await (const socket of listen(port)) {
    answer(socket, handler).catch((error) => {
      console.error(error.message); // Not a request this server can read.
      socket.close();
    });
  }
};
