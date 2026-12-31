import { describe, expect, spyOn, test } from "bun:test";
import dns from "node:dns/promises";
import { EventEmitter } from "node:events";
import { readFileSync } from "node:fs";
import path from "node:path";
import {
  brotliCompressSync,
  deflateRawSync,
  deflateSync,
  gzipSync,
} from "node:zlib";
import { KILL_GRACE_MS } from "@/lib/engine-args";
import {
  createFetchDeviceExchange,
  createXhrFetchDevice,
  DEVICE_MESSAGES,
  decodeFetchDeviceAnswer,
  encodeFetchDeviceAnswer,
  encodeFetchDeviceRequest,
  FETCH_DEVICE_DEADLINE_SLACK_MS,
  type FetchDeviceRequest,
  parseFetchDeviceRequest,
} from "../../../packages/gocciascript/src/fetch-device";
import { MAX_REDIRECTS } from "../../../scripts/lib/fetch-device-codec.mjs";
import { onlyTo } from "../../../scripts/lib/fetch-device-net.mjs";
import {
  ACCEPTED_CONTENT_CODINGS_HTTP,
  ACCEPTED_CONTENT_CODINGS_HTTPS,
  answer as answerOnNode,
  CONTENT_CODINGS,
  MAXIMUM_CONTENT_CODINGS,
  perform as performNodeFetch,
} from "../../../scripts/lib/fetch-device-perform.mjs";
import { type StubRoute, stubXhr } from "./fetch-device-xhr";

const encoder = new TextEncoder();
const decoder = new TextDecoder();
const ALLOWED = ["jokes.example"];

function request(overrides: Partial<FetchDeviceRequest> = {}) {
  return encodeFetchDeviceRequest({
    version: 1,
    method: "GET",
    url: "https://jokes.example/",
    headers: [["accept", "application/json"]],
    redirect: "follow",
    timeoutMs: 6000,
    maxResponseBytes: 64,
    net: [{ allowAll: false, allow: ALLOWED, denyAll: false, deny: [] }],
    ...overrides,
  });
}

/** The answer line, parsed, and the body's text after it. */
function decode(answer: Uint8Array) {
  const { head, body } = decodeFetchDeviceAnswer(answer);
  return { head, body: decoder.decode(body) };
}

function device(routes: Record<string, StubRoute>) {
  const stub = stubXhr(routes);
  return {
    handle: createXhrFetchDevice({
      net: [onlyTo(ALLOWED)],
      XMLHttpRequest: stub.XMLHttpRequest,
    }),
    calls: stub.calls,
  };
}

describe("the answer's encoding", () => {
  test("a response is a JSON line, then exactly the body's bytes", () => {
    const answer = encodeFetchDeviceAnswer({
      ok: true,
      status: 200,
      statusText: "OK",
      url: "https://jokes.example/",
      redirected: false,
      headers: [["content-type", "text/plain"]],
      body: encoder.encode("line one\nline two"),
    });
    expect(decode(answer)).toEqual({
      head: {
        ok: true,
        status: 200,
        statusText: "OK",
        url: "https://jokes.example/",
        redirected: false,
        headers: [["content-type", "text/plain"]],
        bodyLength: 17,
      },
      body: "line one\nline two",
    });
  });

  test("a network error is one line, with its denied scope when there is one", () => {
    expect(
      decoder.decode(
        encodeFetchDeviceAnswer({
          ok: false,
          error: "no",
          deniedScope: "x.example",
        }),
      ),
    ).toBe('{"ok":false,"error":"no","deniedScope":"x.example"}\n');
    expect(
      decoder.decode(encodeFetchDeviceAnswer({ ok: false, error: "no" })),
    ).toBe('{"ok":false,"error":"no"}\n');
  });

  test("a request that breaks the contract is refused", () => {
    expect(() => parseFetchDeviceRequest(encoder.encode("{}"))).toThrow();
    expect(() =>
      parseFetchDeviceRequest(request({ redirect: "sideways" as "follow" })),
    ).toThrow();
    expect(() => parseFetchDeviceRequest(request({ version: 2 }))).toThrow();
    expect(() =>
      parseFetchDeviceRequest(request({ method: "OPTIONS" })),
    ).toThrow();
    for (const method of ["PUT", "PATCH", "DELETE"]) {
      const parsed = parseFetchDeviceRequest(
        request({ method, body: encoder.encode("b") }),
      );
      expect(parsed.method).toBe(method);
      expect(decoder.decode(parsed.body)).toBe("b");
      expect(parseFetchDeviceRequest(request({ method })).body).toHaveLength(0);
    }
    expect(() =>
      parseFetchDeviceRequest(
        request({ method: "GET", body: encoder.encode("nope") }),
      ),
    ).toThrow();
    const postReq = parseFetchDeviceRequest(
      request({ method: "POST", body: encoder.encode("line1\nline2") }),
    );
    expect(postReq.method).toBe("POST");
    expect(decoder.decode(postReq.body)).toBe("line1\nline2");
    expect(() => parseFetchDeviceRequest(request({ timeoutMs: -1 }))).toThrow();
    expect(() =>
      parseFetchDeviceRequest(
        request({
          net: [{ allow: [] }] as unknown as FetchDeviceRequest["net"],
        }),
      ),
    ).toThrow();
    expect(() =>
      parseFetchDeviceRequest(
        request({ net: undefined as unknown as FetchDeviceRequest["net"] }),
      ),
    ).toThrow();
    expect(parseFetchDeviceRequest(request()).url).toBe(
      "https://jokes.example/",
    );
  });
});

describe("an exchange", () => {
  test("hands the written request to its handler at the first read, then reads the answer to its end", () => {
    const requests: string[] = [];
    const exchange = createFetchDeviceExchange((bytes) => {
      requests.push(decoder.decode(bytes));
      return encoder.encode("answer");
    });
    expect(exchange.write(encoder.encode('{"a":'))).toBe(true);
    expect(exchange.write(encoder.encode("1}"))).toBe(true);
    expect(requests).toEqual([]);
    expect(decoder.decode(exchange.read(4))).toBe("answ");
    expect(decoder.decode(exchange.read(64))).toBe("er");
    expect(exchange.read(64)).toHaveLength(0);
    expect(requests).toEqual(['{"a":1}']);
    // one request per opening
    expect(exchange.write(encoder.encode("more"))).toBe(false);
  });
});

describe("the XMLHttpRequest device", () => {
  test("sends the request synchronously with its headers and timeout and answers with the response", () => {
    const d = device({
      "https://jokes.example/": {
        status: 200,
        statusText: "OK",
        headers: { "Content-Type": "application/json", "X-Joke": "yes" },
        body: '{"joke":"ha"}',
      },
    });
    const { head, body } = decode(d.handle(request()));
    expect(d.calls).toEqual([
      {
        method: "GET",
        url: "https://jokes.example/",
        async: false,
        headers: [["accept", "application/json"]],
        timeout: 6000,
        responseType: "arraybuffer",
      },
    ]);
    expect(head).toEqual({
      ok: true,
      status: 200,
      statusText: "OK",
      url: "https://jokes.example/",
      redirected: false,
      headers: [
        ["content-type", "application/json"],
        ["x-joke", "yes"],
      ],
      bodyLength: 13,
    });
    expect(body).toBe('{"joke":"ha"}');
  });

  test("sends a POST request body through XMLHttpRequest", () => {
    const d = device({
      "https://jokes.example/submit": {
        status: 201,
        statusText: "Created",
        headers: { "Content-Type": "application/json" },
        body: '{"ok":true}',
      },
    });
    const payload = encoder.encode('{"a":1}');
    const { head, body } = decode(
      d.handle(
        request({
          method: "POST",
          url: "https://jokes.example/submit",
          headers: [["content-type", "application/json"]],
          body: payload,
        }),
      ),
    );
    expect(d.calls).toHaveLength(1);
    expect(d.calls[0]?.method).toBe("POST");
    expect(d.calls[0]?.body).toEqual(payload);
    expect(head).toMatchObject({ ok: true, status: 201 });
    expect(body).toBe('{"ok":true}');
  });

  test("Node WASI host does not retry a POST after connect on ECONNRESET", async () => {
    const attempts: string[] = [];
    const fakeHttp = {
      request(opts: {
        lookup: (
          h: string,
          o: unknown,
          cb: (e: null, addr: string, fam: number) => void,
        ) => void;
      }) {
        let addr = "";
        opts.lookup("example.test", {}, (_e, a) => {
          addr = a;
        });
        attempts.push(addr);
        const req = new EventEmitter() as EventEmitter & {
          end: (b?: Uint8Array) => void;
        };
        const sock = new EventEmitter() as EventEmitter & {
          connecting: boolean;
        };
        sock.connecting = true;
        req.end = () => {
          queueMicrotask(() => {
            req.emit("socket", sock);
            sock.connecting = false;
            sock.emit("connect");
            const err = Object.assign(new Error("socket hang up"), {
              code: "ECONNRESET",
            });
            req.emit("error", err);
          });
        };
        return req;
      },
    };
    await expect(
      performNodeFetch(
        {
          version: 1,
          method: "POST",
          url: "http://example.test/charge",
          headers: [["content-type", "text/plain"]],
          redirect: "follow",
          timeoutMs: 5000,
          maxResponseBytes: 1024,
          net: [{ allowAll: true, allow: [], denyAll: false, deny: [] }],
          body: encoder.encode("charge=1"),
        },
        {
          allowedAddresses: async () => ["203.0.113.1", "203.0.113.2"],
          transports: { http: fakeHttp, https: fakeHttp },
        },
      ),
    ).rejects.toThrow(/ECONNRESET/);
    expect(attempts).toEqual(["203.0.113.1"]);
  });

  const makeNodeRedirectTransport = (
    statusCode: number,
    redirectHeaders: Record<string, string> = {
      location: "http://93.184.216.35/target",
    },
  ) => ({
    request(opts: {
      host: string;
      method: string;
      headers: Record<string, string>;
    }) {
      const req = new EventEmitter() as EventEmitter & {
        end: (b?: Uint8Array) => void;
      };
      req.end = (body) => {
        queueMicrotask(() => {
          const res = new EventEmitter() as EventEmitter & {
            statusCode: number;
            statusMessage: string;
            headers: Record<string, string>;
            rawHeaders: string[];
            destroy: () => void;
            resume: () => void;
            [Symbol.asyncIterator]: () => AsyncGenerator<Buffer>;
          };
          res.destroy = () => {};
          res.resume = () => {};
          if (opts.host === "93.184.216.34") {
            res.statusCode = statusCode;
            res.statusMessage = "Redirect";
            res.headers = redirectHeaders;
            res.rawHeaders = Object.entries(redirectHeaders).flat();
            res[Symbol.asyncIterator] = async function* () {};
          } else {
            res.statusCode = 200;
            res.statusMessage = "OK";
            res.headers = { "content-type": "text/plain" };
            res.rawHeaders = ["Content-Type", "text/plain"];
            const payload = Buffer.from(
              [
                opts.method,
                ...(body
                  ? [opts.headers["content-type"], decoder.decode(body)]
                  : []),
              ].join(" "),
            );
            res[Symbol.asyncIterator] = async function* () {
              yield payload;
            };
          }
          req.emit("response", res);
        });
      };
      return req;
    },
  });

  const nodeRedirectBaseRequest = () => ({
    version: 1,
    method: "POST",
    url: "http://93.184.216.34/start",
    headers: [["content-type", "text/plain"]] as [string, string][],
    redirect: "follow" as const,
    timeoutMs: 5000,
    maxResponseBytes: 1024,
    net: [
      {
        allowAll: false,
        allow: ["POST 93.184.216.34", "GET+HEAD 93.184.216.35"],
        denyAll: false,
        deny: [],
      },
    ],
    body: encoder.encode("hi"),
  });

  /** A server that answers every request with one coded body, and the Accept-Encoding it saw. */
  const codedServer = (coding: string, payload: Uint8Array, status = 200) => {
    const accepted: (string | undefined)[] = [];
    const request = (opts: { headers: Record<string, string> }) => {
      accepted.push(opts.headers["accept-encoding"]);
      const req = new EventEmitter() as EventEmitter & { end: () => void };
      req.end = () => {
        queueMicrotask(() =>
          req.emit("response", {
            statusCode: status,
            statusMessage: "OK",
            headers: { "content-encoding": coding },
            rawHeaders: ["Content-Encoding", coding],
            destroy: () => {},
            resume: () => {},
            [Symbol.asyncIterator]: async function* () {
              yield Buffer.from(payload);
            },
          }),
        );
      };
      return req;
    };
    return { accepted, transports: { http: { request }, https: { request } } };
  };
  const codedRequest = (url: string, headers: [string, string][] = []) => ({
    ...nodeRedirectBaseRequest(),
    method: "GET",
    url,
    headers,
    net: [{ allowAll: true, allow: [], denyAll: false, deny: [] }],
    body: new Uint8Array(0),
  });
  const HTTP_URL = "http://93.184.216.34/";

  function withGzipNameAndComment(member: Uint8Array) {
    const named = Uint8Array.from(member.subarray(0, 10));
    named[3] = 8 | 16;
    return Buffer.concat([
      named,
      encoder.encode("name\0comment\0"),
      member.subarray(10),
    ]);
  }

  test("Node WASI host undoes the content codings the built-in client does", async () => {
    const text = encoder.encode("decoded");
    for (const [coding, payload] of [
      ["gzip", gzipSync(text)],
      ["X-GZIP", gzipSync(text)],
      // two members, the second with a name and a comment, then a line break
      [
        "gzip",
        Buffer.concat([
          gzipSync("dec"),
          withGzipNameAndComment(gzipSync("oded")),
          encoder.encode("\n"),
        ]),
      ],
      ["deflate", deflateSync(text)],
      ["deflate", deflateRawSync(text)],
      ["br", brotliCompressSync(text)],
      ["gzip, br", brotliCompressSync(gzipSync(text))],
      ["zstd", text],
    ] as const) {
      const { transports } = codedServer(coding, payload);
      const answer = await performNodeFetch(codedRequest(HTTP_URL), {
        transports,
      });
      expect(decoder.decode(answer.body)).toBe("decoded");
      expect(answer.headers).toEqual([["content-encoding", coding]]);
    }
  });

  test("Node WASI host answers .invalid and localhost names without a lookup, a trailing dot included", async () => {
    const lookup = spyOn(dns, "lookup").mockRejectedValue(
      new Error("looked up"),
    );
    const fetchHost = (host: string) =>
      performNodeFetch(
        {
          ...codedRequest(`http://${host}/`),
          net: [onlyTo(["*.invalid", "localhost", "*.localhost", "127.0.0.1"])],
        },
        { transports: codedServer("gzip", gzipSync("text")).transports },
      );
    try {
      for (const host of ["never.invalid", "never.invalid."]) {
        await expect(fetchHost(host)).rejects.toThrow(
          `Failed to resolve host: ${host} (an .invalid name never resolves)`,
        );
      }
      for (const host of ["localhost", "localhost.", "a.localhost."]) {
        expect(decoder.decode((await fetchHost(host)).body)).toBe("text");
      }
      expect(lookup).not.toHaveBeenCalled();
    } finally {
      lookup.mockRestore();
    }
  });

  test("Node WASI host leaves the body of a 205 as it came, as the built-in client does", async () => {
    const payload = gzipSync("text");
    const answer = await performNodeFetch(codedRequest(HTTP_URL), {
      transports: codedServer("gzip", payload, 205).transports,
    });
    expect(Buffer.from(answer.body)).toEqual(payload);
  });

  test("Node WASI host's members share the ceiling, before the last one is found", async () => {
    // 1,024 bytes in all: at the ceiling, and past it by one byte
    const members = Array<Uint8Array>(16).fill(gzipSync(new Uint8Array(64)));
    const fetchMembers = (payload: Uint8Array) =>
      performNodeFetch(codedRequest(HTTP_URL), {
        transports: codedServer("gzip", payload).transports,
      });
    const answer = await fetchMembers(
      Buffer.concat([...members, gzipSync("")]),
    );
    expect(answer.body.length).toBe(1024);
    await expect(
      // the last member would fail to decode, were it read
      fetchMembers(
        Buffer.concat([
          ...members,
          gzipSync("a"),
          Uint8Array.of(0x1f, 0x8b, 8, 0),
        ]),
      ),
    ).rejects.toThrow("HTTP response body exceeds 1024 byte limit");
  });

  test("Node WASI host refuses a body that does not decode, or decodes past the ceiling", async () => {
    const fetchCoded = (coding: string, payload: Uint8Array) =>
      performNodeFetch(codedRequest(HTTP_URL), {
        transports: codedServer(coding, payload).transports,
      });
    await expect(fetchCoded("gzip", encoder.encode("plain"))).rejects.toThrow(
      "HTTP response body could not be decoded",
    );
    await expect(
      fetchCoded(
        "gzip,identity,identity,identity,identity,identity",
        gzipSync("a"),
      ),
    ).rejects.toThrow("it has more than 5 content codings");
    await expect(
      fetchCoded("gzip", gzipSync(new Uint8Array(2000))),
    ).rejects.toThrow("HTTP response body exceeds 1024 byte limit");
  });

  test("Node WASI host asks for the codings the built-in client asks for", async () => {
    const accepted: (string | undefined)[] = [];
    for (const [url, headers] of [
      [HTTP_URL, []],
      ["https://93.184.216.34/", []],
      [HTTP_URL, [["accept-encoding", "br"]]],
      [HTTP_URL, [["range", "bytes=0-1"]]],
    ] as [string, [string, string][]][]) {
      const server = codedServer("identity", encoder.encode("ab"));
      await performNodeFetch(codedRequest(url, headers), {
        transports: server.transports,
      });
      accepted.push(...server.accepted);
    }
    expect(accepted).toEqual([
      "gzip, deflate",
      "gzip, deflate, br",
      "br",
      "identity",
    ]);
  });

  test("Node WASI host refuses a 307 redirect when target disallows POST", async () => {
    let refused: (Error & { deniedScope?: string }) | null = null;
    try {
      const t307 = makeNodeRedirectTransport(307);
      await performNodeFetch(nodeRedirectBaseRequest(), {
        transports: { http: t307, https: t307 },
      });
    } catch (error) {
      refused = error as Error & { deniedScope?: string };
    }
    expect(refused?.deniedScope).toBe("POST 93.184.216.35");
  });

  test("Node WASI host allows a 303 redirect downgraded to GET and reports finalMethod", async () => {
    const t303 = makeNodeRedirectTransport(303);
    const ok = await performNodeFetch(nodeRedirectBaseRequest(), {
      transports: { http: t303, https: t303 },
    });
    expect(ok.status).toBe(200);
    expect(ok.finalMethod).toBe("GET");
    expect(decoder.decode(ok.body)).toBe("GET");
  });

  test("Node WASI host keeps PUT and its body across a 301, sends GET without one after a 303", async () => {
    const seen: Record<number, string> = {};
    for (const status of [301, 303]) {
      const transport = makeNodeRedirectTransport(status);
      const answer = await performNodeFetch(
        {
          ...nodeRedirectBaseRequest(),
          method: "PUT",
          net: [{ allowAll: true, allow: [], denyAll: false, deny: [] }],
        },
        { transports: { http: transport, https: transport } },
      );
      seen[status] = decoder.decode(answer.body);
    }
    expect(seen).toEqual({ 301: "PUT text/plain hi", 303: "GET" });
  });

  test("Node WASI host refuses a redirect without a Location in error mode, and one to a URL with userinfo or none that parses", async () => {
    const answering = (location: Record<string, string>) => {
      const redirecting = makeNodeRedirectTransport(302, location);
      return { transports: { http: redirecting, https: redirecting } };
    };
    await expect(
      performNodeFetch(
        { ...nodeRedirectBaseRequest(), redirect: "error" },
        answering({}),
      ),
    ).rejects.toThrow('the request\'s redirect mode is "error"');
    await expect(
      performNodeFetch(
        nodeRedirectBaseRequest(),
        answering({ location: "http://u:p@93.184.216.35/target" }),
      ),
    ).rejects.toThrow("userinfo is not allowed");
    await expect(
      performNodeFetch(
        nodeRedirectBaseRequest(),
        answering({ location: "http://93.184.216.35%00/target" }),
      ),
    ).rejects.toThrow("Invalid URL: malformed redirect location");
  });

  test("Node WASI host drops every header about the body when a redirect becomes GET", async () => {
    const names = [
      "content-digest",
      "content-disposition",
      "content-encoding",
      "content-language",
      "content-location",
      "content-md5",
      "content-range",
      "content-type",
      "digest",
      "last-modified",
      "repr-digest",
    ];
    const sent: string[][] = [];
    const redirecting = makeNodeRedirectTransport(303);
    const transport = {
      request(options: Parameters<typeof redirecting.request>[0]) {
        sent.push(Object.keys(options.headers));
        return redirecting.request(options);
      },
    };
    await performNodeFetch(
      {
        ...nodeRedirectBaseRequest(),
        headers: [...names, "x-keep"].map((name) => [name, "x"]) as [
          string,
          string,
        ][],
      },
      { transports: { http: transport, https: transport } },
    );
    expect(
      sent.map(
        (headers) => names.filter((name) => headers.includes(name)).length,
      ),
    ).toEqual([11, 0]);
    expect(sent[1]).toContain("x-keep");
  });

  test("Node WASI host states the length of an empty body on PUT and PATCH, and none on DELETE", async () => {
    const lengths: Record<string, string | undefined> = {};
    const answering = makeNodeRedirectTransport(200);
    const transport = {
      request(opts: Parameters<typeof answering.request>[0]) {
        lengths[opts.method] = opts.headers["content-length"];
        return answering.request(opts);
      },
    };
    for (const method of ["PUT", "PATCH", "DELETE"]) {
      await performNodeFetch(
        {
          ...nodeRedirectBaseRequest(),
          method,
          url: "http://93.184.216.35/target",
          headers: [],
          net: [{ allowAll: true, allow: [], denyAll: false, deny: [] }],
          body: new Uint8Array(0),
        },
        { transports: { http: transport, https: transport } },
      );
    }
    expect(lengths).toEqual({ PUT: "0", PATCH: "0", DELETE: undefined });
  });

  test("browser XHR device refuses a same-URL DELETE response when GET is disallowed", () => {
    const d = device({
      "https://jokes.example/1": { status: 200, statusText: "OK", body: "" },
    });
    const net = (allow: string[]) => [
      { allowAll: false, allow, denyAll: false, deny: [] },
    ];
    const answer = (allow: string[]) =>
      decode(
        d.handle(
          request({
            method: "DELETE",
            url: "https://jokes.example/1",
            net: net(allow),
          }),
        ),
      ).head;
    expect(answer(["DELETE jokes.example"])).toMatchObject({
      ok: false,
      deniedScope: "GET jokes.example",
    });
    expect(answer(["GET+DELETE jokes.example"])).toMatchObject({ ok: true });
  });

  test("the host's own net rules hold whatever a request says", () => {
    const stub = stubXhr({ "https://a.example/": { status: 200, body: "" } });
    const handle = createXhrFetchDevice({
      net: [onlyTo(["a.example"])],
      XMLHttpRequest: stub.XMLHttpRequest,
    });
    const net = [{ allowAll: true, allow: [], denyAll: false, deny: [] }];
    const ask = (url: string) => decode(handle(request({ url, net }))).head;
    expect(ask("https://a.example/")).toMatchObject({ ok: true });
    expect(ask("https://b.example/")).toMatchObject({
      ok: false,
      deniedScope: "b.example",
    });
  });

  test("on Node, the host's own net rules and its signal hold before a name is looked up", async () => {
    const net = [{ allowAll: true, allow: [], denyAll: false, deny: [] }];
    const ask = async (url: string, signal?: AbortSignal) =>
      decode(
        await answerOnNode(request({ url, net }), {
          net: [onlyTo(["a.example"])],
          signal,
        }),
      ).head;
    expect(await ask("https://b.example/")).toMatchObject({
      ok: false,
      deniedScope: "b.example",
    });
    expect(await ask("https://a.example/", AbortSignal.abort())).toEqual({
      ok: false,
      error: DEVICE_MESSAGES.timedOut,
    });
  });

  test("browser XHR device refuses a redirected GET whose target only allows POST", () => {
    const stub = stubXhr({
      "https://a.example/start": {
        status: 200,
        finalUrl: "https://b.example/target",
        body: "secret",
      },
    });
    const handle = createXhrFetchDevice({
      net: [onlyTo(["a.example", "b.example"])],
      XMLHttpRequest: stub.XMLHttpRequest,
    });
    const { head } = decode(
      handle(
        request({
          method: "GET",
          url: "https://a.example/start",
          net: [
            {
              allowAll: false,
              allow: ["GET a.example", "POST b.example"],
              denyAll: false,
              deny: [],
            },
          ],
        }),
      ),
    );
    expect(head).toEqual({
      ok: false,
      error: DEVICE_MESSAGES.notAllowed,
      deniedScope: "GET b.example",
    });
  });

  test("browser XHR device refuses a redirected POST whose target only allows GET", () => {
    const stub = stubXhr({
      "https://a.example/start": {
        status: 200,
        finalUrl: "https://b.example/target",
        body: "ok",
      },
    });
    const handle = createXhrFetchDevice({
      net: [onlyTo(["a.example", "b.example"])],
      XMLHttpRequest: stub.XMLHttpRequest,
    });
    const { head } = decode(
      handle(
        request({
          method: "POST",
          url: "https://a.example/start",
          body: encoder.encode("hi"),
          net: [
            {
              allowAll: false,
              allow: ["POST a.example", "GET b.example"],
              denyAll: false,
              deny: [],
            },
          ],
        }),
      ),
    );
    expect(head).toEqual({
      ok: false,
      error: DEVICE_MESSAGES.notAllowed,
      deniedScope: "POST b.example",
    });
  });

  test("browser XHR device refuses a same-URL POST response when GET is disallowed", () => {
    const stub = stubXhr({
      "https://a.example/form": {
        status: 200,
        finalUrl: "https://a.example/form",
        body: "after-303",
      },
    });
    const handle = createXhrFetchDevice({
      net: [onlyTo(["a.example"])],
      XMLHttpRequest: stub.XMLHttpRequest,
    });
    const { head } = decode(
      handle(
        request({
          method: "POST",
          url: "https://a.example/form",
          body: encoder.encode("hi"),
          net: [
            {
              allowAll: false,
              allow: ["POST a.example"],
              denyAll: false,
              deny: [],
            },
          ],
        }),
      ),
    );
    expect(head).toEqual({
      ok: false,
      error: DEVICE_MESSAGES.notAllowed,
      deniedScope: "GET a.example",
    });
  });

  test("a 404 is a response", () => {
    const d = device({
      "https://jokes.example/": {
        status: 404,
        statusText: "Not Found",
        body: "nope",
      },
    });
    expect(decode(d.handle(request()))).toMatchObject({
      head: { ok: true, status: 404, statusText: "Not Found", bodyLength: 4 },
      body: "nope",
    });
  });

  test("a redirect the browser followed reports the final URL", () => {
    const d = device({
      "https://jokes.example/": {
        status: 200,
        finalUrl: "https://jokes.example/final",
        body: "there",
      },
    });
    expect(decode(d.handle(request())).head).toMatchObject({
      ok: true,
      url: "https://jokes.example/final",
      redirected: true,
    });
  });

  test("the URL the engine sent stands when the browser only normalized it", () => {
    const d = device({
      "https://jokes.example": {
        status: 200,
        finalUrl: "https://jokes.example/",
      },
    });
    expect(
      decode(d.handle(request({ url: "https://jokes.example" }))).head,
    ).toMatchObject({ url: "https://jokes.example", redirected: false });
  });

  test('redirect "error" and "manual" fail once the browser has followed one', () => {
    const routes = {
      "https://jokes.example/": {
        status: 200,
        finalUrl: "https://jokes.example/final",
      },
    };
    expect(
      decode(device(routes).handle(request({ redirect: "error" }))).head,
    ).toEqual({ ok: false, error: DEVICE_MESSAGES.redirectRefused });
    expect(
      decode(device(routes).handle(request({ redirect: "manual" }))).head,
    ).toEqual({ ok: false, error: DEVICE_MESSAGES.manualRedirect });
    // Without a redirect, both are an ordinary response.
    const plain = device({ "https://jokes.example/": { status: 200 } });
    expect(
      decode(plain.handle(request({ redirect: "error" }))).head,
    ).toMatchObject({ ok: true, status: 200 });
  });

  test("a redirect that ended off the allowlist is refused with its scope", () => {
    const d = device({
      "https://jokes.example/": {
        status: 200,
        finalUrl: "https://elsewhere.example:8443/x",
      },
    });
    expect(decode(d.handle(request())).head).toEqual({
      ok: false,
      error: DEVICE_MESSAGES.notAllowed,
      deniedScope: "elsewhere.example:8443",
    });
  });

  test("a host off the allowlist is refused without a request", () => {
    const d = device({});
    expect(
      decode(d.handle(request({ url: "https://playground.example/api" }))).head,
    ).toEqual({
      ok: false,
      error: DEVICE_MESSAGES.notAllowed,
      deniedScope: "playground.example",
    });
    expect(d.calls).toEqual([]);
  });

  test("a body over the ceiling is a network error", () => {
    const d = device({
      "https://jokes.example/": { status: 200, body: "x".repeat(65) },
    });
    expect(decode(d.handle(request())).head).toEqual({
      ok: false,
      error: DEVICE_MESSAGES.bodyLimit(64),
    });
  });

  test("a timeout, a network failure and a CORS refusal read as the built-in client's errors", () => {
    expect(
      decode(
        device({
          "https://jokes.example/": { throws: "TimeoutError" },
        }).handle(request()),
      ).head,
    ).toEqual({ ok: false, error: DEVICE_MESSAGES.timedOut });
    for (const route of [{ throws: "NetworkError" as const }, { status: 0 }]) {
      expect(
        decode(device({ "https://jokes.example/": route }).handle(request()))
          .head,
      ).toEqual({
        ok: false,
        error: DEVICE_MESSAGES.connectFailed("jokes.example", 443),
      });
    }
  });

  test("a header value keeps its characters but the space after the colon", () => {
    const d = device({
      "https://jokes.example/": {
        status: 200,
        headers: { "X-Edges": "\u000b\u00a0value\u000c" },
      },
    });
    expect(decode(d.handle(request())).head.headers).toEqual([
      ["x-edges", "\u000b\u00a0value\u000c"],
    ]);
  });

  test("no deadline sets no timeout", () => {
    const d = device({ "https://jokes.example/": { status: 204 } });
    d.handle(request({ timeoutMs: 0 }));
    expect(d.calls[0].timeout).toBe(0);
  });

  test("without XMLHttpRequest every request is a network error", () => {
    const handle = createXhrFetchDevice({ net: [onlyTo(ALLOWED)] });
    const original = (globalThis as { XMLHttpRequest?: unknown })
      .XMLHttpRequest;
    expect(original).toBeUndefined();
    expect(decode(handle(request())).head).toEqual({
      ok: false,
      error: DEVICE_MESSAGES.noXhr("jokes.example", 443),
    });
  });

  test("a malformed request is a network error", () => {
    const d = device({});
    expect(decode(d.handle(encoder.encode("not json"))).head).toMatchObject({
      ok: false,
    });
  });
});

describe("the constants the hosts share with the engine", () => {
  /** The sources of lwpt's HTTP client, as lwpt installs them. */
  const CLIENT_SOURCE = ".lwpt/modules/httpclient/packages/httpclient/source";
  /** A constant's value in a Pascal unit of the repository. */
  const pascalConstant = (file: string, name: string) => {
    const source = readFileSync(
      path.join(import.meta.dir, "../../..", file),
      "utf8",
    );
    const match = source.match(new RegExp(`\\b${name}\\s*=\\s*(\\d+);`));
    expect(match).not.toBeNull();
    return Number((match as RegExpMatchArray)[1]);
  };

  test("is the engine's, shorter than the worker's, and ends before the page's kill timer", () => {
    expect(
      pascalConstant(
        "source/units/Goccia.FetchDevice.Protocol.pas",
        "FETCH_DEVICE_DEADLINE_SLACK_MS",
      ),
    ).toBe(FETCH_DEVICE_DEADLINE_SLACK_MS);
    expect(FETCH_DEVICE_DEADLINE_SLACK_MS).toBeLessThan(
      pascalConstant(
        "source/engine/Goccia.Fetch.pas",
        "FETCH_DEADLINE_SLACK_MS",
      ),
    );
    // A run stuck in a request reports its own --timeout before the page
    // terminates the worker, with room for the module to report it.
    expect(
      KILL_GRACE_MS - FETCH_DEVICE_DEADLINE_SLACK_MS,
    ).toBeGreaterThanOrEqual(500);
  });
  test("the Node host asks for and undoes the content codings the built-in client does", () => {
    const source = readFileSync(
      path.join(
        import.meta.dir,
        "../../..",
        CLIENT_SOURCE,
        "HTTPClient.ContentCodings.pas",
      ),
      "utf8",
    );
    const [, http, httpsOnly] =
      source.match(
        /Result := '([^']*)';\s+if AIsHTTPS then\s+Result := Result \+ '([^']*)';/,
      ) ?? [];
    expect(http).toBe(ACCEPTED_CONTENT_CODINGS_HTTP);
    expect(`${http}${httpsOnly}`).toBe(ACCEPTED_CONTENT_CODINGS_HTTPS);
    expect(
      pascalConstant(
        `${CLIENT_SOURCE}/HTTPClient.ContentCodings.pas`,
        "MAXIMUM_CONTENT_CODINGS",
      ),
    ).toBe(MAXIMUM_CONTENT_CODINGS);
    const names = [...source.matchAll(/AName = '([^']+)'/g)].map(
      ([, name]) => name,
    );
    expect(names.toSorted()).toEqual(CONTENT_CODINGS.toSorted());
  });
  test("the Node host follows as many redirects as the built-in client", () => {
    expect(
      pascalConstant(
        `${CLIENT_SOURCE}/HTTPClient.Types.pas`,
        "DEFAULT_MAXIMUM_REDIRECTS",
      ),
    ).toBe(MAX_REDIRECTS);
  });
});
