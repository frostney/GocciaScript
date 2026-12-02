import { describe, expect, test } from "bun:test";
import {
  createXhrFetchDevice,
  DEVICE_MESSAGES,
  encodeFetchDeviceAnswer,
  type FetchDeviceRequest,
  parseFetchDeviceRequest,
} from "@/lib/fetch-device";
import { type StubRoute, stubXhr } from "./fetch-device-xhr";

const encoder = new TextEncoder();
const decoder = new TextDecoder();
const ALLOWED = ["jokes.example"];

function request(overrides: Partial<FetchDeviceRequest> = {}) {
  return encoder.encode(
    JSON.stringify({
      version: 1,
      method: "GET",
      url: "https://jokes.example/",
      headers: [["accept", "application/json"]],
      redirect: "follow",
      timeoutMs: 6000,
      maxResponseBytes: 64,
      ...overrides,
    }),
  );
}

/** The answer line, parsed, and the body's bytes after it. */
function decode(answer: Uint8Array) {
  const lineEnd = answer.indexOf(10);
  expect(lineEnd).toBeGreaterThan(0);
  return {
    head: JSON.parse(decoder.decode(answer.subarray(0, lineEnd))),
    body: decoder.decode(answer.subarray(lineEnd + 1)),
  };
}

function device(routes: Record<string, StubRoute>) {
  const stub = stubXhr(routes);
  return {
    handle: createXhrFetchDevice({
      allowedHosts: ALLOWED,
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
    expect(parseFetchDeviceRequest(request()).url).toBe(
      "https://jokes.example/",
    );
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
      error: DEVICE_MESSAGES.notAllowed("elsewhere.example:8443"),
      deniedScope: "elsewhere.example:8443",
    });
  });

  test("a host off the allowlist is refused without a request", () => {
    const d = device({});
    expect(
      decode(d.handle(request({ url: "https://playground.example/api" }))).head,
    ).toEqual({
      ok: false,
      error: DEVICE_MESSAGES.notAllowed("playground.example"),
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
        error: DEVICE_MESSAGES.connectFailed("jokes.example"),
      });
    }
  });

  test("no deadline sets no timeout", () => {
    const d = device({ "https://jokes.example/": { status: 204 } });
    d.handle(request({ timeoutMs: 0 }));
    expect(d.calls[0].timeout).toBe(0);
  });

  test("without XMLHttpRequest every request is a network error", () => {
    const handle = createXhrFetchDevice({ allowedHosts: ALLOWED });
    const original = (globalThis as { XMLHttpRequest?: unknown })
      .XMLHttpRequest;
    expect(original).toBeUndefined();
    expect(decode(handle(request())).head).toEqual({
      ok: false,
      error: DEVICE_MESSAGES.noXhr("jokes.example"),
    });
  });

  test("a malformed request is a network error", () => {
    const d = device({});
    expect(decode(d.handle(encoder.encode("not json"))).head).toMatchObject({
      ok: false,
    });
  });
});
