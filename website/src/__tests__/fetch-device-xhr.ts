/**
 * A stand-in for a worker's synchronous `XMLHttpRequest`, for the fetch
 * device's tests: each URL answers from a table, as the browser would after
 * following any redirect itself.
 */

import type {
  XhrConstructor,
  XhrLike,
} from "../../../packages/gocciascript/src/fetch-device";

type StubResponse = {
  status: number;
  statusText?: string;
  headers?: Record<string, string>;
  body?: string | Uint8Array;
  /** The URL the browser ended at, after redirects. */
  finalUrl?: string;
};

export type StubRoute =
  | StubResponse
  | { throws: "TimeoutError" | "NetworkError" }
  /** A server that never answers: `send` blocks for the request's timeout,
   *  then throws as a browser's does. */
  | { hangs: true };

export type StubCall = {
  method: string;
  url: string;
  async: boolean;
  headers: [string, string][];
  timeout: number;
  responseType: string;
  body?: Uint8Array;
};

export function stubXhr(routes: Record<string, StubRoute>): {
  XMLHttpRequest: XhrConstructor;
  calls: StubCall[];
} {
  const calls: StubCall[] = [];
  class StubXhr implements XhrLike {
    timeout = 0;
    responseType: XMLHttpRequestResponseType = "";
    status = 0;
    statusText = "";
    responseURL = "";
    response: unknown = null;
    private call: StubCall | null = null;
    private headers: Record<string, string> = {};

    open(method: string, url: string, async: boolean) {
      this.call = {
        method,
        url,
        async,
        headers: [],
        timeout: 0,
        responseType: "",
      };
    }

    setRequestHeader(name: string, value: string) {
      this.call?.headers.push([name, value]);
    }

    send(requestBody?: Uint8Array<ArrayBuffer> | null) {
      const call = this.call as StubCall;
      call.timeout = this.timeout;
      call.responseType = this.responseType;
      if (requestBody !== undefined && requestBody !== null)
        call.body = requestBody;
      calls.push(call);
      const route = routes[call.url];
      if (!route) throw new Error(`no stub route for ${call.url}`);
      if ("hangs" in route) {
        Atomics.wait(
          new Int32Array(new SharedArrayBuffer(4)),
          0,
          0,
          this.timeout,
        );
        const error = new Error("TimeoutError");
        error.name = "TimeoutError";
        throw error;
      }
      if ("throws" in route) {
        const error = new Error(route.throws);
        error.name = route.throws;
        throw error;
      }
      const full: StubResponse = route;
      this.status = full.status;
      // Status 0: the browser's network error, nothing else to read.
      if (full.status === 0) return;
      this.statusText = full.statusText ?? "";
      this.responseURL = full.finalUrl ?? call.url;
      this.headers = full.headers ?? {};
      const body =
        typeof full.body === "string"
          ? new TextEncoder().encode(full.body)
          : (full.body ?? new Uint8Array(0));
      this.response = body.buffer.slice(
        body.byteOffset,
        body.byteOffset + body.byteLength,
      );
    }

    getAllResponseHeaders() {
      return Object.entries(this.headers)
        .map(([name, value]) => `${name.toLowerCase()}: ${value}\r\n`)
        .join("");
    }
  }
  return { XMLHttpRequest: StubXhr, calls };
}
