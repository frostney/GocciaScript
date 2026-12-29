/**
 * The host device in a run's worker: the file through which the engine asks
 * for the program's functions and gives the script's value. Its requests are
 * in `source/app/Goccia.CLI.HostDevice.pas`.
 */

import { createValueReader, fromBytes, toBytes } from "./value-copy";
import type { Answer } from "./worker-messages";

export const HOST_DEVICE_NAME = "host";

type MaybeLater<T> = T | Promise<T>;
export type HostDeviceHandler = (request: Uint8Array) => MaybeLater<Uint8Array>;

/** What a worker waits with: `until` gives what `poll` gives, or `undefined`
 *  once `ms` have passed. It blocks, or gives a promise where the module can be
 *  suspended. */
export type Until = <T>(
  poll: () => T | undefined,
  ms: number,
) => MaybeLater<T | undefined>;

const NOTHING = new Uint8Array(0);
const LATE = toBytes("l");
/** How long past the run's time its worker waits for a function's answer, so
 *  that the engine's clock has passed it too. */
const SLACK_MS = 20;

const then = <T, R>(value: MaybeLater<T>, next: (value: T) => R) =>
  value instanceof Promise ? value.then(next) : next(value);

const joined = (chunks: Uint8Array[]): Uint8Array => {
  const whole = new Uint8Array(
    chunks.reduce((sum, chunk) => sum + chunk.length, 0),
  );
  let at = 0;
  for (const chunk of chunks) {
    whole.set(chunk, at);
    at += chunk.length;
  }
  return whole;
};

/** The device's descriptor: one request after another, each performed by the
 *  first read after it. */
export function createHostExchange(handler: HostDeviceHandler) {
  let request: Uint8Array[] = [];
  let answer: Uint8Array = NOTHING;
  return {
    write(bytes: Uint8Array): boolean {
      request.push(bytes.slice());
      return true;
    },
    /** Performs what was written; a promise when that takes until later. */
    perform(): Promise<void> | undefined {
      if (request.length === 0) return undefined;
      const whole = joined(request);
      request = [];
      const answered = then(handler(whole), (bytes) => {
        answer = bytes;
      });
      return answered instanceof Promise ? answered : undefined;
    },
    read(length: number): Uint8Array {
      const chunk = answer.subarray(0, length);
      answer = answer.subarray(chunk.length);
      return chunk;
    },
  };
}

/** Performs the device's requests for one run. */
export function createHostDevice(options: {
  /** The answer to `h`. */
  names: string;
  /** Asks the page or process to call a function; the question's id. */
  call(request: Uint8Array): number;
  /** The next message for that question. */
  take(id: number): Uint8Array | undefined;
  /** The first message there is, for whatever question. */
  takeNext(): Answer | undefined;
  /** Says that what became of that question's promise was taken. */
  onTaken(id: number): void;
  until: Until;
}) {
  const { take, takeNext, until } = options;
  /** The questions whose answer was a promise that is not settled yet. */
  const promises = new Set<number>();
  const left: { value: Uint8Array | null; refusal: string | null } = {
    value: null,
    refusal: null,
  };
  const settled = (): Uint8Array | undefined => {
    for (;;) {
      const next = takeNext();
      if (!next) return undefined;
      // what came late for the run before is nobody's
      if (!promises.delete(next.id) || !next.bytes) continue;
      options.onTaken(next.id);
      return next.bytes;
    }
  };
  const handler: HostDeviceHandler = (request) => {
    const form = String.fromCharCode(request[0]);
    if (form === "h") return toBytes(options.names);
    if (form === "v") {
      left.value = request.slice(2);
      return NOTHING;
    }
    if (form === "!") {
      const reader = createValueReader(fromBytes(request.subarray(2)));
      left.refusal = reader.string();
      return NOTHING;
    }
    // the counts at its start, which are short
    const head = createValueReader(fromBytes(request.subarray(2, 130)));
    if (form === "w")
      return then(
        until(settled, head.count()),
        (outcome) => outcome ?? NOTHING,
      );
    head.count();
    const ms = head.count();
    const id = options.call(request);
    return then(
      until(
        () => take(id),
        ms === 0 ? Number.POSITIVE_INFINITY : ms + SLACK_MS,
      ),
      (answer) => {
        if (answer?.[0] === "p".charCodeAt(0)) promises.add(id);
        return answer ?? LATE;
      },
    );
  };
  return { handler, left };
}
