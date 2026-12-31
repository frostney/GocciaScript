/** The answers that wait for a worker. */

import { expect, test } from "bun:test";
import { createInbox } from "../src/inbox";

test("two answers to a question are taken in their order", () => {
  const inbox = createInbox();
  const [first, second] = [inbox.nextId(), inbox.nextId()];
  const bytes = Uint8Array.of(1);
  // a promise can be settled before the worker looks for the first answer
  inbox.put({ id: first, bytes });
  inbox.put({ id: first, bytes: null });
  inbox.put({ id: second, bytes });
  expect(inbox.take(second)).toBe(bytes);
  expect(inbox.take(first)).toBe(bytes);
  expect(inbox.take(first)).toBeNull();
  expect(inbox.take(first)).toBeUndefined();
  inbox.put({ id: second, bytes: null });
  inbox.put({ id: first, bytes });
  expect(inbox.takeNext()).toEqual({ id: second, bytes: null });
  expect(inbox.takeNext()).toEqual({ id: first, bytes });
  expect(inbox.takeNext()).toBeUndefined();
});
