/*---
description: Stepping a user iterator whose next is not callable reports "iterator.next is not a function" (Headers with its Web IDL prefix), in every built-in that steps one and in for await
features: [Iterator, Iterator.from, Iterator.concat, Map.groupBy, Object.groupBy, Object.fromEntries, WeakMap, Set.prototype.union, Promise.all, Array.fromAsync, AggregateError, async-iteration, Headers, Intl.ListFormat]
---*/

// ES2026 §7.4.8 IteratorStep calls the iterator record's [[NextMethod]]; Call throws a TypeError when it is not
// callable. The built-ins written in the engine's preludes and those in its runtime report it alike, never naming the
// machinery that made the call.

const iterable = (next) => ({ [Symbol.iterator]: () => ({ next }) });
const setLike = (next) => ({ size: 1, has: () => false, keys: () => ({ next }) });
const nexts = [5, "next", {}];

const messageOf = (f) => {
  try {
    f();
  } catch (e) {
    return `${e.constructor.name}: ${e.message}`;
  }
  return "no error";
};

const NOT_CALLABLE = "TypeError: iterator.next is not a function";

describe("a next that is not callable", () => {
  test.each([
    ["Map.groupBy", (next) => Map.groupBy(iterable(next), (x) => x)],
    ["Object.groupBy", (next) => Object.groupBy(iterable(next), (x) => x)],
    ["Object.fromEntries", (next) => Object.fromEntries(iterable(next))],
    ["the WeakMap constructor", (next) => new WeakMap(iterable(next))],
    ["the WeakSet constructor", (next) => new WeakSet(iterable(next))],
    ["the Map constructor", (next) => new Map(iterable(next))],
    ["Array.from", (next) => Array.from(iterable(next))],
    ["Set.prototype.union", (next) => new Set([1]).union(setLike(next))],
    ["Set.prototype.symmetricDifference", (next) => new Set([1]).symmetricDifference(setLike(next))],
    ["Set.prototype.isSupersetOf", (next) => new Set([1]).isSupersetOf(setLike(next))],
    ["Intl.ListFormat.prototype.format", (next) => new Intl.ListFormat("en").format(iterable(next))],
    ["Iterator.from's wrapper", (next) => Iterator.from({ next }).next()],
    ["an iterator helper", (next) => Iterator.prototype.map.call({ next }, (x) => x).next()],
    ["Iterator.concat", (next) => Iterator.concat(iterable(next)).next()],
    ["the AggregateError constructor", (next) => new AggregateError(iterable(next))],
  ])("%s", (_name, f) => {
    for (const next of nexts) expect(messageOf(() => f(next))).toBe(NOT_CALLABLE);
  });

  test("the Headers constructor says it with its Web IDL prefix", () => {
    for (const next of nexts)
      expect(messageOf(() => new Headers(iterable(next)))).toBe(
        "TypeError: Failed to construct 'Headers': iterator.next is not a function"
      );
  });

  test.each([["all"], ["allSettled"], ["any"], ["race"]])("Promise.%s rejects with it", async (name) => {
    for (const next of nexts) {
      let message = "fulfilled";
      await Promise[name](iterable(next)).catch((e) => {
        message = `${e.constructor.name}: ${e.message}`;
      });
      expect(message).toBe(NOT_CALLABLE);
    }
  });

  test("for await over a sync iterable rejects with it (the async-from-sync wrapper)", async () => {
    for (const next of nexts) {
      let message = "completed";
      try {
        for await (const _ of iterable(next));
      } catch (e) {
        message = `${e.constructor.name}: ${e.message}`;
      }
      expect(message).toBe(NOT_CALLABLE);
    }
  });

  test("Array.fromAsync rejects with it, for a sync and an async iterator", async () => {
    const asyncIterable = (next) => ({ [Symbol.asyncIterator]: () => ({ next }) });
    for (const make of [iterable, asyncIterable])
      for (const next of nexts) {
        let message = "fulfilled";
        await Array.fromAsync(make(next)).catch((e) => {
          message = `${e.constructor.name}: ${e.message}`;
        });
        expect(message).toBe(NOT_CALLABLE);
      }
  });
});
