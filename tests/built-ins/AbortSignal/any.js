/*---
description: AbortSignal.any, a signal that aborts when any of the given signals does
features: [AbortSignal, AbortController, EventTarget]
---*/

describe("AbortSignal.any", () => {
  test("is an enumerable, writable, configurable static method", () => {
    const desc = Object.getOwnPropertyDescriptor(AbortSignal, "any");
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe("any");
    expect(desc.value.length).toBe(1);
  });

  test("returns a signal that aborts with the first source's reason", () => {
    const first = new AbortController();
    const second = new AbortController();
    const signal = AbortSignal.any([first.signal, second.signal]);
    expect(signal.aborted).toBe(false);
    second.abort("two");
    first.abort("one");
    expect(signal.aborted).toBe(true);
    expect(signal.reason).toBe("two");
  });

  test("returns an aborted signal when a source is already aborted", () => {
    const signal = AbortSignal.any([new AbortController().signal, AbortSignal.abort("done")]);
    expect(signal.aborted).toBe(true);
    expect(signal.reason).toBe("done");
  });

  test("fires the source's abort event before its dependents', in the order they were made", () => {
    const controller = new AbortController();
    const signals = [controller.signal];
    signals.push(AbortSignal.any([controller.signal]));
    signals.push(AbortSignal.any([controller.signal]));
    signals.push(AbortSignal.any([signals[0]]));
    signals.push(AbortSignal.any([signals[1]]));
    let order = "";
    signals.forEach((signal, i) => signal.addEventListener("abort", () => { order += i; }));
    controller.abort();
    expect(order).toBe("01234");
  });

  test("marks every dependent aborted before any abort event fires", () => {
    const controller = new AbortController();
    const dependent = AbortSignal.any([controller.signal]);
    const nested = AbortSignal.any([dependent]);
    let seen;
    controller.signal.addEventListener("abort", () => { seen = [dependent.aborted, nested.aborted, nested.reason]; });
    controller.abort("why");
    expect(seen).toEqual([true, true, "why"]);
  });

  test("a signal made from a dependent follows that dependent's sources", () => {
    const controller = new AbortController();
    const dependent = AbortSignal.any([controller.signal]);
    const nested = AbortSignal.any([dependent]);
    controller.abort("source");
    expect(nested.aborted).toBe(true);
    expect(nested.reason).toBe("source");
  });

  test("fires a dependent's event once when two of its sources abort", () => {
    const first = new AbortController();
    const second = new AbortController();
    const signal = AbortSignal.any([first.signal, second.signal, first.signal]);
    let count = 0;
    signal.addEventListener("abort", () => { count++; });
    first.abort();
    second.abort();
    expect(count).toBe(1);
  });

  test("accepts an empty list and never aborts", () => {
    const signal = AbortSignal.any([]);
    expect(signal instanceof AbortSignal).toBe(true);
    expect(signal.aborted).toBe(false);
  });

  // a listener's exception is reported to the global error event (ADR 0260)
  const reported = (fn) => {
    const errors = [];
    const listener = (event) => {
      errors.push(event.error);
      event.preventDefault();
    };
    globalThis.addEventListener("error", listener);
    try {
      fn();
    } finally {
      globalThis.removeEventListener("error", listener);
    }
    return errors;
  };

  test("still aborts its dependents when a listener on the source throws, and reports it", () => {
    const controller = new AbortController();
    const dependent = AbortSignal.any([controller.signal]);
    const error = new Error("listener");
    controller.signal.addEventListener("abort", () => { throw error; });
    let events = 0;
    dependent.addEventListener("abort", () => { events++; });
    const target = new EventTarget();
    let calls = 0;
    target.addEventListener("ping", () => { calls++; }, { signal: dependent });
    const errors = reported(() => {
      expect(() => controller.abort("why")).not.toThrow();
    });
    expect(errors).toEqual([error]);
    expect(dependent.aborted).toBe(true);
    expect(dependent.reason).toBe("why");
    expect(events).toBe(1);
    target.dispatchEvent(new Event("ping"));
    expect(calls).toBe(0);
  });

  test("reports each exception when several abort listeners throw", () => {
    const controller = new AbortController();
    const dependent = AbortSignal.any([controller.signal]);
    const first = new Error("first");
    const second = new Error("second");
    controller.signal.addEventListener("abort", () => { throw first; });
    dependent.addEventListener("abort", () => { throw second; });
    const errors = reported(() => controller.abort());
    expect(errors).toEqual([first, second]);
    expect(dependent.aborted).toBe(true);
  });

  test("lets an aborted dependent's source be collected", () => {
    let controller = new AbortController();
    const dependent = AbortSignal.any([controller.signal]);
    const ref = new WeakRef(controller.signal);
    controller.abort("done");
    controller = null;
    const result = new Promise((resolve) => {
      queueMicrotask(() => {});
      queueMicrotask(() => {
        Goccia.gc();
      });
      queueMicrotask(() => {
        Goccia.gc();
        resolve(ref.deref());
      });
    });
    return result.then((value) => {
      expect(value).toBe(undefined);
      expect(dependent.reason).toBe("done");
    });
  });

  test("does not keep a source alive while it has not aborted", () => {
    let controller = new AbortController();
    const dependent = AbortSignal.any([controller.signal]);
    const ref = new WeakRef(controller.signal);
    controller = null;
    const result = new Promise((resolve) => {
      queueMicrotask(() => {});
      queueMicrotask(() => {
        Goccia.gc();
      });
      queueMicrotask(() => {
        Goccia.gc();
        resolve(ref.deref());
      });
    });
    return result.then((value) => {
      expect(value).toBe(undefined);
      expect(dependent.aborted).toBe(false);
    });
  });

  test("links to a dependent's sources, not to the dependent", () => {
    const controller = new AbortController();
    const inner = AbortSignal.any([controller.signal]);
    const outer = AbortSignal.any([inner]);
    controller.abort("reason");
    expect(outer.aborted).toBe(true);
    expect(outer.reason).toBe("reason");
  });

  test("rejects a member that is not an AbortSignal", () => {
    expect(() => AbortSignal.any([{}])).toThrow(TypeError);
  });

  test("converts its argument as a Web IDL sequence: an iterable object, each member checked as it comes", () => {
    expect(() => AbortSignal.any()).toThrow("1 argument required, but only 0 present.");
    // a string is iterable, but a sequence must be an object
    expect(() => AbortSignal.any("")).toThrow("cannot be converted to a sequence");
    expect(() => AbortSignal.any(5)).toThrow(TypeError);
    expect(() => AbortSignal.any({})).toThrow("cannot be converted to a sequence");
    // the iteration stops at the first member that is not an AbortSignal
    const log = [];
    const signal = new AbortController().signal;
    const items = { *[Symbol.iterator]() { log.push(1); yield signal; log.push(2); yield {}; log.push(3); yield signal; } };
    expect(() => AbortSignal.any(items)).toThrow("member is not of type 'AbortSignal'.");
    expect(log).toEqual([1, 2]);
    expect(AbortSignal.any(new Set([signal])).aborted).toBe(false);
  });
});
