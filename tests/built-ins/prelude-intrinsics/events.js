/*---
description: The events prelude's Event, CustomEvent, ErrorEvent, EventTarget, AbortController and AbortSignal, reportError and the global onerror look up nothing a script can replace
features: [EventTarget, AbortController, ErrorEvent, reportError]
---*/

import { ARRAY_ITERATION, expectClean, installTripwire } from "./helpers/tripwire.js";

const wire = installTripwire();
afterAll(() => wire.uninstall());

test("Event", () => {
  const e = expectClean(wire.construct("globalThis.Event", "x", { bubbles: true, cancelable: true }));
  wire.covers("Event.prototype", e, [
    ["type", [], "x"], ["target", [], null], ["srcElement", [], null], ["currentTarget", [], null], ["eventPhase", [], 0],
    ["bubbles", [], true], ["cancelable", [], true], ["composed", [], false], ["defaultPrevented", [], false],
    ["returnValue", [], true], ["cancelBubble", [], false], ["timeStamp", []],
    ["composedPath", [], []], ["stopPropagation", []], ["stopImmediatePropagation", []], ["preventDefault", []],
    ["initEvent", ["y", false, false]],
  ]);
  // isTrusted is each event's own accessor, not the prototype's
  expect(expectClean(wire.watch(() => e.isTrusted))).toBe(false);
});

test("CustomEvent", () => {
  const e = expectClean(wire.construct("globalThis.CustomEvent", "x", { detail: 1 }));
  wire.covers("CustomEvent.prototype", e, [["detail", [], 1], ["initCustomEvent", ["y", false, false, 2]], ["detail", [], 2]]);
});

test("EventTarget", () => {
  const t = expectClean(wire.construct("globalThis.EventTarget"));
  const seen = [];
  const listener = () => { seen[seen.length] = "a"; };
  const once = { handleEvent() { seen[seen.length] = "once a"; } };
  const controller = new AbortController();
  wire.covers("EventTarget.prototype", t, [
    ["addEventListener", ["a", listener]], ["addEventListener", ["a", listener]],
    ["addEventListener", ["a", once, { once: true, passive: true, signal: controller.signal }]],
    ["dispatchEvent", [new Event("a")], true], ["dispatchEvent", [new Event("a")], true],
    ["removeEventListener", ["a", listener]], ["dispatchEvent", [new Event("a")], true],
  ]);
  expect(seen).toEqual(["a", "once a", "a"]);
});

test("ErrorEvent, reportError and onerror", () => {
  const error = new TypeError("boom");
  const e = expectClean(wire.construct("globalThis.ErrorEvent", "error", { message: "m", filename: "f.js", lineno: 3, colno: 4, error }));
  wire.covers("ErrorEvent.prototype", e, [
    ["message", [], "m"], ["filename", [], "f.js"], ["lineno", [], 3], ["colno", [], 4], ["error", [], error],
  ]);
  const seen = [];
  // the global object is read before the watched calls, which would record reading globalThis
  const global = globalThis;
  const setOnerror = Object.getOwnPropertyDescriptor(global, "onerror").set;
  // the handler cancels the event by returning true, so the reported error stays handled
  expectClean(wire.watch(() => wire.call(setOnerror, global, (message) => { seen[seen.length] = message; return true; })));
  expectClean(wire.invoke("globalThis.reportError", undefined, error));
  // a listener's exception is reported the same way
  const t = new EventTarget();
  t.addEventListener("x", () => { throw error; });
  expect(expectClean(wire.invoke("EventTarget.prototype.dispatchEvent", t, new Event("x")))).toBe(true);
  expectClean(wire.watch(() => wire.call(setOnerror, global, null)));
  // the tripwire makes TypeError.prototype.name an accessor, which the report never calls: the name read is Error
  expect(seen).toEqual(["Uncaught Error: boom", "Uncaught Error: boom"]);
  expect(wire.uncovered("ErrorEvent.prototype")).toEqual([]);
});

test("AbortController and AbortSignal", () => {
  const c = expectClean(wire.construct("globalThis.AbortController"));
  const signal = c.signal;
  const fired = [];
  signal.addEventListener("abort", () => { fired[fired.length] = "listener"; });
  wire.covers("AbortSignal.prototype", signal, [
    ["onabort", [], null], ["aborted", [], false], ["reason", [], undefined], ["throwIfAborted", []],
  ]);
  const setOnabort = Object.getOwnPropertyDescriptor(AbortSignal.prototype, "onabort").set;
  expectClean(wire.watch(() => wire.call(setOnabort, signal, () => { fired[fired.length] = "onabort"; })));
  const any = expectClean(wire.invoke("AbortSignal.any", AbortSignal, [signal]), ARRAY_ITERATION);
  wire.covers("AbortController.prototype", c, [["signal", [], signal], ["abort", ["why"]]]);
  expect(fired).toEqual(["listener", "onabort"]);
  expect(any.reason).toBe("why");
  expectClean(wire.watch(() => wire.call(setOnabort, signal, null)));
  expect(expectClean(wire.invoke("AbortSignal.abort", AbortSignal, "r")).reason).toBe("r");
  // the largest timeout, which no run reaches: the getter aborts a signal whose deadline has passed when it is read
  // (ADR 0104), and a stressed run can take longer than any short timeout between the call and the check (#2362)
  expect(expectClean(wire.invoke("AbortSignal.timeout", AbortSignal, Number.MAX_SAFE_INTEGER)).aborted).toBe(false);
  const owners = ["Event.prototype", "CustomEvent.prototype", "EventTarget.prototype", "AbortSignal", "AbortSignal.prototype", "AbortController.prototype"];
  expect(owners.flatMap((o) => wire.uncovered(o))).toEqual([]);
});
