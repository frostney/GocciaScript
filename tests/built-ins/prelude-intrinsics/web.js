/*---
description: The web prelude's TextEncoder, TextDecoder, DOMException, structuredClone, atob and btoa look up nothing a script can replace, beyond what their specifications read
features: [TextEncoder, TextDecoder, structuredClone, atob, btoa, DOMException, Blob, File]
---*/

import { ARRAY_ITERATION, expectClean, installTripwire } from "./helpers/tripwire.js";

const wire = installTripwire();
afterAll(() => wire.uninstall());

test("TextEncoder and TextDecoder", () => {
  const enc = expectClean(wire.construct("globalThis.TextEncoder"));
  wire.covers("TextEncoder.prototype", enc, [
    ["encoding", [], "utf-8"], ["encode", ["hé\u{1F600}"]], ["encodeInto", ["hi", new Uint8Array(4)], { read: 2, written: 2 }],
  ]);
  const dec = expectClean(wire.construct("globalThis.TextDecoder", " UTF-8 ", { fatal: false }));
  const bytes = new Uint8Array([0xEF, 0xBB, 0xBF, 0x68, 0xE2, 0x82]);
  wire.covers("TextDecoder.prototype", dec, [
    ["encoding", [], "utf-8"], ["fatal", [], false], ["ignoreBOM", [], false],
    ["decode", [bytes, { stream: true }], "h"], ["decode", [new Uint8Array([0xAC]).buffer], "€"],
    ["decode", [new DataView(new Uint8Array([0x61]).buffer)], "a"],
  ]);
  expect(["TextEncoder.prototype", "TextDecoder.prototype"].flatMap((o) => wire.uncovered(o))).toEqual([]);
});

test("atob, btoa and DOMException", () => {
  expect(expectClean(wire.invoke("globalThis.atob", undefined, " aGk= "))).toBe("hi");
  expect(expectClean(wire.invoke("globalThis.btoa", undefined, "hi"))).toBe("aGk=");
  const bad = wire.invoke("globalThis.atob", undefined, "*");
  expect(bad.threw).toBe(true);
  expect(bad.hits).toEqual([]);
  const e = expectClean(wire.construct("globalThis.DOMException", "m", "NotFoundError"));
  wire.covers("DOMException.prototype", e, [["name", [], "NotFoundError"], ["message", [], "m"], ["code", [], 8]]);
  expect(e.message).toBe("m");
  const sym = wire.construct("globalThis.DOMException", Symbol("m"));
  expect(sym.threw).toBe(true);
  expect(sym.error instanceof wire.original("globalThis.TypeError")).toBe(true);
  expect(sym.hits).toEqual([]);
});

test("structuredClone", () => {
  const source = {
    n: new Number(1), s: new String("s"), b: new Boolean(true), big: Object(1n), d: new Date(0), re: /a/gi,
    ab: new ArrayBuffer(2), ta: new Uint8Array([1, 2]), dv: new DataView(new ArrayBuffer(1)),
    m: new Map([[1, { x: 1 }]]), set: new Set([1]), arr: [1, , 3], err: new RangeError("r"),
    dom: new DOMException("d", "AbortError"), nested: { deep: [{}] },
    blob: new Blob(["b"], { type: "t/b" }), file: new File(["f"], "f", { lastModified: 1 }),
  };
  source.self = source;
  // an error's name is read through Get, and its message from its own property descriptor (HTML
  // StructuredSerializeInternal, error case)
  const r = expectClean(wire.invoke("globalThis.structuredClone", undefined, source), ["RangeError.prototype.name"]);
  expect(r.self).toBe(r);
  expect(r.m.get(1)).toEqual({ x: 1 });
  expect(r.re.flags).toBe("gi");
  expect(r.blob.size).toBe(1);
  expect(r.file.name).toBe("f");
  // a DOMException clones from its stored name and message, without prototype getter or property lookups
  const mutatedDom = new DOMException("d", "AbortError");
  delete mutatedDom.name;
  delete mutatedDom.message;
  const clonedMutatedDom = expectClean(wire.invoke("globalThis.structuredClone", undefined, mutatedDom));
  expect(clonedMutatedDom.name).toBe("AbortError");
  expect(clonedMutatedDom.message).toBe("d");
  // an error's cause is its own data property, read without a lookup
  const caused = expectClean(wire.invoke("globalThis.structuredClone", undefined, new Error("c", { cause: { inner: [1] } })),
    ["Error.prototype.name"]);
  expect(caused.cause).toEqual({ inner: [1] });
  // an error with no own message is not asked for the one it inherits
  const bare = expectClean(wire.invoke("globalThis.structuredClone", undefined, new Error()), ["Error.prototype.name"]);
  expect(Object.hasOwn(bare, "message")).toBe(false);
  // the transfer list converts as a sequence<object>, through its own iterator
  const buffer = new Uint8Array([7]).buffer;
  const moved = expectClean(wire.invoke("globalThis.structuredClone", undefined, { buffer, view: new Uint8Array(buffer) },
    { transfer: [buffer] }), ARRAY_ITERATION);
  expect(buffer.detached).toBe(true);
  expect(moved.view.buffer).toBe(moved.buffer);
  expect(moved.view[0]).toBe(7);
  const refused = wire.invoke("globalThis.structuredClone", undefined, new Headers());
  expect(refused.threw).toBe(true);
  // the refusal reads no property of the value: the error names its kind without a lookup a script can see
  expect(refused.hits).toEqual([]);
});
