import { watchedValues } from "./helpers/watched-values.js";

test("console.log exists and returns undefined", () => {
  expect(typeof console.log).toBe("function");
  expect(console.log("test")).toBeUndefined();
});

test("console.log handles prototype-less objects", () => {
  expect(console.log(Object.create(null))).toBeUndefined();
});

test("console.log handles prototype-less objects with properties", () => {
  const obj = Object.create(null);
  obj.a = 1;
  obj.b = "hello";
  expect(console.log(obj)).toBeUndefined();
});

test("console.log does not invoke user toString on objects", () => {
  let called = false;
  const obj = { toString() { called = true; return "custom"; } };
  console.log(obj);
  expect(called).toBe(false);
});

test("console.log handles Symbol values", () => {
  expect(console.log(Symbol("test"))).toBeUndefined();
});

test("console.log handles circular references without crashing", () => {
  const obj = { a: 1 };
  obj.self = obj;
  expect(console.log(obj)).toBeUndefined();
});

test("console.log handles deeply nested objects", () => {
  const obj = {
    a: { b: { c: { d: { e: { f: { g: { h: "deep" } } } } } } },
  };
  expect(console.log(obj)).toBeUndefined();
});

test("console.log handles typed arrays, buffers, and DataView", () => {
  const buf = new ArrayBuffer(4);
  const u8 = new Uint8Array(buf);
  u8.set([0xde, 0xad, 0xbe, 0xef]);
  const detached = new ArrayBuffer(4);
  const detachedView = new DataView(detached);
  const detachedTyped = new Uint8Array(detached);
  detached.transfer();
  const circularBuf = new ArrayBuffer(2);
  circularBuf.self = circularBuf;

  expect(console.log(u8)).toBeUndefined();
  expect(console.log(new Uint8Array(0))).toBeUndefined();
  expect(console.log(new BigInt64Array([-1n, 42n]))).toBeUndefined();
  expect(console.log(new Float32Array([-0, NaN, Infinity]))).toBeUndefined();
  expect(console.log(new Uint8Array(105))).toBeUndefined();
  expect(console.log(detachedTyped)).toBeUndefined();
  expect(console.log(buf)).toBeUndefined();
  expect(console.log(detached)).toBeUndefined();
  expect(console.log(circularBuf)).toBeUndefined();
  expect(console.log(new SharedArrayBuffer(4))).toBeUndefined();
  expect(console.log(new DataView(buf, 1, 2))).toBeUndefined();
  expect(console.log(detachedView)).toBeUndefined();
});

test("console.log runs no getter, setter or Proxy trap of what it prints (#2834)", () => {
  const { values, ran } = watchedValues();
  console.log(...values);
  expect(ran).toEqual([]);
});

test("console.log prints a web interface's prototype, whose getters refuse it, without raising", () => {
  // each getter throws for a receiver that is not an instance (#2834)
  const prototypes = [URL.prototype, URLSearchParams.prototype, DOMException.prototype, Blob.prototype, File.prototype,
    Response.prototype, TextEncoder.prototype, TextDecoder.prototype];
  for (const p of prototypes) {
    expect(console.log(p)).toBeUndefined();
    expect(console.log({ inner: p }, [p])).toBeUndefined();
  }
});

test("console.log prints a Date, a RegExp, a boxed primitive, holes and cycles without raising", () => {
  // the printed text is pinned by scripts/test-cli.ts, which reads the process output
  const o = { a: 1 };
  o.self = o;
  const a = [1];
  a[10] = 2;
  a.push(a);
  expect(console.log(new Date(0), new Date(NaN), /x/g, Object(1), Object("ab"), Object(true), Object(1n),
    Object(Symbol("s")), [1, , 3], a, { "a b": 1 }, o)).toBeUndefined();
});
