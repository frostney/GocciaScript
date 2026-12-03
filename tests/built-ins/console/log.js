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
