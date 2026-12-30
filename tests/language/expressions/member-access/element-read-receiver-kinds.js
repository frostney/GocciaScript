/*---
description: |
  `object[index]` reads through one function whatever the receiver is: an array
  with holes, an array whose prototype has an indexed property, a typed array of
  each element type, a view of a buffer that shrinks and grows, a detached
  buffer, a plain object, a string and a proxy.
features: [computed-member-access, TypedArray]
---*/

const read = (object, index) => object[index];

test("arrays: elements, holes, and indexes out of range", () => {
  const list = [1, , "three"];
  expect(read(list, 0)).toBe(1);
  expect(read(list, 1)).toBe(undefined);
  expect(read(list, 2)).toBe("three");
  expect(read(list, 3)).toBe(undefined);
  expect(read(list, -1)).toBe(undefined);
  expect(read(list, 0.5)).toBe(undefined);
  expect(read(list, "2")).toBe("three");
  expect(read(list, "length")).toBe(3);
  expect(read(Object.freeze([4, 5]), 1)).toBe(5);
});

test("an array's hole reads its prototype", () => {
  const list = [1, , 3];
  Object.setPrototypeOf(list, { 1: "inherited", 7: "further" });
  expect(read(list, 1)).toBe("inherited");
  expect(read(list, 7)).toBe("further");
  expect(read(list, 2)).toBe(3);
});

test("typed arrays of each element type", () => {
  const buffer = new ArrayBuffer(16);
  new Uint8Array(buffer).set([255, 1, 128, 127, 0, 0, 192, 127, 0, 0, 0, 0, 0, 0, 240, 191]);
  expect(read(new Int8Array(buffer), 0)).toBe(-1);
  expect(read(new Uint8Array(buffer), 0)).toBe(255);
  expect(read(new Uint8ClampedArray(buffer), 2)).toBe(128);
  expect(read(new Int16Array(buffer), 7)).toBe(-16400);
  expect(read(new Uint16Array(buffer), 7)).toBe(49136);
  expect(read(new Int32Array(buffer), 3)).toBe(-1074790400);
  expect(read(new Uint32Array(buffer), 3)).toBe(3220176896);
  expect(read(new Float16Array(buffer), 7)).toBe(-1.984375);
  expect(read(new Float32Array(buffer), 1)).toBe(NaN);
  expect(read(new Float64Array(buffer), 1)).toBe(-1);
  expect(read(new BigInt64Array(buffer), 1)).toBe(-4616189618054758400n);
  expect(read(new BigUint64Array(buffer), 1)).toBe(13830554455654793216n);
  expect(read(new Uint8Array(buffer, 2, 2), 0)).toBe(128);
  expect(read(new Uint8Array(buffer, 2, 2), 2)).toBe(undefined);
  expect(read(new Uint8Array(buffer), -1)).toBe(undefined);
  expect(read(new Uint8Array(0), 0)).toBe(undefined);
});

test("a view of a buffer that shrinks, grows and is detached", () => {
  const buffer = new ArrayBuffer(4, { maxByteLength: 8 });
  const view = new Int16Array(buffer);
  view[1] = -7;
  expect(read(view, 1)).toBe(-7);
  buffer.resize(2);
  expect(read(view, 1)).toBe(undefined);
  buffer.resize(8);
  expect(read(view, 1)).toBe(0);
  expect(read(view, 3)).toBe(0);
  const moved = new Uint8Array([9]);
  expect(read(moved, 0)).toBe(9);
  structuredClone(moved.buffer, { transfer: [moved.buffer] });
  expect(read(moved, 0)).toBe(undefined);
});

test("objects, strings, proxies and nullish receivers", () => {
  expect(read({ 1: "one" }, 1)).toBe("one");
  expect(read({ 1: "one" }, 2)).toBe(undefined);
  expect(read("abc", 1)).toBe("b");
  expect(read(5, 1)).toBe(undefined);
  expect(read(new Proxy([7, 8], {}), 1)).toBe(8);
  expect(() => read(undefined, 1)).toThrow(TypeError);
  expect(() => read(null, 1)).toThrow(TypeError);
});
