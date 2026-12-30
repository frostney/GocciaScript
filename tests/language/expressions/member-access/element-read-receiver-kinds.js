/*---
description: |
  `object[index]` reads through one function whatever the receiver is: an array
  with holes, an array whose prototype has an indexed property, a typed array of
  each element type, a view of a buffer that shrinks and grows, a detached
  buffer, a plain object, a string and a proxy.
features: [computed-member-access, TypedArray]
---*/

const read = (object, index) => object[index];

const list = [1, , "three"];

test.each([
  ["an element", list, 0, 1],
  ["a hole", list, 1, undefined],
  ["the element after a hole", list, 2, "three"],
  ["an index past the end", list, 3, undefined],
  ["a negative index", list, -1, undefined],
  ["a fractional index", list, 0.5, undefined],
  ["an index as a string", list, "2", "three"],
  ["the length", list, "length", 3],
  ["an element of a frozen array", Object.freeze([4, 5]), 1, 5],
])("an array: %s", (name, object, index, expected) => {
  expect(read(object, index)).toBe(expected);
});

test.each([
  ["a hole", 1, "inherited"],
  ["an index past the end", 7, "further"],
  ["an element", 2, 3],
])("an array whose prototype has indexed properties: %s", (name, index, expected) => {
  const inheriting = [1, , 3];
  Object.setPrototypeOf(inheriting, { 1: "inherited", 2: "hidden", 7: "further" });
  expect(read(inheriting, index)).toBe(expected);
});

const buffer = new ArrayBuffer(16);
new Uint8Array(buffer).set([255, 1, 128, 127, 0, 0, 192, 127, 0, 0, 0, 0, 0, 0, 240, 191]);

test.each([
  ["Int8Array", new Int8Array(buffer), 0, -1],
  ["Uint8Array", new Uint8Array(buffer), 0, 255],
  ["Uint8ClampedArray", new Uint8ClampedArray(buffer), 2, 128],
  ["Int16Array", new Int16Array(buffer), 7, -16400],
  ["Uint16Array", new Uint16Array(buffer), 7, 49136],
  ["Int32Array", new Int32Array(buffer), 3, -1074790400],
  ["Uint32Array", new Uint32Array(buffer), 3, 3220176896],
  ["Float16Array", new Float16Array(buffer), 7, -1.984375],
  ["Float32Array holding NaN", new Float32Array(buffer), 1, NaN],
  ["Float64Array", new Float64Array(buffer), 1, -1],
  ["BigInt64Array", new BigInt64Array(buffer), 1, -4616189618054758400n],
  ["BigUint64Array", new BigUint64Array(buffer), 1, 13830554455654793216n],
  ["Uint8Array with an offset", new Uint8Array(buffer, 2, 2), 0, 128],
  ["Uint8Array with an offset, past its end", new Uint8Array(buffer, 2, 2), 2, undefined],
  ["Uint8Array at a negative index", new Uint8Array(buffer), -1, undefined],
  ["empty Uint8Array", new Uint8Array(0), 0, undefined],
])("a typed array: %s", (name, object, index, expected) => {
  expect(read(object, index)).toBe(expected);
});

const resizableView = () => {
  const view = new Int16Array(new ArrayBuffer(4, { maxByteLength: 8 }));
  view[1] = -7;
  return view;
};

test("a view of a resizable buffer", () => {
  expect(read(resizableView(), 1)).toBe(-7);
});

test("a view of a buffer that has shrunk", () => {
  const view = resizableView();
  view.buffer.resize(2);
  expect(read(view, 1)).toBe(undefined);
});

test("a view of a buffer that has grown", () => {
  const view = resizableView();
  view.buffer.resize(8);
  expect([read(view, 1), read(view, 3)]).toEqual([-7, 0]);
});

test("a view of a detached buffer", () => {
  const view = new Uint8Array([9]);
  expect(read(view, 0)).toBe(9);
  structuredClone(view.buffer, { transfer: [view.buffer] });
  expect(read(view, 0)).toBe(undefined);
});

test.each([
  ["an object's property", { 1: "one" }, 1, "one"],
  ["a property an object lacks", { 1: "one" }, 2, undefined],
  ["a string", "abc", 1, "b"],
  ["a Number", 5, 1, undefined],
  ["a proxy", new Proxy([7, 8], {}), 1, 8],
])("another receiver: %s", (name, object, index, expected) => {
  expect(read(object, index)).toBe(expected);
});

test.each([[undefined], [null]])("%s throws a TypeError", (object) => {
  expect(() => read(object, 1)).toThrow(TypeError);
});
