test("console.timeEnd exists and returns undefined", () => {
  expect(typeof console.timeEnd).toBe("function");
  console.time("test-timer");
  expect(console.timeEnd("test-timer")).toBeUndefined();
});

test("console.timeEnd's label converts as a DOMString: a Symbol is a TypeError, a label object's toString runs once", () => {
  expect(() => console.timeEnd(Symbol("c"))).toThrow(TypeError);
  expect(() => console.timeEnd(Object(Symbol("c")))).toThrow(TypeError);
  let calls = 0;
  console.timeEnd({ toString() { calls++; return "converted-timeEnd"; } });
  expect(calls).toBe(1);
});
