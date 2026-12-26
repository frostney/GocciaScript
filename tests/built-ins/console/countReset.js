test("console.countReset exists and returns undefined", () => {
  expect(typeof console.countReset).toBe("function");
  expect(console.countReset("test-label")).toBeUndefined();
});

test("console.countReset's label converts as a DOMString: a Symbol is a TypeError, a label object's toString runs once", () => {
  expect(() => console.countReset(Symbol("c"))).toThrow(TypeError);
  expect(() => console.countReset(Object(Symbol("c")))).toThrow(TypeError);
  let calls = 0;
  console.countReset({ toString() { calls++; return "converted-countReset"; } });
  expect(calls).toBe(1);
});
