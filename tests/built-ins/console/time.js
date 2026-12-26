test("console.time exists and returns undefined", () => {
  expect(typeof console.time).toBe("function");
  expect(console.time("test-timer")).toBeUndefined();
});

test("console.time's label converts as a DOMString: a Symbol is a TypeError, a label object's toString runs once", () => {
  expect(() => console.time(Symbol("c"))).toThrow(TypeError);
  expect(() => console.time(Object(Symbol("c")))).toThrow(TypeError);
  let calls = 0;
  console.time({ toString() { calls++; return "converted-time"; } });
  expect(calls).toBe(1);
});
