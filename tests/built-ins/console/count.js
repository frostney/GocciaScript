test("console.count exists and returns undefined", () => {
  expect(typeof console.count).toBe("function");
  expect(console.count("test-label")).toBeUndefined();
  expect(console.count("test-label")).toBeUndefined();
});

test("console.count's label converts as a DOMString: a Symbol is a TypeError, a label object's toString runs once", () => {
  expect(() => console.count(Symbol("c"))).toThrow(TypeError);
  expect(() => console.count(Object(Symbol("c")))).toThrow(TypeError);
  let calls = 0;
  console.count({ toString() { calls++; return "converted-count"; } });
  expect(calls).toBe(1);
});
