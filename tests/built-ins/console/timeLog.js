test("console.timeLog exists and returns undefined", () => {
  expect(typeof console.timeLog).toBe("function");
  console.time("log-timer");
  expect(console.timeLog("log-timer")).toBeUndefined();
  console.timeEnd("log-timer");
});

test("console.timeLog's label converts as a DOMString: a Symbol is a TypeError, a label object's toString runs once", () => {
  expect(() => console.timeLog(Symbol("c"))).toThrow(TypeError);
  expect(() => console.timeLog(Object(Symbol("c")))).toThrow(TypeError);
  let calls = 0;
  console.timeLog({ toString() { calls++; return "converted-timeLog"; } });
  expect(calls).toBe(1);
});
