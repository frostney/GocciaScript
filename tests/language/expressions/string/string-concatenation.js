/*---
description: String concatenation with + operator works correctly
features: [string-concatenation]
---*/

test("string concatenation", () => {
  expect("Hello" + " " + "World").toBe("Hello World");
  expect("Number: " + 42).toBe("Number: 42");
  expect("" + true).toBe("true");
  expect("Value: " + null).toBe("Value: null");
});

test("an integer is appended to a string in decimal", () => {
  const texts = [
    [0, "0"], [9, "9"], [10, "10"], [1023, "1023"], [1024, "1024"], [-0, "0"], [-1, "-1"], [-10, "-10"],
    [2147483647, "2147483647"], [-2147483647, "-2147483647"], [-2147483648, "-2147483648"],
    [2147483648, "2147483648"], [4294967296, "4294967296"], [1e21, "1e+21"], [1.5, "1.5"],
  ];
  for (const [value, text] of texts) {
    expect("k" + value).toBe("k" + text);
    expect(value + "k").toBe(text + "k");
    expect("" + value).toBe(text);
    expect(String(value)).toBe(text);
    expect(`${value}`).toBe(text);
    expect("x".repeat(300) + value).toBe("x".repeat(300) + text);
  }
});

test("a string built from an integer is the same property key as the literal", () => {
  const object = { k7: "seven", k5000: "five thousand" };
  const found = [7, 5000].map((n) => object["k" + n]);
  expect(found).toEqual(["seven", "five thousand"]);
  expect([10, 20, 30][String(1)]).toBe(20);
});
