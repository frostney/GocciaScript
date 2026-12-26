/*---
description: A snapshot matcher whose property shape does not match the received value formats nothing, so no snapshot serializer runs, as in Vitest 4.1.10
features: [toMatchInlineSnapshot, expect.addSnapshotSerializer]
---*/

// a serializer for objects with a "plain" key that counts each call of its test and serialize, and one that throws
const calls = { test: 0, serialize: 0 };
expect.addSnapshotSerializer({
  test: (v) => {
    calls.test++;
    return v !== null && typeof v === "object" && "plain" in v;
  },
  serialize: () => {
    calls.serialize++;
    return "S";
  },
});
expect.addSnapshotSerializer({
  test: (v) => v !== null && typeof v === "object" && "throwing" in v,
  serialize: () => {
    throw new Error("serializer threw");
  },
});

const message = (fn) => {
  try {
    fn();
  } catch (e) {
    return String(e.message);
  }
  return null;
};

describe("a property shape that does not match", () => {
  test("runs no serializer and reports the mismatch", () => {
    calls.test = 0;
    calls.serialize = 0;
    const text = message(() => expect({ plain: 1 }).toMatchInlineSnapshot({ plain: 2 }, "ignored"));
    expect([calls.test, calls.serialize, text]).toEqual([0, 0, "Snapshot properties mismatched"]);
  });

  test("reports the mismatch where a serializer would throw", () => {
    const text = message(() => expect({ throwing: 1 }).toMatchInlineSnapshot({ throwing: 2 }, "ignored"));
    expect(text).toBe("Snapshot properties mismatched");
  });

  test("reports the mismatch without an inline snapshot", () => {
    calls.serialize = 0;
    const text = message(() => expect({ plain: 1 }).toMatchInlineSnapshot({ plain: expect.any(String) }));
    expect([calls.serialize, text]).toEqual([0, "Snapshot properties mismatched"]);
  });
});

describe("a property shape that matches", () => {
  test("formats the value through the serializer", () => {
    calls.serialize = 0;
    expect({ plain: 1 }).toMatchInlineSnapshot({ plain: expect.any(Number) }, `S`);
    expect(calls.serialize).toBe(1);
  });

  test("fails with a throwing serializer's own error", () => {
    const text = message(() => expect({ throwing: 1 }).toMatchInlineSnapshot({ throwing: 1 }, `"ignored"`));
    expect(text).toBe("serializer threw");
  });
});
