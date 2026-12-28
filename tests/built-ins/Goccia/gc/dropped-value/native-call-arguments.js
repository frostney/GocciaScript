/*---
description: >
  A collection keeps what a native put past a callee's registers for a call it
  makes: super() in a constructor called from a constructor with more
  registers, while the parent constructs its object. structuredClone of a Blob
  and a File checks their brand, which such a super() stamps. CI runs this file
  with --gc-stress in each tier, where a collection at every allocation clears
  any register it should not.
features: [Goccia.gc]
---*/

describe("what a native put past a callee for its own call", () => {
  test("a Blob's clone", () => {
    const copy = structuredClone(new Blob(["foo"], { type: "text/x-bar" }));
    expect(copy.size).toBe(3);
    expect(copy.type).toBe("text/x-bar");
  });

  test("a File's clone", () => {
    const copy = structuredClone(new File(["foo"], "bar", { type: "text/x-bar", lastModified: 42 }));
    expect(copy.name).toBe("bar");
    expect(copy.lastModified).toBe(42);
    expect(copy.size).toBe(3);
  });
});
