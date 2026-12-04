/*---
description: structuredClone clones a Blob or File as a new one of the realm (File API, serialization steps)
features: [structuredClone, Blob, File]
---*/

describe("structuredClone of a Blob", () => {
  test("is a new Blob with the same bytes and type", async () => {
    const original = new Blob(["a\u0000\u{1F600}"], { type: "text/plain" });
    const clone = structuredClone(original);
    expect(clone).not.toBe(original);
    expect(clone instanceof Blob).toBe(true);
    expect(clone instanceof File).toBe(false);
    expect(Object.getPrototypeOf(clone)).toBe(Blob.prototype);
    expect(clone.size).toBe(original.size);
    expect(clone.type).toBe("text/plain");
    expect(await clone.text()).toBe("a\u0000\u{1F600}");
  });

  test("an empty Blob clones", () => {
    const clone = structuredClone(new Blob());
    expect(clone.size).toBe(0);
    expect(clone.type).toBe("");
  });

  test("a Blob that appears twice clones once", () => {
    const b = new Blob(["x"]);
    const clone = structuredClone({ a: b, list: [b] });
    expect(clone.a).toBe(clone.list[0]);
    expect(clone.a).not.toBe(b);
  });

  test("its own properties are not cloned", () => {
    const b = new Blob(["x"]);
    b.extra = 1;
    expect(structuredClone(b).extra).toBe(undefined);
  });

  test("a Blob clones after the global Blob is deleted", () => {
    const blob = new Blob(["x"]);
    const BlobInterface = globalThis.Blob;
    delete globalThis.Blob;
    try {
      const clone = structuredClone(blob);
      expect(clone instanceof BlobInterface).toBe(true);
      expect(clone.size).toBe(1);
    } finally {
      globalThis.Blob = BlobInterface;
    }
  });

  test("a Blob subclass instance clones as a Blob", () => {
    class MyBlob extends Blob {}
    const clone = structuredClone(new MyBlob(["ab"]));
    expect(Object.getPrototypeOf(clone)).toBe(Blob.prototype);
    expect(clone.size).toBe(2);
  });
});

describe("structuredClone of a File", () => {
  test("is a new File with the same bytes, type, name and lastModified", async () => {
    const original = new File(["foo"], "bar.txt", { type: "text/x-bar", lastModified: 42 });
    const clone = structuredClone(original);
    expect(clone).not.toBe(original);
    expect(Object.getPrototypeOf(clone)).toBe(File.prototype);
    expect(clone.name).toBe("bar.txt");
    expect(clone.lastModified).toBe(42);
    expect(clone.type).toBe("text/x-bar");
    expect(await clone.text()).toBe("foo");
  });

  test("a File subclass instance clones as a File", () => {
    class FileSubclass extends File {}
    const clone = structuredClone(new FileSubclass([], ""));
    expect(Object.getPrototypeOf(clone)).toBe(File.prototype);
  });
});
