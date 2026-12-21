/*---
description: the ErrorEvent constructor and its init dictionary (HTML § 8.1.4.7)
features: [ErrorEvent, Event]
---*/

describe("ErrorEvent", () => {
  test("carries its init dictionary", () => {
    const error = new Error("boom");
    const event = new ErrorEvent("error", {
      message: "m",
      filename: "f.js",
      lineno: 3,
      colno: 4,
      error,
      cancelable: true,
    });
    expect(event instanceof Event).toBe(true);
    expect(event.message).toBe("m");
    expect(event.filename).toBe("f.js");
    expect(event.lineno).toBe(3);
    expect(event.colno).toBe(4);
    expect(event.error).toBe(error);
    expect(event.cancelable).toBe(true);
    expect(Object.prototype.toString.call(event)).toBe("[object ErrorEvent]");
  });

  test("defaults its members", () => {
    const event = new ErrorEvent("error");
    expect(event.message).toBe("");
    expect(event.filename).toBe("");
    expect(event.lineno).toBe(0);
    expect(event.colno).toBe(0);
    expect(event.error).toBe(undefined);
  });

  test("needs a type", () => {
    expect(() => new ErrorEvent()).toThrow(TypeError);
  });

  test("converts each member before it reads the next, in lexicographic order", () => {
    const order = [];
    const init = {
      get colno() {
        order.push("colno");
        return {
          valueOf() {
            order.push("colno valueOf");
            init.filenameValue = "changed.js";
            return 7;
          },
        };
      },
      get error() {
        order.push("error");
        return 1;
      },
      filenameValue: "first.js",
      get filename() {
        order.push("filename");
        return this.filenameValue;
      },
      get lineno() {
        order.push("lineno");
        return 2;
      },
      get message() {
        order.push("message");
        return "m";
      },
    };
    const event = new ErrorEvent("error", init);
    expect(order).toEqual(["colno", "colno valueOf", "error", "filename", "lineno", "message"]);
    expect(event.filename).toBe("changed.js");
    expect(event.colno).toBe(7);
  });

  test("throws for the first member that does not convert, before reading the later ones", () => {
    const read = [];
    const init = {
      colno: Symbol("c"),
      get message() {
        read.push("message");
        throw new RangeError("later");
      },
    };
    expect(() => new ErrorEvent("error", init)).toThrow(TypeError);
    expect(read).toEqual([]);
  });

  test("refuses a BigInt line or column, as unsigned long converts with ToNumber", () => {
    expect(() => new ErrorEvent("error", { colno: 1n })).toThrow(TypeError);
    expect(() => new ErrorEvent("error", { lineno: 1n })).toThrow(TypeError);
  });

  test("truncates line and column modulo 2^32", () => {
    const event = new ErrorEvent("error", { lineno: 4294967297.9, colno: -1 });
    expect(event.lineno).toBe(1);
    expect(event.colno).toBe(4294967295);
  });

  test("makes the filename a USVString and leaves the message a DOMString", () => {
    const event = new ErrorEvent("error", { filename: "a\uD800b", message: "c\uD800d" });
    expect(event.filename).toBe("a\uFFFDb");
    expect(event.message).toBe("c\uD800d");
  });
});
