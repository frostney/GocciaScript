/*---
description: Headers' methods throw a TypeError for a missing argument before they convert any (Web IDL)
features: [Headers]
---*/

// a value whose conversion to a string is recorded in log
const recorded = (log, name, value) => ({ toString() { log.push(name); return value; } });

describe("Headers' required arguments", () => {
  test("append and set require two arguments", () => {
    for (const method of ["append", "set"]) {
      const h = new Headers({ a: "1" });
      expect(() => h[method]()).toThrow(TypeError);
      expect(() => h[method]()).toThrow(`Failed to execute '${method}' on 'Headers': 2 arguments required, but only 0 present.`);
      expect(() => h[method]("b")).toThrow("2 arguments required, but only 1 present.");
      expect([...h]).toEqual([["a", "1"]]);
    }
  });

  test("get, has and delete require one argument", () => {
    for (const method of ["get", "has", "delete"]) {
      const h = new Headers({ a: "1" });
      expect(() => h[method]()).toThrow(TypeError);
      expect(() => h[method]()).toThrow(`Failed to execute '${method}' on 'Headers': 1 argument required, but only 0 present.`);
      expect([...h]).toEqual([["a", "1"]]);
    }
  });

  test("forEach requires its callback", () => {
    expect(() => new Headers().forEach()).toThrow("Failed to execute 'forEach' on 'Headers': 1 argument required, but only 0 present.");
  });

  test("a missing argument throws before the given one converts", () => {
    const log = [];
    const h = new Headers();
    expect(() => h.append(recorded(log, "name", "b"))).toThrow(TypeError);
    expect(() => h.set(recorded(log, "name", "b"))).toThrow(TypeError);
    expect(log).toEqual([]);
  });

  test("an undefined argument is given: it converts to the string \"undefined\"", () => {
    const h = new Headers();
    h.append(undefined, undefined);
    expect([...h]).toEqual([["undefined", "undefined"]]);
    expect(h.get(undefined)).toBe("undefined");
    expect(h.has(undefined)).toBe(true);
    h.set(undefined, "x");
    expect(h.get("undefined")).toBe("x");
    h.delete(undefined);
    expect([...h]).toEqual([]);
  });

  test("the arguments convert in order, each once, after the count is checked", () => {
    const log = [];
    const h = new Headers();
    h.append(recorded(log, "name", "b"), recorded(log, "value", "2"));
    expect(log).toEqual(["name", "value"]);
    expect(h.get("b")).toBe("2");
  });

  test("the receiver is checked before the argument count", () => {
    expect(() => Headers.prototype.append.call({})).toThrow("Illegal invocation");
    expect(() => Headers.prototype.get.call(undefined)).toThrow("Illegal invocation");
  });

  test("a method's length is its required argument count", () => {
    const lengths = { append: 2, delete: 1, get: 1, getSetCookie: 0, has: 1, set: 2, forEach: 1 };
    for (const [name, length] of Object.entries(lengths)) expect(Headers.prototype[name].length).toBe(length);
  });
});
