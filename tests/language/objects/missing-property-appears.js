/*---
description: >
  A read that found no property sees the property as soon as it exists: on the
  object, on its prototype, through a getter or through a Proxy. Each test reads
  often enough that the read is compiled and its result cached.
features: [objects, prototypes, Proxy]
---*/

const times = Array.from({ length: 300 });

// Reads the missing property until its absence is cached, then returns the last result.
const warm = (read, object) => {
  let result = "not read";
  for (const _ of times) result = read(object);
  return result;
};

const removeAll = (object) => {
  for (const key of Object.keys(object)) delete object[key];
};

describe("a property that appears after a read did not find it", () => {
  test("on the object itself, and gone again after delete", () => {
    const read = (o) => o.late;
    const object = { x: 1 };

    expect(warm(read, object)).toBeUndefined();
    object.late = "own";
    expect(read(object)).toBe("own");
    expect(read({ x: 1 })).toBeUndefined();
    delete object.late;
    expect(warm(read, object)).toBeUndefined();
    object.late = "again";
    expect(read(object)).toBe("again");
  });

  test("on the prototype", () => {
    const read = (o) => o.late;
    const prototype = { y: 2 };
    const object = { __proto__: prototype, x: 1 };

    expect(warm(read, object)).toBeUndefined();
    prototype.late = "inherited";
    expect(read(object)).toBe("inherited");
    delete prototype.late;
    expect(warm(read, object)).toBeUndefined();
  });

  test("on a prototype further up", () => {
    const read = (o) => o.late;
    const root = { z: 3 };
    const middle = { __proto__: root, y: 2 };
    const object = { __proto__: middle, x: 1 };

    expect(warm(read, object)).toBeUndefined();
    root.late = "root";
    expect(read(object)).toBe("root");
    middle.late = "middle";
    expect(read(object)).toBe("middle");
  });

  test("on Object.prototype", () => {
    const read = (o) => o.lateOnObjectPrototype;
    const object = { x: 1 };

    expect(warm(read, object)).toBeUndefined();
    let seen;
    try {
      Object.prototype.lateOnObjectPrototype = "everywhere";
      seen = read(object);
    } finally {
      delete Object.prototype.lateOnObjectPrototype;
    }
    expect(seen).toBe("everywhere");
    expect(read(object)).toBeUndefined();
  });

  test("as a getter on the prototype, called with the receiver", () => {
    const read = (o) => o.late;
    const prototype = { y: 2 };
    const object = { __proto__: prototype, x: 1 };

    expect(warm(read, object)).toBeUndefined();
    Object.defineProperty(prototype, "late", {
      configurable: true,
      get() {
        return this.x;
      },
    });
    expect(read(object)).toBe(1);
    object.x = 5;
    expect(read(object)).toBe(5);
  });

  test("as a getter on the object", () => {
    const read = (o) => o.late;
    const object = { x: 1 };

    expect(warm(read, object)).toBeUndefined();
    Object.defineProperty(object, "late", { get: () => "from the getter" });
    expect(read(object)).toBe("from the getter");
  });

  test("through a Proxy that becomes the prototype", () => {
    const read = (o) => o.late;
    const prototype = { y: 2 };
    const object = { __proto__: prototype, x: 1 };
    const seen = [];

    expect(warm(read, object)).toBeUndefined();
    Object.setPrototypeOf(
      prototype,
      new Proxy(
        {},
        {
          get(target, key, receiver) {
            seen.push([key, receiver === object]);
            return "trapped";
          },
        },
      ),
    );
    expect(read(object)).toBe("trapped");
    expect(read(object)).toBe("trapped");
    expect(seen).toEqual([
      ["late", true],
      ["late", true],
    ]);
  });

  test("through a Proxy whose target gets the property", () => {
    const read = (o) => o.late;
    const target = { x: 1 };
    const proxy = new Proxy(target, {});

    expect(warm(read, proxy)).toBeUndefined();
    target.late = "from the target";
    expect(read(proxy)).toBe("from the target");
  });

  test("on another prototype that takes the first one's place", () => {
    const read = (o) => o.late;
    const object = { __proto__: { y: 2 }, x: 1 };

    expect(warm(read, object)).toBeUndefined();
    Object.setPrototypeOf(object, { late: "replaced" });
    expect(read(object)).toBe("replaced");
  });

  test("on an object and on a prototype with many deleted keys", () => {
    const read = (o) => o.late;
    const many = Object.fromEntries(times.map((_, i) => [`key${i}`, i]));
    const prototype = { ...many };
    const object = { __proto__: prototype, ...many };
    removeAll(prototype);
    removeAll(object);

    expect(warm(read, object)).toBeUndefined();
    prototype.late = "inherited";
    expect(read(object)).toBe("inherited");
    object.late = "own";
    expect(read(object)).toBe("own");
  });

  test("on an object without a prototype", () => {
    const read = (o) => o.late;
    const object = Object.create(null);

    expect(warm(read, object)).toBeUndefined();
    object.late = "own";
    expect(read(object)).toBe("own");
  });

  test("on a class's prototype, for an instance and for the class", () => {
    const read = (o) => o.late;
    class Base {}
    class Derived extends Base {}
    const instance = new Derived();

    expect(warm(read, instance)).toBeUndefined();
    expect(warm(read, Derived)).toBeUndefined();
    Base.prototype.late = "method place";
    expect(read(instance)).toBe("method place");
    expect(read(Derived)).toBeUndefined();
    Base.late = "static place";
    expect(read(Derived)).toBe("static place");
    expect(read(instance)).toBe("method place");
  });

  test("where one read sees objects of many shapes", () => {
    for (const count of [2, 3, 4, 5, 8]) {
      const read = (o) => o.late;
      const objects = Array.from({ length: count }, (_, i) => ({
        [`only${i}`]: i,
      }));

      for (const object of objects) expect(warm(read, object)).toBeUndefined();
      objects.at(-1).late = "last";
      expect(objects.map(read)).toEqual([
        ...Array.from({ length: count - 1 }),
        "last",
      ]);
      objects[0].late = "first";
      expect(read(objects[0])).toBe("first");
    }
  });

  test("in a pattern with a default", () => {
    const read = ({ x, late = "default" }) => `${x} ${late}`;
    const prototype = { y: 2 };
    const object = { __proto__: prototype, x: 1 };

    expect(warm(read, object)).toBe("1 default");
    prototype.late = "inherited";
    expect(read(object)).toBe("1 inherited");
    object.late = undefined;
    expect(read(object)).toBe("1 default");
  });
});
