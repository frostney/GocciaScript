/*---
description: Promise.allKeyed follows Await Dictionary semantics
features: [Promise]
---*/

describe("Promise.allKeyed", () => {
  test("reads the constructor resolve method once", () => {
    const originalResolve = Promise.resolve;
    let getCount = 0;
    let callCount = 0;

    Object.defineProperty(Promise, "resolve", {
      configurable: true,
      get() {
        getCount += 1;
        return (value) => {
          callCount += 1;
          return originalResolve.call(Promise, value);
        };
      },
    });

    Promise.allKeyed({ first: 1, second: 2 });
    expect(getCount).toBe(1);
    expect(callCount).toBe(2);

    Object.defineProperty(Promise, "resolve", {
      configurable: true,
      writable: true,
      value: originalResolve,
    });
  });

  test("allKeyed hands the constructor an anonymous executor of length 2", () => {
    let executor;
    class Constructor {
      constructor(e) {
        executor = e;
        e(() => {}, () => {});
      }
    }
    Constructor.resolve = (value) => value;
    Promise.allKeyed.call(Constructor, {});
    expect(executor.name).toBe("");
    expect(executor.length).toBe(2);
  });

  test("allKeyed's executor throws a TypeError when called once its functions are set", () => {
    let second;
    class Constructor {
      constructor(e) {
        e(() => {}, () => {});
        second = () => e(() => {}, () => {});
      }
    }
    Constructor.resolve = (value) => value;
    Promise.allKeyed.call(Constructor, {});
    expect(second).toThrow(TypeError);
  });
});
