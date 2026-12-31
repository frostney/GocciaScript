/*---
description: a constructor given a long list where the stack has no room for it left
features: [Reflect, Proxy]
---*/

const list = Array.from({ length: 1000000 }, () => 1);

// Calls `last` in a call that is `limit` deep. The locals make the values on the stack run out before the calls do.
let deepest = 0;
const down = (depth, limit, last) => {
  if (depth > deepest) {
    deepest = depth;
  }
  if (depth === limit) {
    return last();
  }
  const
      v0 = depth, v1 = depth, v2 = depth, v3 = depth, v4 = depth, v5 = depth, v6 = depth, v7 = depth,
      v8 = depth, v9 = depth, v10 = depth, v11 = depth, v12 = depth, v13 = depth, v14 = depth, v15 = depth,
      v16 = depth, v17 = depth, v18 = depth, v19 = depth, v20 = depth, v21 = depth, v22 = depth, v23 = depth,
      v24 = depth, v25 = depth, v26 = depth, v27 = depth, v28 = depth, v29 = depth, v30 = depth, v31 = depth,
      v32 = depth, v33 = depth, v34 = depth, v35 = depth, v36 = depth, v37 = depth, v38 = depth, v39 = depth,
      v40 = depth, v41 = depth, v42 = depth, v43 = depth, v44 = depth, v45 = depth, v46 = depth, v47 = depth,
      v48 = depth, v49 = depth, v50 = depth, v51 = depth, v52 = depth, v53 = depth, v54 = depth, v55 = depth,
      v56 = depth, v57 = depth, v58 = depth, v59 = depth;
  return down(depth + 1, limit, last) +
      v0 + v1 + v2 + v3 + v4 + v5 + v6 + v7 + v8 + v9 + v10 + v11 + v12 + v13 + v14 + v15 + v16 + v17 + v18 +
      v19 + v20 + v21 + v22 + v23 + v24 + v25 + v26 + v27 + v28 + v29 + v30 + v31 + v32 + v33 + v34 + v35 +
      v36 + v37 + v38 + v39 + v40 + v41 + v42 + v43 + v44 + v45 + v46 + v47 + v48 + v49 + v50 + v51 + v52 +
      v53 + v54 + v55 + v56 + v57 + v58 + v59;
};

let entered = 0;
class Base {
  constructor(...values) {
    entered++;
    this.count = values.length;
  }
}
class Derived extends Base {
  constructor(...values) {
    entered++;
    super(...values);
  }
}
class DerivedWithoutConstructor extends Base {}
class CallsSuper extends Base {
  constructor() {
    super(...list);
  }
}
class CallsSuperFromArrow extends Derived {
  constructor(values) {
    (() => super(...values))();
  }
}
const Bound = Derived.bind(null);
const Proxied = new Proxy(Derived, {});

describe("a constructor given a long list where the stack has no room for it left", () => {
  beforeAll(() => {
    expect(() => down(0, Infinity, () => 0)).toThrow(RangeError);
  });

  test.each([
    ["Reflect.construct of a base class", () => Reflect.construct(Base, list)],
    ["Reflect.construct of a derived class", () => Reflect.construct(Derived, list)],
    ["Reflect.construct of a derived class without a constructor", () => Reflect.construct(DerivedWithoutConstructor, list)],
    ["Reflect.construct of a bound derived class", () => Reflect.construct(Bound, list)],
    ["Reflect.construct of a proxied derived class", () => Reflect.construct(Proxied, list)],
    ["new of a derived class", () => new Derived(...list)],
    ["new of a bound derived class", () => new Bound(...list)],
    ["new of a proxied derived class", () => new Proxied(...list)],
    ["super", () => new CallsSuper()],
  ])("%s throws a RangeError and does not enter the constructor", (_, construct) => {
    expect(construct().count).toBe(1000000);
    let error;
    down(0, deepest - 100, () => {
      entered = 0;
      try {
        construct();
      } catch (caught) {
        error = caught;
      }
      return 0;
    });
    expect(error).toBeInstanceOf(RangeError);
    expect(error.message).toBe("Maximum call stack size exceeded");
    expect(entered).toBe(0);
  });

  // The spread puts the list on the stack, and the construction puts it there again. Lengths that grow by half
  // include one that fits once but not twice. The last one does not fit at all.
  test("super in an arrow function constructs or throws a RangeError, whatever the length of the list", () => {
    let error;
    for (const length of [1000000, 1500000, 2250000, 3375000, 5062500, 7593750]) {
      const values = Array.from({ length }, () => 1);
      error = undefined;
      try {
        expect(new CallsSuperFromArrow(values).count).toBe(length);
      } catch (caught) {
        error = caught;
        expect(error).toBeInstanceOf(RangeError);
        expect(error.message).toBe("Maximum call stack size exceeded");
      }
    }
    expect(error).toBeInstanceOf(RangeError);
  });
});
