/*---
description: structuredClone throws DataCloneError for a ShadowRealm instance whatever its prototype, and clones an ordinary object that only inherits from ShadowRealm.prototype
features: [ShadowRealm, structuredClone]
---*/

const expectDataCloneError = (make, message) => {
  let error;
  try {
    structuredClone(make());
  } catch (e) {
    error = e;
  }
  expect(error instanceof DOMException).toBe(true);
  expect(error.name).toBe("DataCloneError");
  expect(error.code).toBe(25);
  if (message !== undefined) expect(error.message).toBe(message);
};

const expectPlainCopy = (clone, expected) => {
  expect(Object.getPrototypeOf(clone)).toBe(Object.prototype);
  expect(clone).toEqual(expected);
};

describe("structuredClone with ShadowRealm", () => {
  test("throws DataCloneError for a ShadowRealm instance", () => {
    expectDataCloneError(() => new ShadowRealm(), "ShadowRealm object could not be cloned.");
  });

  test("throws DataCloneError for a ShadowRealm nested in an object or array", () => {
    expectDataCloneError(() => ({ realm: new ShadowRealm() }));
    expectDataCloneError(() => [new ShadowRealm()]);
  });

  test("throws DataCloneError when a ShadowRealm's prototype was set to null", () => {
    expectDataCloneError(
      () => Object.setPrototypeOf(new ShadowRealm(), null),
      "Object object could not be cloned.",
    );
  });

  test("throws DataCloneError when a ShadowRealm's prototype was set to Object.prototype", () => {
    expectDataCloneError(
      () => Object.setPrototypeOf(new ShadowRealm(), Object.prototype),
      "Object object could not be cloned.",
    );
  });

  test("throws DataCloneError for a frozen or sealed ShadowRealm whose prototype was set to null", () => {
    expectDataCloneError(() => Object.freeze(Object.setPrototypeOf(new ShadowRealm(), null)));
    expectDataCloneError(() => Object.seal(Object.setPrototypeOf(new ShadowRealm(), null)));
  });

  test("throws DataCloneError for an instance of a subclass extending ShadowRealm", () => {
    expectDataCloneError(() => new (class DerivedRealm extends ShadowRealm {})());
  });

  test("throws DataCloneError for Reflect.construct(ShadowRealm, [], Object)", () => {
    expectDataCloneError(() => Reflect.construct(ShadowRealm, [], Object));
  });

  test("refuses a ShadowRealm without running an own Symbol.toStringTag getter", () => {
    const realm = new ShadowRealm();
    let reads = 0;
    Object.defineProperty(realm, Symbol.toStringTag, {
      get() {
        reads++;
        throw new Error("getter ran");
      },
    });
    expectDataCloneError(() => realm, "Object object could not be cloned.");
    expect(reads).toBe(0);
  });

  test("clones Object.create(ShadowRealm.prototype) as an empty plain object", () => {
    expectPlainCopy(structuredClone(Object.create(ShadowRealm.prototype)), {});
  });

  test("clones an ordinary object with ShadowRealm.prototype and own data as that data", () => {
    expectPlainCopy(structuredClone(Object.setPrototypeOf({ a: 1 }, ShadowRealm.prototype)), {
      a: 1,
    });
  });

  test("clones Reflect.construct(Object, [], ShadowRealm) as an empty plain object", () => {
    const value = Reflect.construct(Object, [], ShadowRealm);
    expect(Object.getPrototypeOf(value)).toBe(ShadowRealm.prototype);
    expectPlainCopy(structuredClone(value), {});
  });

  test("clones an ordinary object inheriting from a ShadowRealm instance as a plain object", () => {
    const child = Object.create(new ShadowRealm());
    child.x = 1;
    expectPlainCopy(structuredClone(child), { x: 1 });
  });
});
