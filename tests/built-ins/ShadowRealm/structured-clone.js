/*---
description: structuredClone throws DataCloneError for a ShadowRealm instance whatever its prototype, and clones an ordinary object that only inherits from ShadowRealm.prototype
features: [ShadowRealm, structuredClone]
---*/

// A ShadowRealm has the [[ShadowRealm]] internal slot, so HTML's
// StructuredSerializeInternal throws for it. The engine recognizes it by the
// internal key that brands it (ADR 0297), not by its prototype.

const expectDataCloneError = (value, message) => {
  expect(() => structuredClone(value)).toThrow(DOMException);
  expect(() => structuredClone(value)).toThrow(
    expect.objectContaining({ name: "DataCloneError", code: 25, message }),
  );
};

const expectPlainCopy = (clone, expected) => {
  expect(Object.getPrototypeOf(clone)).toBe(Object.prototype);
  expect(clone).toEqual(expected);
};

describe("structuredClone with a ShadowRealm", () => {
  test("a ShadowRealm instance throws DataCloneError", () => {
    expectDataCloneError(new ShadowRealm(), "ShadowRealm object could not be cloned.");
  });

  test("a ShadowRealm inside an object throws DataCloneError", () => {
    expectDataCloneError({ realm: new ShadowRealm() }, "ShadowRealm object could not be cloned.");
  });

  test("a ShadowRealm inside an array throws DataCloneError", () => {
    expectDataCloneError([new ShadowRealm()], "ShadowRealm object could not be cloned.");
  });

  test("a ShadowRealm whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(
      Object.setPrototypeOf(new ShadowRealm(), null),
      "Object object could not be cloned.",
    );
  });

  test("a ShadowRealm whose prototype was set to Object.prototype throws DataCloneError", () => {
    expectDataCloneError(
      Object.setPrototypeOf(new ShadowRealm(), Object.prototype),
      "Object object could not be cloned.",
    );
  });

  test("a frozen ShadowRealm whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(
      Object.freeze(Object.setPrototypeOf(new ShadowRealm(), null)),
      "Object object could not be cloned.",
    );
  });

  test("a sealed ShadowRealm whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(
      Object.seal(Object.setPrototypeOf(new ShadowRealm(), null)),
      "Object object could not be cloned.",
    );
  });

  test("an instance of a class that extends ShadowRealm throws DataCloneError", () => {
    class DerivedRealm extends ShadowRealm {}
    expectDataCloneError(new DerivedRealm(), "ShadowRealm object could not be cloned.");
  });

  test("a ShadowRealm constructed with Object as new.target throws DataCloneError", () => {
    expectDataCloneError(
      Reflect.construct(ShadowRealm, [], Object),
      "Object object could not be cloned.",
    );
  });

  test("a ShadowRealm is refused without running its own Symbol.toStringTag getter", () => {
    const realm = new ShadowRealm();
    let reads = 0;
    Object.defineProperty(realm, Symbol.toStringTag, {
      get() {
        reads++;
        throw new Error("getter ran");
      },
    });
    expectDataCloneError(realm, "Object object could not be cloned.");
    expect(reads).toBe(0);
  });
});

describe("structuredClone with an object that only inherits from ShadowRealm", () => {
  test("Object.create(ShadowRealm.prototype) clones as an empty object", () => {
    expectPlainCopy(structuredClone(Object.create(ShadowRealm.prototype)), {});
  });

  test("an object with its own data and ShadowRealm.prototype as its prototype clones as that data", () => {
    expectPlainCopy(structuredClone(Object.setPrototypeOf({ a: 1 }, ShadowRealm.prototype)), {
      a: 1,
    });
  });

  test("Reflect.construct(Object, [], ShadowRealm) clones as an empty object", () => {
    const value = Reflect.construct(Object, [], ShadowRealm);
    expect(Object.getPrototypeOf(value)).toBe(ShadowRealm.prototype);
    expectPlainCopy(structuredClone(value), {});
  });

  test("an object whose prototype is a ShadowRealm clones as its own data", () => {
    const child = Object.create(new ShadowRealm());
    child.x = 1;
    expectPlainCopy(structuredClone(child), { x: 1 });
  });
});
