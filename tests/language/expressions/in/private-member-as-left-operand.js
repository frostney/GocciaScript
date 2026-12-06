/*---
description: A private member access on the left of in reads the field and tests its value as a property key, while only a bare private identifier performs a brand check
features: [classes, private-fields, private-methods, optional-chaining]
---*/

// ES2026 §13.10.1: `RelationalExpression in ShiftExpression` evaluates the
// left operand and tests ToPropertyKey(lval) on the right object; only
// `PrivateIdentifier in ShiftExpression` performs a private brand check.
const keySymbol = Symbol("private-key");

class Holder {
  #x = "k";
  #sym = keySymbol;
  static #s = "k";
  static staticBlockMatched = false;

  static {
    Holder.staticBlockMatched = this.#s in { k: 1 };
  }

  getterLog = [];

  get #key() {
    this.getterLog.push("getter");
    return "k";
  }

  set #writeOnly(value) {
    this.lastWritten = value;
  }

  hasThisFieldIn(target) {
    return this.#x in target;
  }

  hasOtherFieldIn(other, target) {
    return other.#x in target;
  }

  hasParenthesizedFieldIn(target) {
    return (this.#x) in target;
  }

  hasStaticFieldByClassIn(target) {
    return Holder.#s in target;
  }

  static hasStaticFieldByThisIn(target) {
    return this.#s in target;
  }

  hasOptionalFieldIn(other, target) {
    return other?.#x in target;
  }

  hasEmptyObjectFieldIn(getTarget) {
    return ({}).#x in getTarget();
  }

  hasGetterKeyIn(target) {
    return this.#key in (this.getterLog.push("right"), target);
  }

  hasWriteOnlyIn(target) {
    return this.#writeOnly in target;
  }

  hasSymbolFieldIn(target) {
    return this.#sym in target;
  }

  static hasPrivateBrand(target) {
    return #x in target;
  }

  static hasStaticBrand(target) {
    return #s in target;
  }

  static hasGetterBrand(target) {
    return #key in target;
  }

  static hasWriteOnlyBrand(target) {
    return #writeOnly in target;
  }
}

class SubHolder extends Holder {}

class Base {}

class DerivedBeforeSuper extends Base {
  #x = "k";

  constructor() {
    const matched = this.#x in { k: 1 };
    super();
    this.matched = matched;
  }
}

describe("private member access as the left operand of in", () => {
  test("reads this.#x and tests its value as a property key on another object", () => {
    const holder = new Holder();

    expect(holder.hasThisFieldIn({ k: 1 })).toBe(true);
    expect(holder.hasThisFieldIn({ other: 1 })).toBe(false);
  });

  test("returns false when testing this.#x against an instance that has the private field but not the property key", () => {
    const holder = new Holder();

    expect(holder.hasThisFieldIn(holder)).toBe(false);
  });

  test("reads a private field on another object expression", () => {
    const holder = new Holder();
    const other = new Holder();

    expect(holder.hasOtherFieldIn(other, { k: 1 })).toBe(true);
    expect(holder.hasOtherFieldIn(other, other)).toBe(false);
  });

  test("reads a parenthesized private member expression", () => {
    const holder = new Holder();

    expect(holder.hasParenthesizedFieldIn({ k: 1 })).toBe(true);
    expect(holder.hasParenthesizedFieldIn(holder)).toBe(false);
  });

  test("reads a static private field through the class name", () => {
    const holder = new Holder();

    expect(holder.hasStaticFieldByClassIn({ k: 1 })).toBe(true);
    expect(holder.hasStaticFieldByClassIn(Holder)).toBe(false);
  });

  test("reads a static private field through this inside a static method", () => {
    expect(Holder.hasStaticFieldByThisIn({ k: 1 })).toBe(true);
    expect(Holder.hasStaticFieldByThisIn(Holder)).toBe(false);
  });

  test("throws TypeError when a static method reads a static private field through a subclass receiver", () => {
    expect(() => SubHolder.hasStaticFieldByThisIn({ k: 1 })).toThrow(TypeError);
  });

  test("reads a static private field through this inside a static block", () => {
    expect(Holder.staticBlockMatched).toBe(true);
  });

  test("reads an optionally chained private field on a present receiver", () => {
    const holder = new Holder();

    expect(holder.hasOptionalFieldIn(holder, { k: 1 })).toBe(true);
    expect(holder.hasOptionalFieldIn(holder, holder)).toBe(false);
  });

  test("evaluates an optionally chained private field on null to undefined as the property key", () => {
    const holder = new Holder();

    expect(holder.hasOptionalFieldIn(null, { undefined: 1 })).toBe(true);
    expect(holder.hasOptionalFieldIn(null, { k: 1 })).toBe(false);
  });

  test("throws TypeError when the left receiver lacks the private field", () => {
    const holder = new Holder();

    expect(() => holder.hasOtherFieldIn({}, { k: 1 })).toThrow(TypeError);
  });

  test("throws TypeError before evaluating the right operand when the left receiver lacks the private field", () => {
    const holder = new Holder();
    let rightEvaluated = false;

    expect(() =>
      holder.hasEmptyObjectFieldIn(() => {
        rightEvaluated = true;
        return { k: 1 };
      }),
    ).toThrow(TypeError);
    expect(rightEvaluated).toBe(false);
  });

  test("invokes a private getter before evaluating the right operand and tests its return value", () => {
    const holder = new Holder();

    expect(holder.hasGetterKeyIn({ k: 1 })).toBe(true);
    expect(holder.getterLog).toEqual(["getter", "right"]);
  });

  test("throws TypeError when reading a write-only private accessor on the left of in", () => {
    const holder = new Holder();

    expect(() => holder.hasWriteOnlyIn({ k: 1 })).toThrow(TypeError);
  });

  test("uses a symbol stored in a private field as the property key", () => {
    const holder = new Holder();

    expect(holder.hasSymbolFieldIn({ [keySymbol]: 1 })).toBe(true);
    expect(holder.hasSymbolFieldIn({ k: 1 })).toBe(false);
  });

  test("throws ReferenceError when this.#x is evaluated before super() in a derived constructor", () => {
    expect(() => new DerivedBeforeSuper()).toThrow(ReferenceError);
  });
});

describe("bare private identifier brand checks", () => {
  test("checks the private brand on an instance and rejects plain objects", () => {
    const holder = new Holder();

    expect(Holder.hasPrivateBrand(holder)).toBe(true);
    expect(Holder.hasPrivateBrand({ k: 1 })).toBe(false);
  });

  test("checks a static private brand on the class and rejects instances and subclasses", () => {
    const holder = new Holder();

    expect(Holder.hasStaticBrand(Holder)).toBe(true);
    expect(Holder.hasStaticBrand(holder)).toBe(false);
    expect(Holder.hasStaticBrand(SubHolder)).toBe(false);
  });

  test("does not invoke a private getter during a brand check", () => {
    const holder = new Holder();

    expect(Holder.hasGetterBrand(holder)).toBe(true);
    expect(holder.getterLog).toEqual([]);
  });

  test("checks a write-only private accessor brand without throwing", () => {
    const holder = new Holder();

    expect(Holder.hasWriteOnlyBrand(holder)).toBe(true);
    expect(Holder.hasWriteOnlyBrand({})).toBe(false);
  });

  test("throws TypeError when the right operand of a brand check is not an object", () => {
    expect(() => Holder.hasPrivateBrand(null)).toThrow(TypeError);
  });
});
