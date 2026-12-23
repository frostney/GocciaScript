/*---
description: >
  In a detected Script, await in a class field initializer is a name, never the
  await operator, in a class static block and an arrow's parameters there too.
  The initializer runs as a method of its own, not as async code; V8 reads
  these programs the same way.
features: [class-fields-public, class-static-block]
---*/

globalThis.await = (value) => value * 10;

class Direct {
  instance = await (1);
  static own = await (2);
  static divided = await (6) / 3;
}

class InBlock {
  static fields;
  static fromParameters;
  static {
    class Inner {
      instance = await (3);
      static own = await (4);
    }
    InBlock.fields = [new Inner().instance, Inner.own];
    InBlock.fromParameters = ((Box = class { value = await (5); }) => new Box().value)();
  }
}

describe("await as a name in a class field initializer in a detected Script", () => {
  test("calls the global in an instance field", () => {
    expect(new Direct().instance).toBe(10);
  });

  test("calls the global in a static field", () => {
    expect(Direct.own).toBe(20);
  });

  test("divides the call's result", () => {
    expect(Direct.divided).toBe(20);
  });

  test("calls the global in the fields of a class in a static block", () => {
    expect(InBlock.fields).toEqual([30, 40]);
  });

  test("calls the global in a field of a class in an arrow's parameters in a static block", () => {
    expect(InBlock.fromParameters).toBe(50);
  });
});
