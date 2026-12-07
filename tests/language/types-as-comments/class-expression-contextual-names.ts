/*---
description: >
  TypeScript class expressions accept contextual names with type parameters,
  extends, implements, and assertions, while keeping anonymous generic class
  expressions working.
features: [classes, types-as-comments]
---*/

interface Tagged {
  tag(): string;
}

class Box<T> {
  value: T;
  constructor(value: T) {
    this.value = value;
  }
}

describe("TypeScript class expression contextual names", () => {
  test("generic class expression named from", () => {
    const C = class from<T> {
      value: T;
      constructor(value: T) {
        this.value = value;
      }
    };
    const instance = new C<number>(42);
    expect(C.name).toBe("from");
    expect(instance.value).toBe(42);
  });

  test("generic class expression named as", () => {
    const C = class as<T> {
      value: T;
      constructor(value: T) {
        this.value = value;
      }
    };
    const instance = new C<string>("ok");
    expect(C.name).toBe("as");
    expect(instance.value).toBe("ok");
  });

  test("generic class expression named from with extends and implements", () => {
    const C = class from<T> extends Box<T> implements Tagged {
      tag(): string {
        return from.name;
      }
    };
    const instance = new C<string>("v");
    expect(C.name).toBe("from");
    expect(instance.value).toBe("v");
    expect(instance.tag()).toBe("from");
  });

  test("class expression named as followed by an as type assertion", () => {
    const C = class as {} as { new (): object; readonly name: string };
    expect(C.name).toBe("as");
    expect(typeof new C()).toBe("object");
  });

  test("anonymous generic class expression before type parameters", () => {
    const C = class <T> {
      value: T;
      constructor(value: T) {
        this.value = value;
      }
    };
    const instance = new C<number>(7);
    expect(C.name).toBe("C");
    expect(instance.value).toBe(7);
  });

  test("anonymous generic class expression with extends and implements", () => {
    const C = class <T> extends Box<T> implements Tagged {
      tag(): string {
        return "anon";
      }
    };
    const instance = new C<number>(9);
    expect(C.name).toBe("C");
    expect(instance.value).toBe(9);
    expect(instance.tag()).toBe("anon");
  });

  test("anonymous class expression with extends and implements", () => {
    const C = class extends Box<string> implements Tagged {
      tag(): string {
        return "derived";
      }
    };
    const instance = new C("hello");
    expect(C.name).toBe("C");
    expect(instance.value).toBe("hello");
    expect(instance.tag()).toBe("derived");
  });

  test("anonymous class expression followed by an as type assertion", () => {
    const C = class {} as { new (): object; readonly name: string };
    expect(C.name).toBe("C");
    expect(typeof new C()).toBe("object");
  });
});
