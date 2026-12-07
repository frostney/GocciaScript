/*---
description: >
  Decorated anonymous class expressions accept an implements clause and pass
  their inferred name to the decorator.
features: [classes, types-as-comments, decorators]
---*/

interface I {
  x: number;
}

interface J {
  label(): string;
}

describe("decorated anonymous class expressions with implements clauses", () => {
  test("decorated anonymous class expression with implements receives inferred name", () => {
    const seen: Array<string | undefined> = [];
    const record = <T extends new (...args: unknown[]) => object>(
      value: T,
      context: { name?: string },
    ): T => {
      seen.push(context.name);
      return value;
    };

    const C = @record class implements I {
      x = 1;
    };
    expect(C.name).toBe("C");
    expect(seen).toEqual(["C"]);
    expect(new C().x).toBe(1);
  });

  test("decorated anonymous class expression with multiple interfaces after a line break", () => {
    const seen: Array<string | undefined> = [];
    const record = <T extends new (...args: unknown[]) => object>(
      value: T,
      context: { name?: string },
    ): T => {
      seen.push(context.name);
      return value;
    };

    const C = @record
      class
      implements I, J {
      x = 2;
      label(): string {
        return "decorated";
      }
    };
    const instance = new C();
    expect(C.name).toBe("C");
    expect(seen).toEqual(["C"]);
    expect(instance.x).toBe(2);
    expect(instance.label()).toBe("decorated");
  });
});
