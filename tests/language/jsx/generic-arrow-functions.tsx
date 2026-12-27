/*---
description: In .tsx, a `<` that opens a constrained or const type parameter list starts a generic arrow, while `extends` written as an attribute keeps the element, as in TypeScript
features: [jsx]
---*/

const createElement = (tag, props, ...children) => ({ tag, props, children });

type Patch = { name: string; size: number };

describe("generic arrows in .tsx", () => {
  test("a constrained type parameter followed later by a computed key", () => {
    const pick = <K extends keyof Patch>(field: K) => field;
    const keyed = { ["name"]: 1 };

    expect(pick("size")).toBe("size");
    expect(keyed).toEqual({ name: 1 });
  });

  test("a type parameter named with a non-ASCII letter", () => {
    const constrained = <É extends keyof Patch>(field: É) => field;
    const constant = <const É extends string>(field: É) => field;
    const defaulted = <É = string>(field: É) => field;
    const listed = <É,>(field: É) => field;

    expect([constrained("size"), constant("a"), defaulted("b"), listed("c")]).toEqual(["size", "a", "b", "c"]);
  });

  test("a computed key in the body of a constrained generic arrow", () => {
    const wrap = <K extends keyof Patch>(field: K) => {
      const out = { [field]: 1 };
      return out;
    };

    expect(wrap("name")).toEqual({ name: 1 });
  });

  test("an indexed access type among multi-line parameters", () => {
    const save = <K extends keyof Patch>(
      field: K,
      value: NonNullable<Patch[K]>,
    ) => {
      return { [field]: value };
    };

    expect(save("size", 3)).toEqual({ size: 3 });
  });

  test("a constraint that is an object type", () => {
    const idOf = <T extends { id: number }>(v: T): number => v.id;

    expect(idOf({ id: 7 })).toBe(7);
  });

  test("a comment between the name and extends", () => {
    const identity = <T /* any */ extends unknown>(v: T) => v;

    expect(identity("kept")).toBe("kept");
  });

  test("a const type parameter with a trailing comma", () => {
    const first = <const T,>(v: T) => v;

    expect(first("a")).toBe("a");
  });

  test("a constrained const type parameter", () => {
    const tuple = <const T extends readonly unknown[]>(v: T) => v;

    expect(tuple([1, 2])).toEqual([1, 2]);
  });

  test("a generic arrow whose body is an element", () => {
    const Row = <T extends string>(label: T) => <span title={label}>{label}</span>;
    const el = Row("x");

    expect(el.tag).toBe("span");
    expect(el.props).toEqual({ title: "x" });
    expect(el.children).toEqual(["x"]);
  });
});

describe("extends as an attribute in .tsx", () => {
  const T = "tag";

  test("a valueless extends attribute before />", () => {
    const el = <T extends />;

    expect(el.tag).toBe("tag");
    expect(el.props).toEqual({ extends: true });
  });

  test("an extends attribute with a value", () => {
    const el = <T extends="a" />;

    expect(el.props).toEqual({ extends: "a" });
  });

  test("a valueless extends attribute before >", () => {
    const el = <T extends>x</T>;

    expect(el.props).toEqual({ extends: true });
    expect(el.children).toEqual(["x"]);
  });

  test("an attribute named like extends but longer", () => {
    const el = <T extendsMore />;

    expect(el.props).toEqual({ extendsMore: true });
  });
});
