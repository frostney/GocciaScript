/*---
description: The type parameters of a method named delete are not read as an element
features: [jsx, dynamic-import]
---*/

test("a method named delete with type parameters", () => {
  class Store {
    delete<T>(key: T): T {
      return key;
    }
  }
  expect(new Store().delete<string>("a")).toBe("a");
});

test("an async method named delete with constrained type parameters", async () => {
  class Client {
    async delete<T extends string>(url: T): Promise<T> {
      return url;
    }
  }
  expect(await new Client().delete("a")).toBe("a");
});

test("a method named delete with a const type parameter", () => {
  class Store {
    delete<const T>(key: T): T {
      return key;
    }
  }
  expect(new Store().delete("a")).toBe("a");
});

test("a method named delete with several type parameters and a default", () => {
  class Store {
    delete<K extends string, V = Array<K>>(key: K, value?: V): K {
      return key;
    }
  }
  expect(new Store().delete("a")).toBe("a");
});

test("a method named delete with a comment before its type parameters", () => {
  class Store {
    // prettier-ignore
    delete/* c */<T>(key: T): T {
      return key;
    }
  }
  expect(new Store().delete("a")).toBe("a");
});

test("an interface method named delete with type parameters", () => {
  interface Store {
    delete<T>(key: T): T;
  }
  const store: Store = { delete: (key) => key };
  expect(store.delete("a")).toBe("a");
});

test("the operator delete with an element", () => {
  const createElement = () => ({ x: 1 });
  // prettier-ignore
  expect(delete <b />.x).toBe(true);
});

test("the operator delete with an element that has children", () => {
  const createElement = () => ({ x: 1 });
  // prettier-ignore
  expect(delete <b>text</b>.x).toBe(true);
});

test("the operator delete with an element that has an attribute named extends", () => {
  const createElement = () => ({ x: 1 });
  // prettier-ignore
  expect(delete <b extends c />.x).toBe(true);
});

test("the operator delete with an element in parentheses whose text starts with one", () => {
  const createElement = () => ({ x: 1 });
  // prettier-ignore
  expect(delete (<b>(text)</b>).x).toBe(true);
});

test("the operator delete with a fragment whose text starts with a parenthesis", () => {
  const createElement = () => ({ x: 1 });
  const Fragment = 0;
  // prettier-ignore
  expect(delete <>(text)</>.x).toBe(true);
});

test("the operator delete with an element that has comparisons in its attributes", () => {
  const createElement = () => ({ x: 1 });
  const n = 3;
  // prettier-ignore
  expect(delete <b a={n > (2)} />.x).toBe(true);
  // prettier-ignore
  expect([delete <b a={n < 2} />.x, String(n > (2))]).toEqual([true, "true"]);
});

test("the operator delete with an element whose text starts with a parenthesis is refused", async () => {
  await expect(import("./helpers/delete-element-with-parenthesis.tsx")).rejects.toThrow(SyntaxError);
});
