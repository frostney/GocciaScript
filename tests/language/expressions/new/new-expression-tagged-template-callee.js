/*---
description: A tagged template in a new expression's callee goes on with members and further templates before new applies (ES2026 §13.3)
features: [new-expression, tagged-templates]
---*/

describe("members after a tagged template in a new expression's callee", () => {
  class Item {
    constructor(value = "none") {
      this.value = value;
    }
  }
  const holder = (strings) => ({
    Item,
    label: strings[0],
    nested: { Item },
    tag: (inner) => ({ Item, both: strings[0] + inner[0] }),
  });

  test("new constructs the member of what the tag returns", () => {
    expect(new holder`t`.Item).toBeInstanceOf(Item);
    expect(new holder`t`.Item("a").value).toBe("a");
    expect(new holder`t`["Item"]("b").value).toBe("b");
    expect(new holder`t`.nested.Item("c").value).toBe("c");
    expect(new holder`t`.nested["Item"]("d").value).toBe("d");
  });

  test("members and templates take turns", () => {
    expect(new holder`t`.tag`u`.Item("a").value).toBe("a");
    expect(new holder`t`["tag"]`u`["Item"]("b").value).toBe("b");
    const host = { holder };
    expect(new host.holder`t`.tag`u`.Item("c").value).toBe("c");
  });

  test("a member of the tag's result that is no constructor is a TypeError", () => {
    const makeClass = () => class {
      x = 5;
    };

    expect(() => new makeClass`t`.x).toThrow(TypeError);
    expect(() => new holder`t`.label).toThrow(TypeError);
    expect(new makeClass`t`().x).toBe(5);
    expect((new makeClass`t`).x).toBe(5);
  });

  test("an expression in brackets is read whole before new applies", () => {
    const order = [];
    const tag = () => {
      order.push("tag");
      return { Item };
    };
    const key = () => {
      order.push("key");
      return "Item";
    };
    const argument = () => {
      order.push("argument");
      return 1;
    };

    expect(new tag`${order.push("substitution")}`[key()](argument()).value).toBe(1);
    expect(order).toEqual(["substitution", "tag", "key", "argument"]);
  });

  test("a private member goes on with the callee too", () => {
    class Registry {
      #Item = Item;
      make() {
        const self = () => this;
        return new self`t`.#Item("private").value;
      }
    }

    expect(new Registry().make()).toBe("private");
  });
});
