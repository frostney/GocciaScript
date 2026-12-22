/*---
description: A namespace's binding is lexical where it is declared, and its body runs as a function of its own
features: [namespace-declaration]
---*/

test("a namespace in a function body is local to that function", () => {
  const make = () => {
    namespace Local {
      export const value = 5;
    }
    return Local;
  };
  expect(make().value).toBe(5);
  expect(make()).not.toBe(make());
});

test("a namespace in a block is local to the block", () => {
  {
    namespace InBlock {
      export const value = 6;
    }
    expect(InBlock.value).toBe(6);
  }
  expect(typeof InBlock).toBe("undefined");
});

test("the binding is uninitialized before the declaration runs", () => {
  const read = () => {
    const before = () => Early.value;
    let thrown;
    try {
      before();
    } catch (error) {
      thrown = error;
    }
    namespace Early {
      export const value = 1;
    }
    return [thrown instanceof ReferenceError, before()];
  };
  expect(read()).toEqual([true, 1]);
});

test("the body's function declarations and locals stay in it", () => {
  namespace Body {
    function helper() { return "helper"; }
    const local = 3;
    export const use = () => `${helper()} ${local}`;
  }
  expect(Body.use()).toBe("helper 3");
  expect("helper" in Body).toBe(false);
  expect("local" in Body).toBe(false);
});

test("the body runs once, when the declaration is reached", () => {
  const order: string[] = [];
  order.push("before");
  namespace Runs {
    order.push("body");
  }
  order.push("after");
  expect(order).toEqual(["before", "body", "after"]);
});

test("an exported function, class and enum are copied to the object where they are declared", () => {
  namespace Order {
    export const before = typeof Order.later;
    export function later() { return 1; }
    export const after = typeof Order.later;
    export const classBefore = typeof Order.Thing;
    export class Thing {}
    export const classAfter = typeof Order.Thing;
    export const enumBefore = typeof Order.Kind;
    export enum Kind { A }
    export const enumAfter = typeof Order.Kind;
  }
  expect(Order.before).toBe("undefined");
  expect(Order.after).toBe("function");
  expect(Order.classBefore).toBe("undefined");
  expect(Order.classAfter).toBe("function");
  expect(Order.enumBefore).toBe("undefined");
  expect(Order.enumAfter).toBe("object");
});

test("a namespace's functions run in the compiled tiers like any other", () => {
  namespace Hot {
    export let total = 0;
    export const add = (n: number) => {
      total += n;
      return total;
    };
  }
  Array.from({ length: 5000 }, (_, i) => Hot.add(i));
  expect(Hot.total).toBe(12497500);
});
