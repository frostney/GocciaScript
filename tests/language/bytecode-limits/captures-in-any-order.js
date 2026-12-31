/*---
description: >
  A closure that uses many variables of the functions around it, in any order,
  shares each of them with those functions and their other closures, while they
  run and after they returned
features: [Function]
---*/

// A closure's capture that lies below more than 64 captured variables makes the
// engine capture the rest of the closure's variables with it, in one pass,
// beside those that earlier closures captured. A variable put in the wrong
// place there would read as another one, or keep an old value when its function
// returns.

const COUNT = 400;
const range = (count, item = (i) => i) => Array.from({ length: count }, (_, i) => item(i));
const names = (indexes) => indexes.map((i) => `v${i}`).join(", ");
const half = COUNT / 2;

const ORDERS = {
  "two groups in turn": range(half).flatMap((i) => [i, i + half]),
  "from the last to the first": range(COUNT).reverse(),
  "from the last to the first, a third of them": range(COUNT).filter((i) => i % 3 === 1).reverse(),
  "the last hundred, then two groups in turn": [...range(100, (i) => COUNT - 100 + i), ...range(half).flatMap((i) => [i, i + half])],
};
const EARLIER = {
  "no closure before it": [],
  "closures over the last, the middle and the first before it": [COUNT - 1, half, 0],
  "closures over every fifth before it": range(COUNT).filter((i) => i % 5 === 0).reverse(),
};

// v0 to v399 hold their own numbers, the first quarter in a function further
// out. `read` names them in `order`, after closures over those of `earlier`.
const make = (order, earlier) => new Function(`
  ${range(COUNT / 4, (i) => `let v${i} = ${i};`).join(" ")}
  const inner = () => {
    ${range((COUNT * 3) / 4, (i) => `let v${i + COUNT / 4} = ${i + COUNT / 4};`).join(" ")}
    const accessors = [${earlier.map((i) => `{ get: () => v${i}, set: (value) => { v${i} = value; } }`).join(", ")}];
    const read = () => [${names(order)}];
    const start = read();
    const change = () => { ${order.map((i) => `v${i} = v${i} + 1000;`).join(" ")} };
    change();
    v${COUNT - 2} = "changed";
    return { accessors, read, start, changed: read(), all: () => [${names(range(COUNT))}] };
  };
  return inner();
`)();

describe.each(Object.entries(ORDERS))("a closure over many variables, %s", (_, order) => {
  test.each(Object.entries(EARLIER))("%s", (_, earlier) => {
    const { accessors, read, start, changed, all } = make(order, earlier);
    const added = new Map();
    order.forEach((i) => { added.set(i, (added.get(i) ?? 0) + 1000); });
    const expected = range(COUNT, (i) => i + (added.get(i) ?? 0));
    expected[COUNT - 2] = "changed";
    expect(start).toEqual(order);
    expect(changed).toEqual(order.map((i) => expected[i]));

    // the functions have returned
    expect(all()).toEqual(expected);
    expect(accessors.map((accessor) => accessor.get())).toEqual(earlier.map((i) => expected[i]));
    accessors.forEach((accessor, k) => { accessor.set(`set ${k}`); });
    earlier.forEach((i, k) => { expected[i] = `set ${k}`; });
    expect(read()).toEqual(order.map((i) => expected[i]));
    expect(all()).toEqual(expected);
  });
});
