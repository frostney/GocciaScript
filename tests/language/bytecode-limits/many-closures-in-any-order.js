/*---
description: >
  Many closures made in another order than their variables were declared share
  each variable with their function and with each other, in blocks, loops,
  generators and functions called often, also after the function returned
features: [Function, generators]
---*/

// The engine keeps the captured variables of running functions in the order of
// their places on the stack, those captured below many others in a second list
// (captures-in-any-order.js). The end of a block or function and a generator
// that stops take variables out of both.

const COUNT = 200;
const range = (count, item = (i) => i) => Array.from({ length: count }, (_, i) => item(i));
const half = COUNT / 2;
const ORDERS = {
  "in order": range(COUNT),
  "from the last to the first": range(COUNT).reverse(),
  "two groups in turn": range(half).flatMap((i) => [i, i + half]),
  "in steps of 77": range(COUNT, (i) => (i * 77) % COUNT),
};

const declare = (base) => `let ${range(COUNT, (i) => `v${i} = ${base} + ${i}`).join(", ")};`;
// Each variable has a closure that reads it and, made later, one that adds to it.
const get = (order) => order.map((i) => `get[${i}] = () => v${i};`).join("\n");
const add = (order) => order.map((i) => `add[${i}] = (n) => { v${i} = v${i} + n; };`).join("\n");
const values = (closures) => closures.get.map((get) => get());

describe.each(Object.entries(ORDERS))("a closure for each of many variables, made %s", (_, order) => {
  const from = (base) => range(COUNT, (i) => base + i);

  test("shares its variable with the function and the other closure", () => {
    const { get: getters, add: adders, during } = new Function(`
      ${declare(0)}
      const get = [], add = [];
      ${get(order)}
      v7 = v7 + 500;
      ${add(order)}
      add[8](500);
      return { get, add, during: [v7, v8, get[7](), get[8]()] };
    `)();
    const expected = from(0);
    expected[7] += 500;
    expected[8] += 500;
    expect(during).toEqual([507, 508, 507, 508]);
    expect(getters.map((read) => read())).toEqual(expected);
    adders.forEach((write, i) => { write(i); });
    expect(getters.map((read) => read())).toEqual(expected.map((value, i) => value + i));
  });

  test("has its iteration's variable in a loop", () => {
    const iterations = new Function(`
      const made = [];
      let outer0 = 0, outer1 = 1;
      for (const turn of [1, 2, 3]) {
        ${declare("turn * 1000")}
        const get = [], add = [];
        ${get(order)}
        made.push({ get, add, outer: [() => outer1, () => outer0] });
        ${add(order)}
        outer0 = outer0 + turn;
        v5 = v5 + turn;
      }
      return made;
    `)();
    iterations[1].add[9](40);
    iterations.forEach((closures, k) => {
      const expected = from((k + 1) * 1000);
      expected[5] += k + 1;
      if (k === 1) expected[9] += 40;
      expect(values(closures)).toEqual(expected);
      expect(closures.outer.map((read) => read())).toEqual([1, 6]);
    });
  });

  test("has its generator's variable when two of them stop in the middle", () => {
    const start = new Function(`return function* (base) {
      ${declare("base")}
      const get = [], add = [];
      ${get(order.slice(0, half))}
      yield { get, add };
      v3 = v3 + 100;
      ${get(order.slice(half))}
      ${add(order)}
      yield v3;
      v4 = v4 + 100;
    };`)();
    const first = start(1000);
    const second = start(2000);
    const made = [first.next().value, second.next().value];
    expect([first.next().value, second.next().value]).toEqual([1103, 2103]);
    made[0].add[3](7);
    expect([first.next().done, second.next().done]).toEqual([true, true]);
    made.forEach((closures, k) => {
      const expected = from((k + 1) * 1000);
      expected[3] += k === 0 ? 107 : 100;
      expected[4] += 100;
      expect(values(closures)).toEqual(expected);
    });
  });

  test("has its call's variable when the function is called often", () => {
    const call = new Function("base", `
      ${declare("base")}
      const get = [], add = [];
      ${get(order)}
      v6 = v6 + 1;
      ${add(order)}
      return { get, add };
    `);
    const calls = range(30, (k) => call(k * 1000));
    calls.forEach((closures, k) => { closures.add[2](k); });
    calls.forEach((closures, k) => {
      const expected = from(k * 1000);
      expected[2] += k;
      expected[6] += 1;
      expect(values(closures)).toEqual(expected);
    });
  });
});
