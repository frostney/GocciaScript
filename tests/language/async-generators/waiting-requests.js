/*---
description: Requests that wait on an async generator are settled in the order they were made
features: [async-iteration]
---*/

const range = (n) => Array.from({ length: n }, (_, i) => i);

test("an async generator settles many waiting requests in order", async () => {
  const source = {
    async *numbers() {
      for (const i of range(600)) yield i;
      return "end";
    },
  };
  const it = source.numbers();
  const requests = range(603).map(() => it.next());
  const seen = [];
  requests.forEach((r) => r.then(({ value, done }) => seen.push(done ? "done " + value : value)));
  await requests.at(-1);
  await undefined;
  expect(seen).toEqual([...range(600), "done end", "done undefined", "done undefined"]);
});

test("next, throw and return requests that wait together are taken in order", async () => {
  const log = [];
  const source = {
    async *numbers() {
      try {
        yield 1;
        yield 2;
      } catch (e) {
        log.push("caught " + e);
        yield 3;
      } finally {
        log.push("finally");
      }
    },
  };
  const it = source.numbers();
  const results = await Promise.all([it.next(), it.throw("t"), it.return("r"), it.next(), it.next()]);
  expect(results).toEqual([
    { value: 1, done: false },
    { value: 3, done: false },
    { value: "r", done: true },
    { value: undefined, done: true },
    { value: undefined, done: true },
  ]);
  expect(log).toEqual(["caught t", "finally"]);
});
