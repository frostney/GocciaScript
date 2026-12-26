/*---
description: In a script, an expression container may hold `await` as a name outside an async function, and `await` and `yield` as operators inside the functions that make them so
features: [jsx, async-await, generators]
---*/

// This program ran before the container check as well; the tests keep the
// check from refusing what a program may hold.

const createElement = (tag, props, ...children) => ({ tag, props, children });

test("await is a name outside an async function", () => {
  const read = () => {
    const await = 4;
    return <p>{await}</p>;
  };
  expect(read().children).toEqual([4]);
});

test("yield is an operator inside a generator", () => {
  const reader = {
    *read() {
      return <p>{yield 1}</p>;
    },
  };
  const steps = reader.read();
  expect(steps.next().value).toBe(1);
  expect(steps.next(6).value.children).toEqual([6]);
});

test("await is an operator inside an async function", async () => {
  const read = async () => <p>{await Promise.resolve(5)}</p>;
  expect((await read()).children).toEqual([5]);
});
