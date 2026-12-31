/*---
description: A promise with many reactions runs each of them once, in the order they were added
features: [Promise, async-await]
---*/

// The reactions wait in small segments (a first one of 4, doubling up to 507), so the counts below fall on, beside
// and past where one segment ends and the next begins.
const COUNTS = [1, 2, 3, 4, 5, 11, 12, 13, 28, 60, 508, 1200];
const range = (n) => Array.from({ length: n }, (_, i) => i);

const waiting = () => {
  const { promise, resolve, reject } = Promise.withResolvers();
  return { promise, resolve, reject };
};

test.each(COUNTS)("%d reactions run in order when the promise is fulfilled", async (n) => {
  const { promise, resolve } = waiting();
  const seen = [];
  const results = range(n).map((i) => promise.then((v) => { seen.push(i); return v + i; }));
  expect(seen).toEqual([]);
  resolve(10);
  expect(await Promise.all(results)).toEqual(range(n).map((i) => 10 + i));
  expect(seen).toEqual(range(n));
});

test.each(COUNTS)("%d reactions run in order when the promise is rejected", async (n) => {
  const { promise, reject } = waiting();
  const seen = [];
  const results = range(n).map((i) => promise.catch((e) => { seen.push(i); return e.message + i; }));
  reject(new Error("no "));
  expect(await Promise.all(results)).toEqual(range(n).map((i) => "no " + i));
  expect(seen).toEqual(range(n));
});

test("handlers, awaits and finally on one promise keep the order they were added in", async () => {
  const { promise, resolve } = waiting();
  const seen = [];
  const waits = async (i) => { seen.push("await " + i + " " + (await promise)); };
  const all = [];
  const expected = [];
  for (const i of range(40)) {
    all.push(promise.then((v) => seen.push("then " + i + " " + v)));
    all.push(waits(i));
    all.push(promise.finally(() => seen.push("finally " + i)));
    expected.push("then " + i + " x", "await " + i + " x", "finally " + i);
  }
  resolve("x");
  await Promise.all(all);
  expect(seen).toEqual(expected);
});

test("a reaction added while the reactions run comes after them", async () => {
  const { promise, resolve } = waiting();
  const seen = [];
  const late = [];
  for (const i of range(20)) {
    promise.then(() => {
      seen.push(i);
      if (i % 5 === 0) late.push(promise.then(() => seen.push("late " + i)));
    });
  }
  resolve();
  await promise;
  await Promise.all(late);
  expect(seen).toEqual([...range(20), "late 0", "late 5", "late 10", "late 15"]);
});

test("a reaction that throws leaves the ones after it to run", async () => {
  const { promise, resolve } = waiting();
  const results = range(30).map((i) => promise.then(() => {
    if (i % 3 === 0) throw new RangeError("reaction " + i);
    return i;
  }));
  resolve();
  const settled = await Promise.allSettled(results);
  expect(settled.map((s) => (s.status === "rejected" ? s.reason.message : s.value)))
    .toEqual(range(30).map((i) => (i % 3 === 0 ? "reaction " + i : i)));
});

test("reactions on many promises at once stay with their own promise", async () => {
  const promises = range(30).map(waiting);
  const seen = promises.map(() => []);
  for (const round of range(25)) {
    promises.forEach(({ promise }, i) => promise.then((v) => seen[i].push(v + ":" + round)));
  }
  promises.forEach(({ resolve }, i) => resolve(i));
  await Promise.all(promises.map((p) => p.promise));
  await undefined;
  expect(seen).toEqual(promises.map((_, i) => range(25).map((round) => i + ":" + round)));
});

test("the reactions survive collections before and after the promise settles", async () => {
  const { promise, resolve } = waiting();
  const sum = [];
  for (const i of range(700)) {
    promise.then((v) => sum.push(v.n + i));
    if (i % 100 === 0) Goccia.gc();
  }
  resolve({ n: 1 });
  Goccia.gc();
  await promise;
  expect(sum).toEqual(range(700).map((i) => i + 1));
});
