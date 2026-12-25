/*---
description: many waiting timers run in due order and then in the order they were started, whatever was cleared
features: [Timers]
---*/

import { useFakeTimers, useRealTimers } from "goccia:timers";

// a fixed pseudorandom sequence, so a failure repeats
const sequence = (seed) => () => {
  seed = (seed * 48271) % 2147483647;
  return seed;
};

const wait = (delay) => new Promise((resolve) => setTimeout(resolve, delay));

test("timers started in any order of delays, a third of them cleared", async () => {
  const random = sequence(7);
  const ran = [];
  const started = Array.from({ length: 600 }, (_, index) => {
    const delay = random() % 50;
    return { index, delay, id: setTimeout(() => ran.push(index), delay) };
  });
  const cleared = started.filter(() => random() % 3 === 0);
  cleared.forEach(({ id }) => clearTimeout(id));
  await wait(100);
  const expected = started
    .filter((timer) => !cleared.includes(timer))
    .sort((a, b) => a.delay - b.delay || a.index - b.index)
    .map(({ index }) => index);
  expect(ran).toEqual(expected);
});

test("callbacks that start, clear and repeat timers", async () => {
  const log = [];
  const later = setTimeout(() => log.push("never"), 20);
  let ticks = 0;
  const interval = setInterval(() => {
    ticks += 1;
    log.push(`tick ${ticks}`);
    if (ticks === 3) clearInterval(interval);
  }, 10);
  setTimeout(() => {
    log.push("clears");
    clearTimeout(later);
    setTimeout(() => log.push("started at 15 for 20"), 5);
  }, 15);
  // cleared from its own callback, and from another timer due with it
  const own = setInterval(() => { log.push("own"); clearInterval(own); }, 12);
  setTimeout(() => clearInterval(other), 13);
  const other = setInterval(() => log.push("never"), 13);
  await wait(50);
  // the interval's second tick was started at 10, before the timeout started at 15
  expect(log).toEqual(["tick 1", "own", "clears", "tick 2", "started at 15 for 20", "tick 3"]);
});

test("most waiting timers cleared, again and again", async () => {
  const ran = [];
  setTimeout(() => ran.push("last"), 90);
  Array.from({ length: 40 }, (_, round) => {
    const ids = Array.from({ length: 20 }, () => setTimeout(() => ran.push("never"), 60 - round));
    ids.forEach((id) => clearTimeout(id));
    if (round % 10 === 0) setTimeout(() => ran.push(round), 80 - round);
  });
  await wait(100);
  expect(ran).toEqual([30, 20, 10, 0, "last"]);
});

test("a signal's timeout keeps its place while fake timers come and go", async () => {
  const ran = [];
  [30, 10, 20].forEach((delay) => {
    AbortSignal.timeout(delay).addEventListener("abort", () => ran.push(`signal ${delay}`));
  });
  setTimeout(() => ran.push("replaced by fake timers"), 5);
  useFakeTimers();
  setTimeout(() => ran.push("dropped with them"), 1);
  useRealTimers();
  setTimeout(() => ran.push("timeout 15"), 15);
  setTimeout(() => ran.push("timeout 10"), 10);
  await wait(50);
  expect(ran).toEqual(["signal 10", "timeout 10", "timeout 15", "signal 20", "signal 30"]);
});
