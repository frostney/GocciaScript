// One world: a clock, a network, a bank and three customers. The seed decides
// every delay in it, so the same seed gives the same world again.
import { vi } from "vitest";
import { pay } from "./checkout.ts";
import { createPayments } from "payments";

const randomFrom = (seed: number) => {
  let state = seed * 7919;
  return () => {
    state = (state * 48271) % 2147483647;
    return state / 2147483647;
  };
};
const pause = (ms: number) => new Promise((resolve) => setTimeout(resolve, ms));

export const runWorld = async (seed: number, log = (line: string) => {}) => {
  const random = randomFrom(seed);
  vi.useFakeTimers({ now: 0 });
  const dice = vi.spyOn(Math, "random").mockImplementation(random);

  const say = (who: string, what: string) => log(`${(Date.now() / 1000).toFixed(3)} s  ${who} ${what}`);
  // Mostly fast, and now and then up to `worst` milliseconds late.
  const delay = (usual: number, worst: number) =>
    pause(usual * (1 + random()) + (random() < 0.004 ? worst * random() : 0));

  const charges = [];
  const payments = createPayments(async (order) => {
    await delay(200, 3000);
    charges.push(order);
    say("bank   ", `charges ${order}`);
    return `receipt ${charges.length}`;
  });

  vi.stubGlobal("fetch", async (url, { body: order }) => {
    say(order, "asks to pay");
    await delay(10, 2000);
    const receipt = await payments(order);
    await delay(10, 2000);
    say(order, `gets ${receipt}`);
    return receipt;
  });

  const customers = ["order 1", "order 2", "order 3"].map(async (order) => {
    await pause(2000 * random());
    await pay(order);
  });
  await vi.advanceTimersByTimeAsync(60_000);
  await Promise.all(customers);

  vi.useRealTimers();
  vi.unstubAllGlobals();
  dice.mockRestore();
  return charges;
};
