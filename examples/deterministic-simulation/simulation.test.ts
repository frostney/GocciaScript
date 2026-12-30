import { expect, test, vi } from "vitest";
import { createProvider } from "provider";
import { CONNECTIONS, randomFrom } from "./network.ts";
import { pay } from "./shop.ts";

const wait = (ms: number) => new Promise((resolve) => setTimeout(resolve, ms));

// One payment over one connection. The clock is simulated, and the seed decides everything else.
const payOver = async (connection: string, seed: number) => {
  const { fastest, slowest, lost } = CONNECTIONS[connection];
  const random = randomFrom(seed);
  vi.useFakeTimers({ now: 0 });
  const log = [];
  const say = (line: string) => log.push(`${(Date.now() / 1000).toFixed(3)} s  ${line}`);
  const console = vi.spyOn(globalThis.console, "log").mockImplementation(say);

  const travel = async (packet: string) => {
    if (random() < lost) {
      say(`network   ${packet} is lost`);
      return new Promise(() => {});
    }
    await wait(fastest + (slowest - fastest) * random() ** 3); // Most packets are fast.
  };

  let charges = 0;
  const provider = createProvider(async (amount) => {
    await wait(300 + 1200 * random());
    charges += 1;
    say(`bank      charges €${amount}`);
    return `receipt ${charges}`;
  });

  vi.stubGlobal("fetch", async (url, { headers, body }) => {
    const request = headers["x-request"];
    await travel(`request ${request}`);
    say(`provider  has request ${request}`);
    const receipt = await provider(headers["idempotency-key"], Number(body));
    await travel(`answer ${request}`);
    say(`shop      has ${receipt}, for request ${request}`);
    return new Response(receipt);
  });

  const payment = pay("order 1", 40).catch((error) => {
    if (error.message !== "The payment failed") throw error; // With enough lost packets, it may.
  });
  await vi.advanceTimersByTimeAsync(60_000);
  await payment;
  vi.unstubAllGlobals();
  vi.useRealTimers();
  console.mockRestore();
  return { charges, log };
};

if (globalThis.seed) {
  test(`one payment over ${connection}, seed ${seed}`, async () => {
    const { charges, log } = await payOver(connection, seed);
    console.log(log.join("\n"));
    expect(charges).toBeLessThan(2);
  });
} else {
  test.each(Object.keys(CONNECTIONS))("nobody pays twice over %s", async (connection) => {
    const seeds = Array.from({ length: 1000 }, (_, index) => index + 1);
    const twice = [];
    for (const seed of seeds) {
      if ((await payOver(connection, seed)).charges > 1) twice.push(seed);
    }
    const first = twice.length > 0 ? `, the first with seed ${twice[0]}` : "";
    console.log(`${connection}: ${twice.length} of ${seeds.length} customers pay twice${first}`);
    expect(twice.length).toBe(0);
  });
}
