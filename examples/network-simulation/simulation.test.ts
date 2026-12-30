import { expect, test } from "vitest";
import { runWorld } from "./world.ts";

const chargedTwice = (charges: string[]) =>
  charges.find((order, index) => charges.indexOf(order) !== index);

if (globalThis.world) {
  test(`nobody pays twice in world ${world}`, async () => {
    const charges = await runWorld(world, console.log);
    expect(chargedTwice(charges)).toBeUndefined();
  });
} else {
  test("nobody pays twice", async () => {
    const seeds = Array.from({ length: 5000 }, (_, index) => index + 1);
    for (const seed of seeds) {
      const twice = chargedTwice(await runWorld(seed));
      if (twice) throw new Error(`world ${seed} charges ${twice} twice`);
    }
    console.log(`${seeds.length} worlds, and nobody pays twice`);
  });
}
