#!/usr/bin/env bun

/**
 * Records the battle of the clip `lockstep`: runs `examples/uses/lockstep` with
 * the `GocciaRunner` on the PATH and a line added that prints every tenth tick,
 * and writes that and the orders to `clips/battle.js`. Run it after changing that example, and then
 * `bun scripts/build-home-clips.ts lockstep`.
 */

import { cp, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import path from "node:path";
import { $ } from "bun";

const website = path.join(import.meta.dir, "..");
const example = path.join(website, "../examples/uses/lockstep");

const ADDED: [line: string, withRecord: string][] = [
  ["const units =", "const hits = [];\nconst units ="],
  [
    "if (enemy) enemy.health -= Math.random() * 6;",
    "if (enemy) { enemy.health -= Math.random() * 6; hits.push(units.indexOf(unit), units.indexOf(enemy)); }",
  ],
  [
    "  if ((tick + 1) % 300 === 0) {",
    `  if (tick % 10 === 0) {
    const places = units.map((unit) => isAlive(unit) ? [Math.round(unit.x * 2), Math.round(unit.y * 2)] : 0);
    console.log("frame " + JSON.stringify([places, checksum(), hits]));
    hits.length = 0;
  }
  if ((tick + 1) % 300 === 0) {`,
  ],
];

const copy = await mkdtemp(path.join(tmpdir(), "goccia-battle-"));
try {
  await cp(example, copy, { recursive: true });
  const program = path.join(copy, "battle.ts");
  let source = await Bun.file(program).text();
  for (const [line, withRecord] of ADDED) {
    if (source.split(line).length !== 2)
      throw new Error(`battle.ts has to have this line once: ${line}`);
    source = source.replace(line, () => withRecord);
  }
  await Bun.write(program, source);
  const output = await $`GocciaRunner battle.ts --deterministic`
    .cwd(copy)
    .text();
  const frames = [...output.matchAll(/^frame (.*)$/gm)].map(
    ([, frame]) => frame,
  );
  const { orders }: { orders: { tick: number; side: string }[] } =
    await Bun.file(path.join(example, "orders.json")).json();
  await Bun.write(
    path.join(website, "clips/battle.js"),
    `// Written by scripts/record-battle.ts from examples/uses/lockstep, every tenth
// tick: where each unit is, in half steps (0 when it has fallen), the battle's
// checksum, and who hit whom since the tick before.
const BATTLE = [${frames.join(",")}];
// The tick and the side of each order.
const ORDERS = ${JSON.stringify(orders.map(({ tick, side }) => [tick, side]))};
`,
  );
  console.log(`clips/battle.js: ${frames.length} ticks`);
} finally {
  await rm(copy, { recursive: true });
}
