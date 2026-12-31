#!/usr/bin/env bun

/**
 * Records the wall of the clip `clibrary`: throws a ball in the example
 * `examples/uses/c-library` with the `GocciaRunner` on the PATH, and writes
 * where each box and the ball are to `clips/wall.js`. Run it after changing
 * that example, and then `bun scripts/build-home-clips.ts clibrary`.
 */

import { rm } from "node:fs/promises";
import path from "node:path";
import { $ } from "bun";

const website = path.join(import.meta.dir, "..");
const example = path.join(website, "../examples/uses/c-library");
const program = path.join(example, "record.ts");

await $`sh libraries.sh`.cwd(example);
try {
  await Bun.write(
    program,
    `import { makeWall } from "./wall.ts";
const wall = makeWall();
wall.throwBall(0, 4);
const at = ({ x, y, c, s }) => [Math.round(x * 100), Math.round(y * 100), Math.round(Math.atan2(s, c) * 57.3)];
const frames = Array.from({ length: 48 }, () => {
  const frame = [...wall.boxes(), ...wall.balls()].map(at);
  wall.step();
  wall.step();
  return frame;
});
console.log("wall " + JSON.stringify(frames));
`,
  );
  const output = await $`GocciaRunner record.ts --allow-ffi`
    .cwd(example)
    .text();
  const wall = output.match(/^wall (.*)$/m)?.[1];
  if (!wall) throw new Error(`record.ts printed no wall:\n${output}`);
  await Bun.write(
    path.join(website, "clips/wall.js"),
    `// Written by scripts/record-wall.ts from examples/uses/c-library, every second
// step: the place of each box and, last, of the ball, in hundredths, and how far
// it has turned, in degrees.
const WALL = ${wall};
`,
  );
} finally {
  await rm(program, { force: true });
}
