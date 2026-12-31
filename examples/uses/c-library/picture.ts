// The game without a window: it throws one ball and draws the wall a second
// later. raylib draws in memory here, so this needs no display.
import { load } from "./header.ts";
import { makeWall } from "./wall.ts";

const rl = load("raylib.h", "raylib");

const color = (r: number, g: number, b: number) => rl.Color.create({ r, g, b, a: 255 });
const [PAPER, GROUND, BALL] = [color(244, 236, 216), color(201, 185, 142), color(45, 74, 43)];
const BRICKS = [color(165, 86, 22), color(190, 112, 48), color(140, 70, 20)];
const SCALE = 64;
const at = (x: number, y: number) => rl.Vector2.create({ x: 960 + x * SCALE, y: 1000 - y * SCALE });

const wall = makeWall();
const before = wall.boxes();
wall.throwBall(0, 4);
for (const _ of Array(60)) wall.step();
const boxes = wall.boxes();

rl.SetTraceLogLevel(rl.LOG_WARNING);
const image = rl.GenImageColor(1920, 1080, PAPER);
rl.ImageDrawRectangle(image, 0, 1000, 1920, 80, GROUND);
for (const [i, { x, y, c, s }] of boxes.entries()) {
  const corner = (dx: number, dy: number) => at(x + dx * c - dy * s, y + dx * s + dy * c);
  const [a, b, d, e] = [corner(-0.48, -0.5), corner(0.48, -0.5), corner(0.48, 0.5), corner(-0.48, 0.5)];
  rl.ImageDrawTriangle(image, a, b, d, BRICKS[i % 3]);
  rl.ImageDrawTriangle(image, a, d, e, BRICKS[i % 3]);
  rl.ImageDrawLineEx(image, a, d, 3, BRICKS[i % 3]);
}
for (const { x, y } of wall.balls()) rl.ImageDrawCircleV(image, at(x, y), 0.9 * SCALE | 0, BALL);
rl.ImageResize(image, 960, 540);
rl.ExportImage(image, "wall.png");

const moved = boxes.filter(({ x, y }, i) => Math.hypot(x - before[i].x, y - before[i].y) > 0.5).length;
console.log(`The ball moved ${moved} of ${boxes.length} boxes. The picture is wall.png.`);
