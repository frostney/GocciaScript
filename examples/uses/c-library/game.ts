// A window to throw balls at the wall in. raylib opens it and draws.
import { load } from "./header.ts";
import { makeWall } from "./wall.ts";

const rl = load("raylib.h", "raylib");

const color = (r: number, g: number, b: number) => rl.Color.create({ r, g, b, a: 255 });
const [PAPER, GROUND, BALL] = [color(244, 236, 216), color(201, 185, 142), color(45, 74, 43)];
const BRICKS = [color(165, 86, 22), color(190, 112, 48), color(140, 70, 20)];
const SCALE = 32;
const at = (x: number, y: number) => rl.Vector2.create({ x: 480 + x * SCALE, y: 500 - y * SCALE });

rl.SetTraceLogLevel(rl.LOG_WARNING);
rl.SetConfigFlags(rl.FLAG_MSAA_4X_HINT | rl.FLAG_VSYNC_HINT);
rl.InitWindow(960, 540, "Click to throw a ball, press R to rebuild the wall");
rl.SetTargetFPS(60);

let wall = makeWall();
while (!rl.WindowShouldClose()) {
  if (rl.IsMouseButtonPressed(rl.MOUSE_BUTTON_LEFT)) {
    const { x, y } = rl.GetMousePosition();
    wall.throwBall((x - 480) / SCALE, (500 - y) / SCALE);
  }
  if (rl.IsKeyPressed(rl.KEY_R)) {
    wall.destroy();
    wall = makeWall();
  }
  wall.step();

  rl.BeginDrawing();
  rl.ClearBackground(PAPER);
  rl.DrawRectangle(0, 500, 960, 40, GROUND);
  const size = { width: 0.96 * SCALE, height: SCALE };
  for (const [i, { x, y, c, s }] of wall.boxes().entries()) {
    const middle = rl.Vector2.create({ x: size.width / 2, y: size.height / 2 });
    rl.DrawRectanglePro(rl.Rectangle.create({ ...at(x, y), ...size }), middle, (-Math.atan2(s, c) * 180) / Math.PI, BRICKS[i % 3]);
  }
  for (const { x, y } of wall.balls()) rl.DrawCircleV(at(x, y), 0.9 * SCALE, BALL);
  rl.EndDrawing();
}
wall.destroy();
rl.CloseWindow();
