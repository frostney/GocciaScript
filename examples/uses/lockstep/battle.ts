// One player's copy of the battle. The players send each other their orders and
// nothing else: each computer works out the battle by itself, and gets the same one.
import { orders } from "./orders.json";

const TICKS = 1200;
const SPEED = 0.5;
const RANGE = 42;

const units = Array.from({ length: 72 }, (_, id) => {
  const side = id % 2 === 0 ? "red" : "blue";
  const squad = Math.floor(id / 2) % 3;
  const row = Math.floor(id / 18);
  const column = Math.floor(id / 6) % 3;
  const offset = [(column - 1) * 9, (row - 1.5) * 9];
  const x = (side === "red" ? 24 : 216) + offset[0];
  const y = 28 + squad * 52 + offset[1];
  return { side, squad, offset, x, y, target: [x, y], health: 10 };
});

const isAlive = (unit) => unit.health > 0;
const distance = (a, b) => Math.hypot(a.x - b.x, a.y - b.y);

const move = (unit) => {
  const [x, y] = unit.target;
  if (Math.hypot(x - unit.x, y - unit.y) < SPEED) return;
  const angle = Math.atan2(y - unit.y, x - unit.x) + (Math.random() - 0.5);
  unit.x += Math.cos(angle) * SPEED;
  unit.y += Math.sin(angle) * SPEED;
};

const shoot = (unit) => {
  if (Math.random() > 0.02) return;
  const enemies = units.filter((other) => isAlive(other) && other.side !== unit.side);
  const inRange = enemies.filter((other) => distance(unit, other) < RANGE);
  const enemy = inRange[Math.floor(Math.random() * inRange.length)];
  if (enemy) enemy.health -= Math.random() * 6;
};

// One number for the whole battle, down to the last bit of every position.
const checksum = () => {
  const state = Float64Array.from(units.flatMap(({ x, y, health }) => [x, y, health]));
  const bytes = new Uint8Array(state.buffer);
  const hash = bytes.reduce((sum, byte) => Math.imul(sum ^ byte, 16777619), 2166136261);
  return (hash >>> 0).toString(16).padStart(8, "0");
};

const count = (side: string) => units.filter((unit) => isAlive(unit) && unit.side === side).length;

for (const tick of Array(TICKS).keys()) {
  for (const { side, squad, go } of orders.filter((order) => order.tick === tick)) {
    for (const unit of units) {
      if (unit.side === side && unit.squad === squad) {
        unit.target = [go[0] + unit.offset[0], go[1] + unit.offset[1]];
      }
    }
  }
  for (const unit of units.filter(isAlive)) {
    move(unit);
    shoot(unit);
  }
  if ((tick + 1) % 300 === 0) {
    console.log(`tick ${tick + 1}: ${count("red")} red, ${count("blue")} blue, battle ${checksum()}`);
  }
}
