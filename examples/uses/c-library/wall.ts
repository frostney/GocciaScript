// A wall of boxes and a ball to throw at it. Box2D works out how they move.
import { load } from "./header.ts";

const b2 = load("box2d/box2d.h", "box2d");

const ROWS = 9;
const COLUMNS = 7;

export const makeWall = () => {
  const world = b2.b2CreateWorld(b2.b2DefaultWorldDef());

  const add = (type: number, x: number, y: number, speed = { x: 0, y: 0 }) => {
    const body = b2.b2DefaultBodyDef();
    body.type = type;
    body.position = b2.b2Vec2.create({ x, y });
    body.linearVelocity = b2.b2Vec2.create(speed);
    return b2.b2CreateBody(world, body);
  };
  const place = (body) => {
    const { x, y } = b2.b2Body_GetPosition(body);
    const { c, s } = b2.b2Body_GetRotation(body);
    return { x, y, c, s };
  };

  b2.b2CreatePolygonShape(add(b2.b2_staticBody, 0, -1), b2.b2DefaultShapeDef(), b2.b2MakeBox(100, 1));
  const boxes = Array.from({ length: ROWS * COLUMNS }, (_, i) => {
    const row = Math.floor(i / COLUMNS);
    const box = add(b2.b2_dynamicBody, (i % COLUMNS) + (row % 2) / 2, row + 0.5);
    b2.b2CreatePolygonShape(box, b2.b2DefaultShapeDef(), b2.b2MakeBox(0.48, 0.5));
    return box;
  });
  const balls = [];

  return {
    /** Throws a ball from the left at a point of the wall. */
    throwBall(x: number, y: number) {
      const [dx, dy] = [x + 14, y - 3];
      const distance = Math.hypot(dx, dy);
      // The ball starts at (-14, 3), so a throw at that point has no direction.
      if (distance === 0) return;
      const ball = add(b2.b2_dynamicBody, -14, 3, { x: (dx / distance) * 45, y: (dy / distance) * 45 });
      const shape = b2.b2DefaultShapeDef();
      shape.density = 4;
      b2.b2CreateCircleShape(ball, shape, b2.b2Circle.create({ radius: 0.9 }));
      balls.push(ball);
    },
    step: () => b2.b2World_Step(world, 1 / 60, 4),
    boxes: () => boxes.map(place),
    balls: () => balls.map(place),
    /** Gives back the memory of Box2D's world. */
    destroy: () => b2.b2DestroyWorld(world),
  };
};
