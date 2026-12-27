/*---
description: A '/' after type arguments or an asserted type divides in declarations that only a file's top level takes
features: [types-as-comments]
---*/

export type Key = { [new Box<number> / 2]: string };

export interface Members {
  [x as Array<number> / 2]: string;
}

declare global {
  interface Extended {
    [new Box<number> / 2]: string;
  }
  let shared: { [`${new Box<number> / 2}`]: string };
}

declare module "shapes" {
  export const y: { [(new Box<number> / 2)]: string };
  export default new Box<number> / 2;
}

const ran = 6 / 2;

test("the code after the declarations runs", () => {
  expect(ran).toBe(3);
});
