/*---
description: The expressions in a function's overload signature are read and never run
features: [types-as-comments, compat-function]
---*/

const log: string[] = [];
const note = (what: string): any => { log.push(what); return what; };

test("an overload signature's default values and computed keys do not run", () => {
  log.length = 0;
  function area({ [note("key")]: a = note("default") }: any): number;
  function area(a: any, b = note("second")): number;
  function area(shape: any): number { return shape; }
  expect(area(3)).toBe(3);
  expect(area.length).toBe(1);
  expect(log).toEqual([]);
});

test("a signature may hold what its function's parameters may", () => {
  function kind(a = new.target, b = arguments.length): any;
  function kind(a: any): any { return a; }
  async function wait(a = { await: 1 }.await): Promise<any>;
  async function wait(a: any): Promise<any> { return a; }
  expect(kind("kind")).toBe("kind");
  return wait(1).then((value: any) => { expect(value).toBe(1); });
});
