/*---
description: In a scan ahead of the parse a line break after an asserted type ends the statement before a line that starts with a bracket or a template literal, so the next statement's comma and / are read as the parse reads them
features: [arrow-function, default-parameters]
---*/

test("a bracket, a group and a template literal after a declaration that an asserted type ends", () => {
  const n = 1
  let y = 6
  const f = (a = () => {
    let z = n as number
    [y] = [8], y / 2
    return z / y
  }, b = () => {
    let z = [n] satisfies Array<number>
    (y = 4), y / 2
    return z.length / y
  }, c = () => {
    let z = n as const
    `${y / 2}`, y / 2
    return z / y
  }) => [a, b, c]
  const [a, b, c] = f()

  expect([a(), b(), c()]).toEqual([1 / 8, 1 / 4, 1 / 4])
})
