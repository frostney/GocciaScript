/*---
description: Without ASI a function's type parameter list with a line break between every two tokens is still skipped, and the statement after the function runs (#2828)
features: [types-as-comments]
---*/

class Foo { static A = 1 }
class Bar {}
let x = 0;
let n = 0;

function
  D1
  <
  U
  >
  (
  a
  :
  U
  )
  {
  return a
  };
n++;

function
  D2
  <
  U
  extends
  number
  =
  1
  >
  (
  )
  {
  };
n++;

const
  D3
  =
  function
  <
  U
  >
  (
  )
  {
  };
n++;

describe("a function's type parameters broken across lines", () => {
  test("the statement after each one runs", () => {
    expect(n).toBe(3);
  });
});
