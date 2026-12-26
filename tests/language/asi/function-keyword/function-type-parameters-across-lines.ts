/*---
description: Under ASI a function's type parameter list broken at any line break is still skipped, and the statement after the function runs (#2828)
features: [automatic-semicolon-insertion, types-as-comments]
---*/

class Foo { static A = 1 }
class Bar {}
let x = 0
let n = 0

function
  D1 < U > ( a : U ) { return a }
n++

function D2
  < U > ( a : U ) { return a }
n++

function D3 <
  U > ( a : U ) { return a }
n++

function D4 < U
  > ( a : U ) { return a }
n++

function D5 < U >
  ( a : U ) { return a }
n++

function D6 < U > (
  a : U ) { return a }
n++

function D7 < U > ( a
  : U ) { return a }
n++

function D8 < U > ( a :
  U ) { return a }
n++

function D9 < U > ( a : U
  ) { return a }
n++

function D10 < U > ( a : U )
  { return a }
n++

function D11 < U > ( a : U ) {
  return a }
n++

function D12 < U > ( a : U ) { return a
  }
n++

function
  D13 < U extends number = 1 > ( ) { }
n++

function D14
  < U extends number = 1 > ( ) { }
n++

function D15 <
  U extends number = 1 > ( ) { }
n++

function D16 < U
  extends number = 1 > ( ) { }
n++

function D17 < U extends
  number = 1 > ( ) { }
n++

function D18 < U extends number
  = 1 > ( ) { }
n++

function D19 < U extends number =
  1 > ( ) { }
n++

function D20 < U extends number = 1
  > ( ) { }
n++

function D21 < U extends number = 1 >
  ( ) { }
n++

function D22 < U extends number = 1 > (
  ) { }
n++

function D23 < U extends number = 1 > ( )
  { }
n++

function D24 < U extends number = 1 > ( ) {
  }
n++

const
  D25 = function < U > ( ) { }
n++

const D26
  = function < U > ( ) { }
n++

const D27 =
  function < U > ( ) { }
n++

const D28 = function
  < U > ( ) { }
n++

const D29 = function <
  U > ( ) { }
n++

const D30 = function < U
  > ( ) { }
n++

const D31 = function < U >
  ( ) { }
n++

const D32 = function < U > (
  ) { }
n++

const D33 = function < U > ( )
  { }
n++

const D34 = function < U > ( ) {
  }
n++

describe("a function's type parameters broken across lines", () => {
  test("the statement after each one runs", () => {
    expect(n).toBe(34)
  })
})
