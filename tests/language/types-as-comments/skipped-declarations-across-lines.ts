/*---
description: Without ASI a type alias, an interface, a declare declaration, a type parameter list and an extends clause's type arguments with a line break at every place TypeScript reads across are still skipped whole, and the statement after each runs (#2693, #2828, #3519)
features: [types-as-comments]
---*/

class Foo { static A = 1 }
class Bar {}
let x = 0;
let n = 0;

type D1
  =
  number;
n++;

type D2
  =
  {
  a
  :
  number
  ;
  b
  :
  string
  };
n++;

type D3
  <
  U
  >
  =
  U;
n++;

type D4
  <
  U
  =
  number
  >
  =
  U;
n++;

type D5
  <
  U
  extends
  string
  =
  "a"
  >
  =
  U [
  ];
n++;

type D6
  =
  (
  a
  :
  number
  )
  =>
  void;
n++;

type D7
  =
  typeof
  x;
n++;

type D8
  <
  U
  >
  =
  U extends
  string
  ?
  1
  :
  2;
n++;

type D9
  =
  [
  number
  ,
  string
  ];
n++;

type D10
  =
  Foo <
  Bar
  >;
n++;

interface D11
  {
  a
  :
  number
  };
n++;

interface D12
  {
  a
  :
  number
  ;
  b
  (
  )
  :
  void
  };
n++;

interface D13
  <
  U
  =
  number
  >
  {
  a
  :
  U
  };
n++;

interface D14
  extends
  Foo
  <
  number
  >
  ,
  Bar
  {
  };
n++;

interface D15
  {
  [
  k
  :
  string
  ]
  :
  number
  };
n++;

interface D16
  {
  new
  (
  )
  :
  Foo
  };
n++;

interface D17
  {
  a
  ?
  :
  number
  ,
  b
  :
  string
  };
n++;

declare const
  D18
  :
  number;
n++;

declare const
  D19
  =
  1;
n++;

declare let
  D20
  :
  number
  ,
  D20b
  :
  string;
n++;

declare var
  D21
  :
  number;
n++;

declare const
  D22
  =
  "s";
n++;

declare const
  D23
  =
  -
  1;
n++;

declare const
  D24
  =
  Foo . A;
n++;

declare let
  D25
  :
  number
  =
  1;
n++;

declare function
  D26
  (
  a
  :
  number
  )
  :
  void;
n++;

declare function
  D27
  <
  U
  >
  (
  a
  :
  U
  )
  :
  U;
n++;

declare class
  D28
  {
  a
  :
  number
  };
n++;

declare class
  D29
  {
  m
  (
  )
  :
  void
  ;
  get
  p
  (
  )
  :
  number
  ;
  set
  p
  (
  v
  :
  number
  )
  };
n++;

declare class
  D30
  <
  U
  >
  extends
  Foo
  {
  };
n++;

declare class
  D31
  {
  static
  s
  :
  number
  =
  1
  ;
  [
  k
  :
  string
  ]
  :
  any
  };
n++;

declare class
  D32
  extends
  Foo
  <
  number
  >
  {
  m
  <
  U
  >
  (
  )
  :
  U
  };
n++;

declare enum
  D33
  {
  A
  =
  1
  ,
  B
  ,
  C
  =
  A
  <<
  2
  };
n++;

declare abstract class
  D34
  {
  abstract m
  (
  )
  :
  void
  };
n++;

const
  D35
  =
  <
  U
  ,
  >
  (
  a
  :
  U
  ) =>
  a;
n++;

class
  D36
  <
  U
  >
  {
  };
n++;

class
  D37
  {
  m
  <
  U
  >
  (
  )
  {
  }
  };
n++;

const
  D38
  =
  async <
  U
  ,
  >
  (
  ) =>
  1;
n++;

class
  D39
  extends
  Foo
  <
  number
  >
  {
  };
n++;

class
  D40
  extends
  Foo
  <
  {
  a
  :
  1
  }
  >
  {
  };
n++;

const
  D41
  =
  class
  extends
  Foo
  <
  number
  >
  {
  };
n++;

class
  D42
  extends
  Foo
  <
  number
  ,
  string
  >
  implements
  Bar
  <
  1
  >
  {
  };
n++;

describe("a skipped declaration broken across lines", () => {
  test("the statement after each one runs", () => {
    expect(n).toBe(42);
  });
});
