/*---
description: Under ASI a type alias, an interface, a declare declaration, a type parameter list and an extends clause's type arguments broken at any line break TypeScript reads across are still skipped whole, and the statement after each runs (#2693, #2828, #3519)
features: [automatic-semicolon-insertion, types-as-comments]
---*/

class Foo { static A = 1 }
class Bar {}
let x = 0
let n = 0

type D1
  = number
n++

type D2 =
  number
n++

type D3
  = { a : number ; b : string }
n++

type D4 =
  { a : number ; b : string }
n++

type D5 = {
  a : number ; b : string }
n++

type D6 = { a
  : number ; b : string }
n++

type D7 = { a :
  number ; b : string }
n++

type D8 = { a : number
  ; b : string }
n++

type D9 = { a : number ;
  b : string }
n++

type D10 = { a : number ; b
  : string }
n++

type D11 = { a : number ; b :
  string }
n++

type D12 = { a : number ; b : string
  }
n++

type D13
  < U > = U
n++

type D14 <
  U > = U
n++

type D15 < U
  > = U
n++

type D16 < U >
  = U
n++

type D17 < U > =
  U
n++

type D18
  < U = number > = U
n++

type D19 <
  U = number > = U
n++

type D20 < U
  = number > = U
n++

type D21 < U =
  number > = U
n++

type D22 < U = number
  > = U
n++

type D23 < U = number >
  = U
n++

type D24 < U = number > =
  U
n++

type D25
  < U extends string = "a" > = U [ ]
n++

type D26 <
  U extends string = "a" > = U [ ]
n++

type D27 < U
  extends string = "a" > = U [ ]
n++

type D28 < U extends
  string = "a" > = U [ ]
n++

type D29 < U extends string
  = "a" > = U [ ]
n++

type D30 < U extends string =
  "a" > = U [ ]
n++

type D31 < U extends string = "a"
  > = U [ ]
n++

type D32 < U extends string = "a" >
  = U [ ]
n++

type D33 < U extends string = "a" > =
  U [ ]
n++

type D34 < U extends string = "a" > = U [
  ]
n++

type D35
  = ( a : number ) => void
n++

type D36 =
  ( a : number ) => void
n++

type D37 = (
  a : number ) => void
n++

type D38 = ( a
  : number ) => void
n++

type D39 = ( a :
  number ) => void
n++

type D40 = ( a : number
  ) => void
n++

type D41 = ( a : number )
  => void
n++

type D42 = ( a : number ) =>
  void
n++

type D43
  = typeof x
n++

type D44 =
  typeof x
n++

type D45 = typeof
  x
n++

type D46
  < U > = U extends string ? 1 : 2
n++

type D47 <
  U > = U extends string ? 1 : 2
n++

type D48 < U
  > = U extends string ? 1 : 2
n++

type D49 < U >
  = U extends string ? 1 : 2
n++

type D50 < U > =
  U extends string ? 1 : 2
n++

type D51 < U > = U extends
  string ? 1 : 2
n++

type D52 < U > = U extends string
  ? 1 : 2
n++

type D53 < U > = U extends string ?
  1 : 2
n++

type D54 < U > = U extends string ? 1
  : 2
n++

type D55 < U > = U extends string ? 1 :
  2
n++

type D56
  = [ number , string ]
n++

type D57 =
  [ number , string ]
n++

type D58 = [
  number , string ]
n++

type D59 = [ number
  , string ]
n++

type D60 = [ number ,
  string ]
n++

type D61 = [ number , string
  ]
n++

type D62
  = Foo < Bar >
n++

type D63 =
  Foo < Bar >
n++

type D64 = Foo <
  Bar >
n++

type D65 = Foo < Bar
  >
n++

interface D66
  { a : number }
n++

interface D67 {
  a : number }
n++

interface D68 { a
  : number }
n++

interface D69 { a :
  number }
n++

interface D70 { a : number
  }
n++

interface D71
  { a : number ; b ( ) : void }
n++

interface D72 {
  a : number ; b ( ) : void }
n++

interface D73 { a
  : number ; b ( ) : void }
n++

interface D74 { a :
  number ; b ( ) : void }
n++

interface D75 { a : number
  ; b ( ) : void }
n++

interface D76 { a : number ;
  b ( ) : void }
n++

interface D77 { a : number ; b
  ( ) : void }
n++

interface D78 { a : number ; b (
  ) : void }
n++

interface D79 { a : number ; b ( )
  : void }
n++

interface D80 { a : number ; b ( ) :
  void }
n++

interface D81 { a : number ; b ( ) : void
  }
n++

interface D82
  < U = number > { a : U }
n++

interface D83 <
  U = number > { a : U }
n++

interface D84 < U
  = number > { a : U }
n++

interface D85 < U =
  number > { a : U }
n++

interface D86 < U = number
  > { a : U }
n++

interface D87 < U = number >
  { a : U }
n++

interface D88 < U = number > {
  a : U }
n++

interface D89 < U = number > { a
  : U }
n++

interface D90 < U = number > { a :
  U }
n++

interface D91 < U = number > { a : U
  }
n++

interface D92
  extends Foo < number > , Bar { }
n++

interface D93 extends
  Foo < number > , Bar { }
n++

interface D94 extends Foo
  < number > , Bar { }
n++

interface D95 extends Foo <
  number > , Bar { }
n++

interface D96 extends Foo < number
  > , Bar { }
n++

interface D97 extends Foo < number >
  , Bar { }
n++

interface D98 extends Foo < number > ,
  Bar { }
n++

interface D99 extends Foo < number > , Bar
  { }
n++

interface D100 extends Foo < number > , Bar {
  }
n++

interface D101
  { [ k : string ] : number }
n++

interface D102 {
  [ k : string ] : number }
n++

interface D103 { [
  k : string ] : number }
n++

interface D104 { [ k
  : string ] : number }
n++

interface D105 { [ k :
  string ] : number }
n++

interface D106 { [ k : string
  ] : number }
n++

interface D107 { [ k : string ]
  : number }
n++

interface D108 { [ k : string ] :
  number }
n++

interface D109 { [ k : string ] : number
  }
n++

interface D110
  { new ( ) : Foo }
n++

interface D111 {
  new ( ) : Foo }
n++

interface D112 { new
  ( ) : Foo }
n++

interface D113 { new (
  ) : Foo }
n++

interface D114 { new ( )
  : Foo }
n++

interface D115 { new ( ) :
  Foo }
n++

interface D116 { new ( ) : Foo
  }
n++

interface D117
  { a ? : number , b : string }
n++

interface D118 {
  a ? : number , b : string }
n++

interface D119 { a
  ? : number , b : string }
n++

interface D120 { a ?
  : number , b : string }
n++

interface D121 { a ? :
  number , b : string }
n++

interface D122 { a ? : number
  , b : string }
n++

interface D123 { a ? : number ,
  b : string }
n++

interface D124 { a ? : number , b
  : string }
n++

interface D125 { a ? : number , b :
  string }
n++

interface D126 { a ? : number , b : string
  }
n++

declare const
  D127 : number
n++

declare const D128
  : number
n++

declare const D129 :
  number
n++

declare const
  D130 = 1
n++

declare const D131
  = 1
n++

declare const D132 =
  1
n++

declare let
  D133 : number , D133b : string
n++

declare let D134
  : number , D134b : string
n++

declare let D135 :
  number , D135b : string
n++

declare let D136 : number
  , D136b : string
n++

declare let D137 : number ,
  D137b : string
n++

declare let D138 : number , D138b
  : string
n++

declare let D139 : number , D139b :
  string
n++

declare var
  D140 : number
n++

declare var D141
  : number
n++

declare var D142 :
  number
n++

declare const
  D143 = "s"
n++

declare const D144
  = "s"
n++

declare const D145 =
  "s"
n++

declare const
  D146 = - 1
n++

declare const D147
  = - 1
n++

declare const D148 =
  - 1
n++

declare const D149 = -
  1
n++

declare const
  D150 = Foo . A
n++

declare const D151
  = Foo . A
n++

declare const D152 =
  Foo . A
n++

declare let
  D153 : number = 1
n++

declare let D154
  : number = 1
n++

declare let D155 :
  number = 1
n++

declare let D156 : number
  = 1
n++

declare let D157 : number =
  1
n++

declare function
  D158 ( a : number ) : void
n++

declare function D159
  ( a : number ) : void
n++

declare function D160 (
  a : number ) : void
n++

declare function D161 ( a
  : number ) : void
n++

declare function D162 ( a :
  number ) : void
n++

declare function D163 ( a : number
  ) : void
n++

declare function D164 ( a : number )
  : void
n++

declare function D165 ( a : number ) :
  void
n++

declare function
  D166 < U > ( a : U ) : U
n++

declare function D167
  < U > ( a : U ) : U
n++

declare function D168 <
  U > ( a : U ) : U
n++

declare function D169 < U
  > ( a : U ) : U
n++

declare function D170 < U >
  ( a : U ) : U
n++

declare function D171 < U > (
  a : U ) : U
n++

declare function D172 < U > ( a
  : U ) : U
n++

declare function D173 < U > ( a :
  U ) : U
n++

declare function D174 < U > ( a : U
  ) : U
n++

declare function D175 < U > ( a : U )
  : U
n++

declare function D176 < U > ( a : U ) :
  U
n++

declare class
  D177 { a : number }
n++

declare class D178
  { a : number }
n++

declare class D179 {
  a : number }
n++

declare class D180 { a
  : number }
n++

declare class D181 { a :
  number }
n++

declare class D182 { a : number
  }
n++

declare class
  D183 { m ( ) : void ; get p ( ) : number ; set p ( v : number ) }
n++

declare class D184
  { m ( ) : void ; get p ( ) : number ; set p ( v : number ) }
n++

declare class D185 {
  m ( ) : void ; get p ( ) : number ; set p ( v : number ) }
n++

declare class D186 { m
  ( ) : void ; get p ( ) : number ; set p ( v : number ) }
n++

declare class D187 { m (
  ) : void ; get p ( ) : number ; set p ( v : number ) }
n++

declare class D188 { m ( )
  : void ; get p ( ) : number ; set p ( v : number ) }
n++

declare class D189 { m ( ) :
  void ; get p ( ) : number ; set p ( v : number ) }
n++

declare class D190 { m ( ) : void
  ; get p ( ) : number ; set p ( v : number ) }
n++

declare class D191 { m ( ) : void ;
  get p ( ) : number ; set p ( v : number ) }
n++

declare class D192 { m ( ) : void ; get
  p ( ) : number ; set p ( v : number ) }
n++

declare class D193 { m ( ) : void ; get p
  ( ) : number ; set p ( v : number ) }
n++

declare class D194 { m ( ) : void ; get p (
  ) : number ; set p ( v : number ) }
n++

declare class D195 { m ( ) : void ; get p ( )
  : number ; set p ( v : number ) }
n++

declare class D196 { m ( ) : void ; get p ( ) :
  number ; set p ( v : number ) }
n++

declare class D197 { m ( ) : void ; get p ( ) : number
  ; set p ( v : number ) }
n++

declare class D198 { m ( ) : void ; get p ( ) : number ;
  set p ( v : number ) }
n++

declare class D199 { m ( ) : void ; get p ( ) : number ; set
  p ( v : number ) }
n++

declare class D200 { m ( ) : void ; get p ( ) : number ; set p
  ( v : number ) }
n++

declare class D201 { m ( ) : void ; get p ( ) : number ; set p (
  v : number ) }
n++

declare class D202 { m ( ) : void ; get p ( ) : number ; set p ( v
  : number ) }
n++

declare class D203 { m ( ) : void ; get p ( ) : number ; set p ( v :
  number ) }
n++

declare class D204 { m ( ) : void ; get p ( ) : number ; set p ( v : number
  ) }
n++

declare class D205 { m ( ) : void ; get p ( ) : number ; set p ( v : number )
  }
n++

declare class
  D206 < U > extends Foo { }
n++

declare class D207
  < U > extends Foo { }
n++

declare class D208 <
  U > extends Foo { }
n++

declare class D209 < U
  > extends Foo { }
n++

declare class D210 < U >
  extends Foo { }
n++

declare class D211 < U > extends
  Foo { }
n++

declare class D212 < U > extends Foo
  { }
n++

declare class D213 < U > extends Foo {
  }
n++

declare class
  D214 { static s : number = 1 ; [ k : string ] : any }
n++

declare class D215
  { static s : number = 1 ; [ k : string ] : any }
n++

declare class D216 {
  static s : number = 1 ; [ k : string ] : any }
n++

declare class D217 { static
  s : number = 1 ; [ k : string ] : any }
n++

declare class D218 { static s
  : number = 1 ; [ k : string ] : any }
n++

declare class D219 { static s :
  number = 1 ; [ k : string ] : any }
n++

declare class D220 { static s : number
  = 1 ; [ k : string ] : any }
n++

declare class D221 { static s : number =
  1 ; [ k : string ] : any }
n++

declare class D222 { static s : number = 1
  ; [ k : string ] : any }
n++

declare class D223 { static s : number = 1 ;
  [ k : string ] : any }
n++

declare class D224 { static s : number = 1 ; [
  k : string ] : any }
n++

declare class D225 { static s : number = 1 ; [ k
  : string ] : any }
n++

declare class D226 { static s : number = 1 ; [ k :
  string ] : any }
n++

declare class D227 { static s : number = 1 ; [ k : string
  ] : any }
n++

declare class D228 { static s : number = 1 ; [ k : string ]
  : any }
n++

declare class D229 { static s : number = 1 ; [ k : string ] :
  any }
n++

declare class D230 { static s : number = 1 ; [ k : string ] : any
  }
n++

declare class
  D231 extends Foo < number > { m < U > ( ) : U }
n++

declare class D232
  extends Foo < number > { m < U > ( ) : U }
n++

declare class D233 extends
  Foo < number > { m < U > ( ) : U }
n++

declare class D234 extends Foo
  < number > { m < U > ( ) : U }
n++

declare class D235 extends Foo <
  number > { m < U > ( ) : U }
n++

declare class D236 extends Foo < number
  > { m < U > ( ) : U }
n++

declare class D237 extends Foo < number >
  { m < U > ( ) : U }
n++

declare class D238 extends Foo < number > {
  m < U > ( ) : U }
n++

declare class D239 extends Foo < number > { m
  < U > ( ) : U }
n++

declare class D240 extends Foo < number > { m <
  U > ( ) : U }
n++

declare class D241 extends Foo < number > { m < U
  > ( ) : U }
n++

declare class D242 extends Foo < number > { m < U >
  ( ) : U }
n++

declare class D243 extends Foo < number > { m < U > (
  ) : U }
n++

declare class D244 extends Foo < number > { m < U > ( )
  : U }
n++

declare class D245 extends Foo < number > { m < U > ( ) :
  U }
n++

declare class D246 extends Foo < number > { m < U > ( ) : U
  }
n++

declare enum
  D247 { A = 1 , B , C = A << 2 }
n++

declare enum D248
  { A = 1 , B , C = A << 2 }
n++

declare enum D249 {
  A = 1 , B , C = A << 2 }
n++

declare enum D250 { A
  = 1 , B , C = A << 2 }
n++

declare enum D251 { A =
  1 , B , C = A << 2 }
n++

declare enum D252 { A = 1
  , B , C = A << 2 }
n++

declare enum D253 { A = 1 ,
  B , C = A << 2 }
n++

declare enum D254 { A = 1 , B
  , C = A << 2 }
n++

declare enum D255 { A = 1 , B ,
  C = A << 2 }
n++

declare enum D256 { A = 1 , B , C
  = A << 2 }
n++

declare enum D257 { A = 1 , B , C =
  A << 2 }
n++

declare enum D258 { A = 1 , B , C = A
  << 2 }
n++

declare enum D259 { A = 1 , B , C = A <<
  2 }
n++

declare enum D260 { A = 1 , B , C = A << 2
  }
n++

declare abstract class
  D261 { abstract m ( ) : void }
n++

declare abstract class D262
  { abstract m ( ) : void }
n++

declare abstract class D263 {
  abstract m ( ) : void }
n++

declare abstract class D264 { abstract m
  ( ) : void }
n++

declare abstract class D265 { abstract m (
  ) : void }
n++

declare abstract class D266 { abstract m ( )
  : void }
n++

declare abstract class D267 { abstract m ( ) :
  void }
n++

declare abstract class D268 { abstract m ( ) : void
  }
n++

const
  D269 = < U , > ( a : U ) => a
n++

const D270
  = < U , > ( a : U ) => a
n++

const D271 =
  < U , > ( a : U ) => a
n++

const D272 = <
  U , > ( a : U ) => a
n++

const D273 = < U
  , > ( a : U ) => a
n++

const D274 = < U ,
  > ( a : U ) => a
n++

const D275 = < U , >
  ( a : U ) => a
n++

const D276 = < U , > (
  a : U ) => a
n++

const D277 = < U , > ( a
  : U ) => a
n++

const D278 = < U , > ( a :
  U ) => a
n++

const D279 = < U , > ( a : U
  ) => a
n++

const D280 = < U , > ( a : U ) =>
  a
n++

class
  D281 < U > { }
n++

class D282
  < U > { }
n++

class D283 <
  U > { }
n++

class D284 < U
  > { }
n++

class D285 < U >
  { }
n++

class D286 < U > {
  }
n++

class
  D287 { m < U > ( ) { } }
n++

class D288
  { m < U > ( ) { } }
n++

class D289 {
  m < U > ( ) { } }
n++

class D290 { m
  < U > ( ) { } }
n++

class D291 { m <
  U > ( ) { } }
n++

class D292 { m < U
  > ( ) { } }
n++

class D293 { m < U >
  ( ) { } }
n++

class D294 { m < U > (
  ) { } }
n++

class D295 { m < U > ( )
  { } }
n++

class D296 { m < U > ( ) {
  } }
n++

class D297 { m < U > ( ) { }
  }
n++

const
  D298 = async < U , > ( ) => 1
n++

const D299
  = async < U , > ( ) => 1
n++

const D300 =
  async < U , > ( ) => 1
n++

const D301 = async <
  U , > ( ) => 1
n++

const D302 = async < U
  , > ( ) => 1
n++

const D303 = async < U ,
  > ( ) => 1
n++

const D304 = async < U , >
  ( ) => 1
n++

const D305 = async < U , > (
  ) => 1
n++

const D306 = async < U , > ( ) =>
  1
n++

class
  D307 extends Foo < number > { }
n++

class D308
  extends Foo < number > { }
n++

class D309 extends
  Foo < number > { }
n++

class D310 extends Foo
  < number > { }
n++

class D311 extends Foo <
  number > { }
n++

class D312 extends Foo < number
  > { }
n++

class D313 extends Foo < number >
  { }
n++

class D314 extends Foo < number > {
  }
n++

class
  D315 extends Foo < { a : 1 } > { }
n++

class D316
  extends Foo < { a : 1 } > { }
n++

class D317 extends
  Foo < { a : 1 } > { }
n++

class D318 extends Foo
  < { a : 1 } > { }
n++

class D319 extends Foo <
  { a : 1 } > { }
n++

class D320 extends Foo < {
  a : 1 } > { }
n++

class D321 extends Foo < { a
  : 1 } > { }
n++

class D322 extends Foo < { a :
  1 } > { }
n++

class D323 extends Foo < { a : 1
  } > { }
n++

class D324 extends Foo < { a : 1 }
  > { }
n++

class D325 extends Foo < { a : 1 } >
  { }
n++

class D326 extends Foo < { a : 1 } > {
  }
n++

const
  D327 = class extends Foo < number > { }
n++

const D328
  = class extends Foo < number > { }
n++

const D329 =
  class extends Foo < number > { }
n++

const D330 = class
  extends Foo < number > { }
n++

const D331 = class extends
  Foo < number > { }
n++

const D332 = class extends Foo
  < number > { }
n++

const D333 = class extends Foo <
  number > { }
n++

const D334 = class extends Foo < number
  > { }
n++

const D335 = class extends Foo < number >
  { }
n++

const D336 = class extends Foo < number > {
  }
n++

class
  D337 extends Foo < number , string > implements Bar < 1 > { }
n++

class D338
  extends Foo < number , string > implements Bar < 1 > { }
n++

class D339 extends
  Foo < number , string > implements Bar < 1 > { }
n++

class D340 extends Foo
  < number , string > implements Bar < 1 > { }
n++

class D341 extends Foo <
  number , string > implements Bar < 1 > { }
n++

class D342 extends Foo < number
  , string > implements Bar < 1 > { }
n++

class D343 extends Foo < number ,
  string > implements Bar < 1 > { }
n++

class D344 extends Foo < number , string
  > implements Bar < 1 > { }
n++

class D345 extends Foo < number , string >
  implements Bar < 1 > { }
n++

class D346 extends Foo < number , string > implements
  Bar < 1 > { }
n++

class D347 extends Foo < number , string > implements Bar
  < 1 > { }
n++

class D348 extends Foo < number , string > implements Bar <
  1 > { }
n++

class D349 extends Foo < number , string > implements Bar < 1
  > { }
n++

class D350 extends Foo < number , string > implements Bar < 1 >
  { }
n++

class D351 extends Foo < number , string > implements Bar < 1 > {
  }
n++

describe("a skipped declaration broken across lines", () => {
  test("the statement after each one runs", () => {
    expect(n).toBe(351)
  })
})
