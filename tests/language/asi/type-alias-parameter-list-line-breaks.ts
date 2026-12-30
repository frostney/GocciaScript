/*---
description: Under ASI a type alias reads its type parameter list across line breaks, from a < after its name on the same line or the next one, and the statement after the alias is still its own
features: [compat-asi, types-as-comments]
---*/

// `export` and `declare` are only valid at module scope, so those forms are
// declared here rather than inside their tests. Each is one of the four forms
// of a break: before a default's =, before a default's = after a constraint,
// before a >= that closes the list, and before the < that opens it.
export type ExportedDefault<A
= number> = A;
export type ExportedConstrainedDefault<A extends string
= "x"> = A;
export type ExportedClosingGreaterEqual<A = Array<number>
>= A;
export type ExportedListOnNextLine
<A> = A;

const afterExported = 1

declare type DeclaredDefault<A
= number> = A;
declare type DeclaredConstrainedDefault<A extends string
= "x"> = A;
declare type DeclaredClosingGreaterEqual<A = Array<number>
>= A;
declare type DeclaredListOnNextLine
<A> = A;

const afterDeclared = 2

export declare type ExportedDeclaredDefault<A
= number> = A;
export declare type ExportedDeclaredConstrainedDefault<A extends string
= "x"> = A;
export declare type ExportedDeclaredClosingGreaterEqual<A = Array<number>
>= A;
export declare type ExportedDeclaredListOnNextLine
<A> = A;

const afterExportedDeclared = 3

// A namespace's body is read statement by statement, as a function's is.
namespace Shapes {
  export type Box<A
  = number> = A
  export type Rows
  <A> = A[]
  export const ran = 4
}

describe("a type alias whose type parameter list goes on across a line break under ASI", () => {
  test("a default's = on the next line", () => {
    let ran = 0
    type T<A
    = number> = A;
    ran = 1

    expect(ran).toBe(1)
  })

  test("a default's = on the next line after a constraint", () => {
    let ran = 0
    type T<A extends string
    = "x"> = A;
    ran = 1

    expect(ran).toBe(1)
  })

  test("a >= that closes the list on the next line", () => {
    let ran = 0
    type T<A = Array<number>
    >= A;
    ran = 1

    expect(ran).toBe(1)
  })

  test("the list's < on the line after the name", () => {
    let ran = 0
    type T
    <A> = A;
    ran = 1

    expect(ran).toBe(1)
  })

  test("each form without a ; after its type", () => {
    let ran = 0
    type W<A
    = number> = A
    type X<A extends string
    = "x"> = A
    type Y<A = Array<number>
    >= A
    type Z
    <A> = A
    ran = 1

    expect(ran).toBe(1)
  })

  test("the exported forms", () => {
    expect(afterExported).toBe(1)
  })

  test("the declared forms", () => {
    expect(afterDeclared).toBe(2)
  })

  test("the exported declared forms", () => {
    expect(afterExportedDeclared).toBe(3)
  })

  test("the forms in a namespace's body", () => {
    expect(Shapes.ran).toBe(4)
  })

  test("the forms in a block", () => {
    let ran = 0
    {
      type T<A
      = number> = A
      type U
      <A> = A
      ran = 1
    }

    expect(ran).toBe(1)
  })
})

describe("a break anywhere in a type alias's head under ASI", () => {
  test("after the <", () => {
    let ran = 0
    type T<
      A = number
    > = A
    ran = 1

    expect(ran).toBe(1)
  })

  test("before extends and after it", () => {
    let ran = 0
    type T<A
      extends
      string> = A
    ran = 1

    expect(ran).toBe(1)
  })

  test("after a default's =", () => {
    let ran = 0
    type T<A =
      number> = A
    ran = 1

    expect(ran).toBe(1)
  })

  test("before and after a ,", () => {
    let ran = 0
    type T<A
      , B
      ,
      C> = [A, B, C]
    ran = 1

    expect(ran).toBe(1)
  })

  test("before the > that closes the list, and after it", () => {
    let ran = 0
    type T<A
    >
    = A
    ran = 1

    expect(ran).toBe(1)
  })

  test("before the alias's = and after it", () => {
    let ran = 0
    type T<A>
    =
    A
    ran = 1

    expect(ran).toBe(1)
  })

  test("before a const, an in and an out modifier", () => {
    let ran = 0
    type C<
      const A> = A
    type I<
      in A> = (a: A) => void
    type O<
      out A> = () => A
    type V<
      in out A> = (a: A) => A
    ran = 1

    expect(ran).toBe(1)
  })

  test("around an object type as a default", () => {
    let ran = 0
    type T<A
    = {
      a: 1
      b: 2
    }> = A
    ran = 1

    expect(ran).toBe(1)
  })

  test("around a function type as a default", () => {
    let ran = 0
    type T<A
    = (x: number)
    => string> = A
    ran = 1

    expect(ran).toBe(1)
  })

  test("around a conditional type as a default", () => {
    let ran = 0
    type T<A
    = B extends C
    ? D
    : E> = A
    ran = 1

    expect(ran).toBe(1)
  })

  test("before a template literal type as a default", () => {
    let ran = 0
    type T<A
    = `x${number}`> = A
    ran = 1

    expect(ran).toBe(1)
  })

  test("before a >> that closes two lists", () => {
    let ran = 0
    type T<A = Array<number
    >> = A
    ran = 1

    expect(ran).toBe(1)
  })

  test("before a >>= that closes two lists, the list's own among them", () => {
    let ran = 0
    type T<A extends Array<number
    >>= A
    ran = 1

    expect(ran).toBe(1)
  })

  test("before a >>>= that closes three lists", () => {
    let ran = 0
    type T<A extends Array<Array<number
    >>>= A
    ran = 1

    expect(ran).toBe(1)
  })

  test("a generic function type as the first type argument of a default", () => {
    let ran = 0
    type T<A
    = Array<<U>() => U>> = A
    ran = 1

    expect(ran).toBe(1)
  })

  test("a comment at the break", () => {
    let ran = 0
    type T<A /* the parameter
    */ = number> = A
    type U // the list follows
    <A> = A
    ran = 1

    expect(ran).toBe(1)
  })

  test("several empty lines at the break", () => {
    let ran = 0
    type T<A


    = number> = A
    type U


    <A> = A
    ran = 1

    expect(ran).toBe(1)
  })
})

// `type` alone on its line before `T = 7` is in type-before-line-break.ts.
describe("what stays a statement of its own under ASI", () => {
  test("a line after an alias whose list broke across lines", () => {
    let count = 0
    type T<A
    = number> = A
    count += 1
    type U
    <A> = A
    count += 1

    expect(count).toBe(2)
  })

  test("a parenthesized line after the alias", () => {
    let ran = 0
    type T<A
    = number> = A
    ;(() => { ran = 1 })()

    expect(ran).toBe(1)
  })

  test("type assigned", () => {
    let type = 0
    type = 5

    expect(type).toBe(5)
  })

  test("type called at the start of a statement", () => {
    let seen = 0
    const type = (x: number) => { seen = x }
    type(1)

    expect(seen).toBe(1)
  })

  // TypeScript reads `type < A > (1)` as a call of `type` with the type
  // argument `A`, as it reads `f<A>(1)`.
  test("type called with type arguments at the start of a statement", () => {
    let seen = 0
    const type = (x: number) => { seen = x }
    type A = number
    type < A > (1)

    expect(seen).toBe(1)
  })
})
