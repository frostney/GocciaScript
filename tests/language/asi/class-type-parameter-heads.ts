/*---
description: Under ASI a generic class's or method's head goes on across a line break after its type parameters or type arguments
features: [compat-asi, types-as-comments]
---*/

// The token after the `>` that closes a class's or a method's type
// parameters, or the type arguments of its `extends` and `implements`
// clauses, is read by the head as no expression's start. A line break there
// ends nothing: the body, the clause or the parameter list on the next line
// still belongs to the head (scripts/test-cli-parser.ts refuses a `/` there).
describe("a line break after the type parameters of a class or a method", () => {
  test("a generic class's body on the next line", () => {
    class Box<T>
    {
      value = 1
    }
    expect(new Box<number>().value).toBe(1)
  });

  test("an extends clause on the line after a class's type parameters", () => {
    class Base<T> {
      value = 2
    }
    class Box<T>
    extends Base<T> {}
    expect(new Box<number>().value).toBe(2)
  });

  test("a body on the line after the extends and implements type arguments", () => {
    interface Named<T> { name: T }
    class Base<T> {
      value = 3
    }
    class Box<T> extends Base<T>
    {
      name = "box"
    }
    class Labelled<T> implements Named<string>
    {
      name = "labelled"
    }
    expect(new Box<number>().value + new Labelled<number>().name.length).toBe(11)
  });

  test("a generic method's parameter list on the next line", () => {
    class Box {
      echo<T>
      (value: T): T {
        return value
      }
    }
    expect(new Box().echo(4)).toBe(4)
  });

  test("a regular expression on the line after a type alias runs under ASI", () => {
    let hits = 0
    type Plain = number
    /x/.test("x") && (hits += 1)
    type Generic<T> = T
    /x/.test("x") && (hits += 1)
    type Compact<T>= T
    /x/.test("x") && (hits += 1)
    expect(hits).toBe(3)
  });

  test("nested type parameter lists ending in >> or >>> continue across line breaks under ASI", () => {
    interface Wrap<T> { value: T }
    interface Boxed<T extends Wrap<string>>
    {
      value: T
    }
    class Base<T> {
      value = 7
    }
    class Derived<T extends Wrap<Wrap<number>>>
    extends Base<Wrap<T>>
    {
      echo<U extends Wrap<string>>
      (v: U): U {
        return v
      }
    }
    const d = new Derived()
    expect(d.value).toBe(7)
    expect(d.echo({ value: "hi" }).value).toBe("hi")
  });
});
