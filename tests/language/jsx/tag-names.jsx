/*---
description: A tag name may hold a dash and is then created as a string, whatever its case; a namespaced name is a string; a member name, `this` and a name that is not a lowercase ASCII word are passed as the value they spell, as TypeScript and Babel create them
features: [jsx]
---*/

const createElement = (tag) => tag;

describe("tag names", () => {
  test("a name with a dash is a string, whatever its case", () => {
    expect([<my-element />, <a-b></a-b>, <A-B />, <a- />, <a--b />, <this-x />]).toEqual([
      "my-element",
      "a-b",
      "A-B",
      "a-",
      "a--b",
      "this-x",
    ]);
  });

  test("a member name is the value it spells, whatever its case", () => {
    const x = { y: "component", class: "keyword member", z: { w: "deep" } };
    expect([<x.y />, <x.z.w />, <x.class />, <x.y></x.y>]).toEqual([
      "component",
      "deep",
      "keyword member",
      "component",
    ]);
  });

  test("this and this.x are values", () => {
    const holder = {
      tag: "from this",
      own() {
        return [<this.tag />, typeof <this />];
      },
    };
    expect(holder.own()).toEqual(["from this", "object"]);
  });

  test("a namespaced name is a string", () => {
    expect([<svg:rect />, <a:b></a:b>, <A:B />]).toEqual(["svg:rect", "a:b", "A:B"]);
  });

  test("$, _ and a non-ASCII first letter make a value", () => {
    const $x = "dollar";
    const _x = "underscore";
    const éx = "accented";
    expect([<$x />, <_x />, <éx />]).toEqual(["dollar", "underscore", "accented"]);
  });

  test("whitespace and comments around a dot or a colon", () => {
    const a = { b: "member" };
    // prettier-ignore
    const els = [<a . b></ a /* c */ . b >, <a :b />, <a></ a >];
    expect(els).toEqual(["member", "a:b", "a"]);
  });

  test("a name with a dash on the line after an expression compares", () => {
    const a = 0;
    const b = 2;
    const c = 1;
    // prettier-ignore
    const r = a
    <b-c;
    expect(r).toBe(true);
  });

  test("a plain lowercase name stays a string", () => {
    expect([<div />, <span></span>]).toEqual(["div", "span"]);
  });
});
