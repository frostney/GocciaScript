/*---
description: >
  Function.prototype.toString.
  This file holds U+FFFF and U+FFFE as raw UTF-8 bytes, not as escapes.
features: [Function]
---*/

describe("Function.prototype.toString", () => {
  test("native function returns NativeFunction string", () => {
    const result = console.log.toString();
    expect(result).toBe("function log() { [native code] }");
  });

  test("arrow function returns source text", () => {
    const add = (a, b) => a + b;
    expect(add.toString()).toBe("(a, b) => a + b");
  });

  test("arrow function with block body returns source text", () => {
    const fn = (x) => { return x * 2; };
    expect(fn.toString()).toBe("(x) => { return x * 2; }");
  });

  test("single-parameter arrow function returns source text", () => {
    const inc = x => x + 1;
    expect(inc.toString()).toBe("x => x + 1");
  });

  test("multiline arrow function preserves newlines", () => {
    const fn = (a, b) => {
      const sum = a + b;
      return sum;
    };
    const str = fn.toString();
    expect(str.includes("\n")).toBe(true);
    expect(str.startsWith("(a, b) => {")).toBe(true);
    expect(str.endsWith("}")).toBe(true);
  });

  test("bound function returns NativeFunction string", () => {
    const fn = (a, b) => a + b;
    const bound = fn.bind(null, 1);
    const re = /^function\s.*\{\s*\[native code\]\s*\}$/;
    expect(re.test(bound.toString())).toBe(true);
  });

  test("throws TypeError on non-function this", () => {
    const toString = console.log.toString;
    expect(() => toString.call({})).toThrow(TypeError);
    expect(() => toString.call(42)).toThrow(TypeError);
    expect(() => toString.call("str")).toThrow(TypeError);
  });

  test("arrow function property returns source text", () => {
    const obj = {
      greet: (name) => "hello " + name
    };
    expect(obj.greet.toString()).toBe('(name) => "hello " + name');
  });

  test("object shorthand method returns source text", () => {
    const obj = { add(a, b) { return a + b; } };
    const str = obj.add.toString();
    expect(str.startsWith("add(a, b)")).toBe(true);
    expect(str.includes("return a + b")).toBe(true);
  });

  test("class method returns source text", () => {
    class Calculator {
      multiply(a, b) { return a * b; }
    }
    const calc = new Calculator();
    const str = calc.multiply.toString();
    expect(str.startsWith("multiply(a, b)")).toBe(true);
    expect(str.includes("return a * b")).toBe(true);
  });

  test("class static method returns source text", () => {
    class MathUtils {
      static double(x) { return x * 2; }
    }
    const str = MathUtils.double.toString();
    expect(str.includes("double(x)")).toBe(true);
    expect(str.includes("return x * 2")).toBe(true);
  });

  test("class static method source text excludes static modifier", () => {
    class MathUtils {
      static /* before */ triple /* name */ (x) { return x * 3; }
    }
    expect(MathUtils.triple.toString()).toBe("triple /* name */ (x) { return x * 3; }");
  });

  test("object getter returns source text", () => {
    const obj = { get name() { return "hello"; } };
    const desc = Object.getOwnPropertyDescriptor(obj, "name");
    const str = desc.get.toString();
    expect(str.includes("get")).toBe(true);
    expect(str.includes("name()")).toBe(true);
    expect(str.includes("return")).toBe(true);
  });

  test("object setter returns source text", () => {
    const obj = { set value(v) { this._v = v; } };
    const desc = Object.getOwnPropertyDescriptor(obj, "value");
    const str = desc.set.toString();
    expect(str.includes("set")).toBe(true);
    expect(str.includes("value(v)")).toBe(true);
    expect(str.includes("this._v = v")).toBe(true);
  });

  test("class getter returns source text", () => {
    class Foo {
      get bar() { return 42; }
    }
    const desc = Object.getOwnPropertyDescriptor(Foo.prototype, "bar");
    const str = desc.get.toString();
    expect(str.includes("get")).toBe(true);
    expect(str.includes("bar()")).toBe(true);
    expect(str.includes("return 42")).toBe(true);
  });

  test("class setter returns source text", () => {
    class Foo {
      set bar(v) { this._bar = v; }
    }
    const desc = Object.getOwnPropertyDescriptor(Foo.prototype, "bar");
    const str = desc.set.toString();
    expect(str.includes("set")).toBe(true);
    expect(str.includes("bar(v)")).toBe(true);
    expect(str.includes("this._bar = v")).toBe(true);
  });

  test("async arrow function includes async prefix", () => {
    const fn = async (x) => x + 1;
    const str = fn.toString();
    expect(str.includes("async")).toBe(true);
    expect(str.includes("=>")).toBe(true);
    expect(str.includes("x + 1")).toBe(true);
  });

  test("async object method includes async prefix", () => {
    const obj = { async fetch(url) { return url; } };
    const str = obj.fetch.toString();
    expect(str.includes("async")).toBe(true);
    expect(str.includes("fetch(url)")).toBe(true);
    expect(str.includes("return url")).toBe(true);
  });

  test("callable Proxy over a function prints anonymous NativeFunction without traps", () => {
    let trapCalls = 0;
    const p = new Proxy(({ f() {} }).f, {
      get(t, k, r) { trapCalls++; return Reflect.get(t, k, r); },
    });
    expect(Function.prototype.toString.call(p)).toBe("function () { [native code] }");
    expect(trapCalls).toBe(0);
  });

  test("callable Proxy over a class prints anonymous NativeFunction", () => {
    const p = new Proxy(class C {}, {});
    expect(String(p)).toBe("function () { [native code] }");
    expect(Function.prototype.toString.call(p)).toBe("function () { [native code] }");
  });

  test("revoked callable Proxy prints anonymous NativeFunction via call", () => {
    const { proxy, revoke } = Proxy.revocable(() => {}, {});
    revoke();
    expect(Function.prototype.toString.call(proxy)).toBe("function () { [native code] }");
  });

  test("arrow function preserves raw U+FFFF and U+FFFE in source text", () => {
    const fn = () => "￿￾";
    const str = fn.toString();
    expect(str).toBe(`() => "${String.fromCharCode(0xffff, 0xfffe)}"`);
  });

  test("async arrow function preserves raw U+FFFF and U+FFFE in source text", () => {
    const fn = async () => "￿￾";
    const str = fn.toString();
    expect(str).toBe(`async () => "${String.fromCharCode(0xffff, 0xfffe)}"`);
  });

  test("object method preserves raw U+FFFF and U+FFFE in source text", () => {
    const obj = { m() { return "￿￾"; } };
    const str = obj.m.toString();
    expect(str).toBe(`m() { return "${String.fromCharCode(0xffff, 0xfffe)}"; }`);
  });

  test("object getter preserves raw U+FFFF and U+FFFE in source text", () => {
    const obj = { get g() { return "￿￾"; } };
    const desc = Object.getOwnPropertyDescriptor(obj, "g");
    expect(desc.get.toString()).toBe(`get g() { return "${String.fromCharCode(0xffff, 0xfffe)}"; }`);
  });

  test("object setter preserves raw U+FFFF and U+FFFE in source text", () => {
    const obj = { set s(v) { this.x = "￿￾" + v; } };
    const desc = Object.getOwnPropertyDescriptor(obj, "s");
    expect(desc.set.toString()).toBe(`set s(v) { this.x = "${String.fromCharCode(0xffff, 0xfffe)}" + v; }`);
  });

  test("class declaration preserves raw U+FFFF and U+FFFE in source text", () => {
    class C { constructor() { this.x = "￿￾"; } }
    expect(C.toString()).toBe(`class C { constructor() { this.x = "${String.fromCharCode(0xffff, 0xfffe)}"; } }`);
  });

  test("class method preserves raw U+FFFF and U+FFFE in source text", () => {
    class C { m() { return "￿￾"; } }
    expect(C.prototype.m.toString()).toBe(`m() { return "${String.fromCharCode(0xffff, 0xfffe)}"; }`);
  });

  test("class getter preserves raw U+FFFF and U+FFFE in source text", () => {
    class C { get g() { return "￿￾"; } }
    const desc = Object.getOwnPropertyDescriptor(C.prototype, "g");
    expect(desc.get.toString()).toBe(`get g() { return "${String.fromCharCode(0xffff, 0xfffe)}"; }`);
  });

  test("class setter preserves raw U+FFFF and U+FFFE in source text", () => {
    class C { set s(v) { this.x = "￿￾" + v; } }
    const desc = Object.getOwnPropertyDescriptor(C.prototype, "s");
    expect(desc.set.toString()).toBe(`set s(v) { this.x = "${String.fromCharCode(0xffff, 0xfffe)}" + v; }`);
  });

  test("arrow function preserves accented and astral characters in source text", () => {
    const fn = () => "é😀";
    expect(fn.toString()).toBe(`() => "é😀"`);
  });

  // ES2026 §20.2.3.5: the source text of a method starts at its name. A name
  // written as a string with a line continuation ends on a later line than it
  // starts on, and the text still starts at the opening quote.
  test("object method named by a string with a line continuation returns its whole source text", () => {
    const obj = { "a\
b"() { return 1; } };
    expect(obj.ab.toString()).toBe('"a\\\nb"() { return 1; }');
  });

  test("object getter named by a string with a line continuation returns its whole source text", () => {
    const obj = { get "a\
b"() { return 1; } };
    const desc = Object.getOwnPropertyDescriptor(obj, "ab");
    expect(desc.get.toString()).toBe('get "a\\\nb"() { return 1; }');
  });

  test("object setter named by a string with a line continuation returns its whole source text", () => {
    const obj = { set "a\
b"(v) { this.x = v; } };
    const desc = Object.getOwnPropertyDescriptor(obj, "ab");
    expect(desc.set.toString()).toBe('set "a\\\nb"(v) { this.x = v; }');
  });

  test("object generator method named by a string with a line continuation returns its whole source text", () => {
    const obj = { *"a\
b"() { yield 1; } };
    expect(obj.ab.toString()).toBe('*"a\\\nb"() { yield 1; }');
  });

  test("async object method named by a string with a line continuation returns its whole source text", () => {
    const obj = { async "a\
b"() { return 1; } };
    expect(obj.ab.toString()).toBe('async "a\\\nb"() { return 1; }');
  });

  test("object method named by a string holding U+2028 returns its whole source text", () => {
    const obj = { "a b"() { return 1; } };
    const name = "a" + String.fromCharCode(0x2028) + "b";
    expect(obj[name].toString()).toBe(`"${name}"() { return 1; }`);
  });

  test("object method named by a string with a hexadecimal escape returns its source text as written", () => {
    const obj = { "a\x41"() { return 1; } };
    expect(obj.aA.toString()).toBe('"a\\x41"() { return 1; }');
  });

  test("class method named by a string with a line continuation returns its whole source text", () => {
    class C { "a\
b"() { return 1; } }
    expect(C.prototype.ab.toString()).toBe('"a\\\nb"() { return 1; }');
  });

  test("class method named by a string with a hexadecimal escape returns its source text as written", () => {
    class C { "a\x41"() { return 1; } }
    expect(C.prototype.aA.toString()).toBe('"a\\x41"() { return 1; }');
  });

  test("class static method named by a string with a line continuation returns its source text from the name", () => {
    class C { static "a\
b"() { return 1; } }
    expect(C.ab.toString()).toBe('"a\\\nb"() { return 1; }');
  });

  test("class method named by a string with a line continuation keeps a multi-line template in its body", () => {
    class C { "a\
b"() { return `x
y`; } }
    expect(C.prototype.ab.toString()).toBe('"a\\\nb"() { return `x\ny`; }');
  });

  test("class getter named by a string with a line continuation returns its whole source text", () => {
    class C { get "a\
b"() { return 1; } }
    const desc = Object.getOwnPropertyDescriptor(C.prototype, "ab");
    expect(desc.get.toString()).toBe('get "a\\\nb"() { return 1; }');
  });

  test("class generator method named by a string with a line continuation returns its whole source text", () => {
    class C { *"a\
b"() { yield 1; } }
    expect(C.prototype.ab.toString()).toBe('*"a\\\nb"() { yield 1; }');
  });

  test("async class method named by a string with a line continuation returns its whole source text", () => {
    class C { async "a\
b"() { return 1; } }
    expect(C.prototype.ab.toString()).toBe('async "a\\\nb"() { return 1; }');
  });

  test("arrow function in a class field named by a string with a line continuation returns its source text", () => {
    class C { "a\
b" = () => 1; }
    expect(new C().ab.toString()).toBe("() => 1");
  });

  test("class with a method named by a string with a line continuation returns the whole class", () => {
    class C { "a\
b"() { return 1; } }
    expect(C.toString()).toBe('class C { "a\\\nb"() { return 1; } }');
  });

  test("method with a computed name spanning lines returns its source text from the bracket", () => {
    class C { ["a" +
"b"]() { return 1; } }
    expect(C.prototype.ab.toString()).toBe('["a" +\n"b"]() { return 1; }');
  });
});
