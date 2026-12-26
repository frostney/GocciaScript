/*---
description: >
  A private name may be spelled like a keyword wherever it is declared or read
features: [classes, private-fields, private-methods, optional-chaining]
---*/

// ES2026 §12.7: PrivateIdentifier :: # IdentifierName, and an IdentifierName
// may be a ReservedWord.

describe("private names spelled like keywords", () => {
  test("every keyword names a field", () => {
    class Words {
      #as = "as"; #break = "break"; #case = "case"; #catch = "catch";
      #class = "class"; #const = "const"; #continue = "continue";
      #default = "default"; #delete = "delete"; #do = "do"; #else = "else";
      #enum = "enum"; #export = "export"; #extends = "extends";
      #false = "false"; #finally = "finally"; #for = "for"; #from = "from";
      #function = "function"; #if = "if"; #import = "import"; #in = "in";
      #instanceof = "instanceof"; #let = "let"; #new = "new"; #null = "null";
      #return = "return"; #static = "static"; #super = "super";
      #switch = "switch"; #this = "this"; #throw = "throw"; #true = "true";
      #try = "try"; #typeof = "typeof"; #var = "var"; #void = "void";
      #while = "while"; #with = "with";
      all() {
        return [
          this.#as, this.#break, this.#case, this.#catch, this.#class,
          this.#const, this.#continue, this.#default, this.#delete, this.#do,
          this.#else, this.#enum, this.#export, this.#extends, this.#false,
          this.#finally, this.#for, this.#from, this.#function, this.#if,
          this.#import, this.#in, this.#instanceof, this.#let, this.#new,
          this.#null, this.#return, this.#static, this.#super, this.#switch,
          this.#this, this.#throw, this.#true, this.#try, this.#typeof,
          this.#var, this.#void, this.#while, this.#with,
        ].join(" ");
      }
    }
    expect(new Words().all()).toBe(
      "as break case catch class const continue default delete do else enum " +
      "export extends false finally for from function if import in instanceof " +
      "let new null return static super switch this throw true try typeof var " +
      "void while with"
    );
  });

  test("a private method", () => {
    class C { #in() { return 1; } call() { return this.#in(); } }
    expect(new C().call()).toBe(1);
  });

  test("a private getter and setter", () => {
    class C {
      #value = 0;
      get #class() { return this.#value; }
      set #class(value) { this.#value = value; }
      count() { this.#class = 2; this.#class += 1; return this.#class; }
    }
    expect(new C().count()).toBe(3);
  });

  test("a private generator", () => {
    class C { *#return() { yield 1; } all() { return [...this.#return()]; } }
    expect(new C().all()).toEqual([1]);
  });

  test("a private async method", () => {
    class C { async #void() { return 1; } call() { return this.#void(); } }
    return new C().call().then((value) => expect(value).toBe(1));
  });

  test("a static private field", () => {
    class C { static #delete = 1; static read() { return C.#delete; } }
    expect(C.read()).toBe(1);
  });

  test("a static private method", () => {
    class C { static #new() { return 1; } static call() { return C.#new(); } }
    expect(C.call()).toBe(1);
  });

  test("a static private getter", () => {
    class C { static get #typeof() { return 1; } static read() { return C.#typeof; } }
    expect(C.read()).toBe(1);
  });

  test("a field named #get is not a getter", () => {
    class C { #get = 1; read() { return this.#get; } }
    expect(new C().read()).toBe(1);
  });

  test("a method named #get, a field named #set and a static method named #set", () => {
    class C {
      #get() { return 1; }
      #set = 2;
      read() { return [this.#get(), this.#set]; }
    }
    class D {
      static #set(v) { return v * 2; }
      static run(v) { return D.#set(v); }
    }
    expect(new C().read()).toEqual([1, 2]);
    expect(D.run(3)).toBe(6);
  });

  test("a method named #set is not a setter", () => {
    class C { #set() { return 1; } call() { return this.#set(); } }
    expect(new C().call()).toBe(1);
  });

  test("a static private getter named #static", () => {
    class C { static get #static() { return 1; } static read() { return C.#static; } }
    expect(C.read()).toBe(1);
  });

  test("an optional chain", () => {
    class C { #in = 1; static read(value) { return value?.#in; } }
    expect(C.read(new C())).toBe(1);
    expect(C.read(undefined)).toBe(undefined);
  });

  test("a call in an optional chain", () => {
    class C { #if = () => 1; static call(value) { return value?.#if(); } }
    expect(C.call(new C())).toBe(1);
  });

  test("a brand check", () => {
    class C { #in; static has(value) { return #in in value; } }
    expect(C.has(new C())).toBe(true);
    expect(C.has({})).toBe(false);
  });

  test("a / after the name divides", () => {
    class C { #in = 12; read() { return this.#in / 2 / 3; } }
    expect(new C().read()).toBe(2);
  });

  test("a / after the name divides in an arrow function's parameters", () => {
    class C {
      #return = 12;
      #typeof = 12;
      read() { return ((a = this.#return / 2, b = this.#typeof / 3) => a + b)(); }
    }
    expect(new C().read()).toBe(10);
  });

  test("a / after the name divides in an object pattern's default", () => {
    class C { #return = 12; read() { const { a = this.#return / 2 / 1 } = {}; return a; } }
    expect(new C().read()).toBe(6);
  });

  test("a / after the name divides in an array pattern's default", () => {
    class C { #in = 12; read() { const [b = this.#in / 3 / 1] = []; return b; } }
    expect(new C().read()).toBe(4);
  });

  test("a / after the name divides in a template's substitution", () => {
    class C {
      #return = 12;
      #typeof = 12;
      read() { return `${this.#return / 2}${this.#typeof / 3 / 1}`; }
    }
    expect(new C().read()).toBe("64");
  });

  test("an escaped spelling is the same name", () => {
    class Escaped {
      #var = 1;
      read() { return this.#\u0076ar + this.#\u{76}ar; }
    }
    expect(new Escaped().read()).toBe(2);
  });

  // The no-break space and the byte order mark are WhiteSpace (ES2026 §12.2).
  test("a no-break space right after the name ends it", () => {
    class C { #in = 1; has(value) { return #in in value; } }
    expect(new C().has(new C())).toBe(true);
  });

  test("a byte order mark right after the name ends it", () => {
    class C { #in = 1; read() { return this.#in﻿+ 1; } }
    expect(new C().read()).toBe(2);
  });

  test("a decorator", () => {
    const names = [];
    class C {
      static #in = (value, context) => { names.push(context.name); };
      static { class Decorated { @C.#in method() {} } }
    }
    expect(names).toEqual(["method"]);
  });

  test("an array destructuring target", () => {
    class C { #delete; read() { [this.#delete] = [1]; return this.#delete; } }
    expect(new C().read()).toBe(1);
  });

  test("an object destructuring target", () => {
    class C { #new; read() { ({ value: this.#new } = { value: 1 }); return this.#new; } }
    expect(new C().read()).toBe(1);
  });
});
