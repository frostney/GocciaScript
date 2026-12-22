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

  test("methods, accessors, generators and static elements", () => {
    class Members {
      static #delete = 3;
      static #new() { return 5; }
      static get #typeof() { return 7; }
      #value = 0;
      #in() { return 11; }
      get #class() { return this.#value; }
      set #class(value) { this.#value = value; }
      async #void() { return 13; }
      *#return() { yield 17; }
      static sum() {
        return Members.#delete + Members.#new() + Members.#typeof;
      }
      use() {
        this.#class = 2;
        this.#class += 1;
        return [this.#in(), this.#class, [...this.#return()][0]];
      }
      later() { return this.#void(); }
    }
    expect(Members.sum()).toBe(15);
    expect(new Members().use()).toEqual([11, 3, 17]);
    return new Members().later().then((value) => expect(value).toBe(13));
  });

  test("optional chains, brand checks and calls", () => {
    class Holder {
      #in = 1;
      #if = () => "called";
      static read(holder) { return holder?.#in; }
      static has(value) { return #in in value; }
      static call(holder) { return holder?.#if(); }
      static both(value) { return #if in value && !(#in in {}); }
    }
    expect(Holder.read(new Holder())).toBe(1);
    expect(Holder.read(undefined)).toBe(undefined);
    expect(Holder.has(new Holder())).toBe(true);
    expect(Holder.has({})).toBe(false);
    expect(Holder.call(new Holder())).toBe("called");
    expect(Holder.both(new Holder())).toBe(true);
  });

  test("a / after the name divides, in the scans that look ahead too", () => {
    class Quotient {
      #return = 12;
      #in = 12;
      #typeof = 12;
      statement() { return this.#in / 2 / 3; }
      arrow() { return ((a = this.#return / 2, b = this.#typeof / 3) => a + b)(); }
      destructured() {
        const { a = this.#return / 2 / 1 } = {};
        const [b = this.#in / 3 / 1] = [];
        return a + b;
      }
      template() { return `${this.#return / 2}${this.#typeof / 3 / 1}`; }
    }
    const quotient = new Quotient();
    expect(quotient.statement()).toBe(2);
    expect(quotient.arrow()).toBe(10);
    expect(quotient.destructured()).toBe(10);
    expect(quotient.template()).toBe("64");
  });

  test("an escaped spelling is the same name", () => {
    class Escaped {
      #var = 1;
      read() { return this.#\u0076ar + this.#\u{76}ar; }
    }
    expect(new Escaped().read()).toBe(2);
  });

  test("a character that is not ASCII right after the name ends it", () => {
    // The no-break space and the byte order mark are WhiteSpace (ES2026 §12.2).
    class Spaced {
      #in = 1;
      #return = 2;
      has(value) { return #in in value; }
      sum() { return this.#in﻿+ this.#return ; }
    }
    expect(new Spaced().has(new Spaced())).toBe(true);
    expect(new Spaced().sum()).toBe(3);
  });

  test("a decorator and destructuring targets", () => {
    const calls = [];
    class Target {
      static #in = (value, context) => { calls.push(context.name); };
      static #delete = 0;
      static #new = 0;
      static {
        class Decorated { @Target.#in method() {} }
        [Target.#delete] = [5];
        ({ value: Target.#new } = { value: 6 });
      }
      static read() { return [Target.#delete, Target.#new]; }
    }
    expect(calls).toEqual(["method"]);
    expect(Target.read()).toEqual([5, 6]);
  });
});
