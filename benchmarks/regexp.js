/*---
description: RegExp constructor, prototype, and string integration benchmarks
---*/

import { bench, group } from "goccia:microbench";

group("RegExp construction", () => {
  bench("regex literal creation", () => {
    const regex = /foo(bar)?/gi;
  });

  bench("new RegExp(pattern, flags)", () => {
    const regex = new RegExp("foo(bar)?", "gi");
  });

  bench("RegExp(existingRegex) returns the same regex", ({ *setup() {
    const regex = (() => /foo(bar)?/gi)();
    yield () => {
      const result = RegExp(regex);
    };
  } }).setup);
});

group("RegExp prototype methods", () => {
  bench("test() on a global regex", ({ *setup() {
    const { regex, input } = (() => ({
      regex: /foo/g,
      input: "foo bar foo baz foo",
    }))();
    yield () => {
      regex.lastIndex = 0;
      const matched = regex.test(input);
    };
  } }).setup);

  bench("exec() with capture groups", ({ *setup() {
    const { regex, input } = (() => ({
      regex: /(foo)(bar)?/g,
      input: "foo foobar foo",
    }))();
    yield () => {
      regex.lastIndex = 0;
      const match = regex.exec(input);
    };
  } }).setup);

  bench("toString()", ({ *setup() {
    const regex = (() => /foo(bar)?/gim)();
    yield () => {
      const value = regex.toString();
    };
  } }).setup);
});

group("String integration with RegExp", () => {
  bench("match() with global regex", ({ *setup() {
    const input = (() => "foo bar foo baz foo")();
    yield () => {
      const matches = input.match(/foo/g);
    };
  } }).setup);

  bench("match() with many global results", ({ *setup() {
    const input = (() => "foo ".repeat(256))();
    yield () => {
      const matches = input.match(/foo/g);
    };
  } }).setup);

  bench("matchAll() with capture groups", ({ *setup() {
    const input = (() => "foo1 foo2 foo3")();
    yield () => {
      const results = [];
      for (const match of input.matchAll(/(foo)([0-9])/g)) {
        results.push(match[1]);
      }
    };
  } }).setup);

  bench("replace() with global regex", ({ *setup() {
    const input = (() => "foo bar foo baz foo")();
    yield () => {
      const replaced = input.replace(/foo/g, "qux");
    };
  } }).setup);

  bench("replace() with many global results", ({ *setup() {
    const input = (() => "foo ".repeat(256))();
    yield () => {
      const replaced = input.replace(/foo/g, "qux");
    };
  } }).setup);

  bench("search() with regex", ({ *setup() {
    const input = (() => "alpha beta gamma delta")();
    yield () => {
      const index = input.search(/gamma/);
    };
  } }).setup);

  bench("split() with regex separator", ({ *setup() {
    const input = (() => "foo,bar;baz,qux")();
    yield () => {
      const parts = input.split(/[;,]/);
    };
  } }).setup);

  bench("split() of a text into lines", ({ *setup() {
    const input = (() => "  const value = compute(input, options);\r\n".repeat(500))();
    yield () => {
      const lines = input.split(/\r?\n/);
    };
  } }).setup);
});

group("RegExp searches of a long text", () => {
  const source = (() => {
    const body = "  const value = compute(input, options);\n  if (value > 1) { Ledger.record(value); }\n  return value;\n";
    const part = (i) => `import { a${i}, b${i} } from "./mod${i}.js";\nexport { c${i} } from "../lib/c${i}";\n` +
      `export function f${i}(input, options) {\n${body}}\n`.repeat(4);
    return Array.from({ length: 50 }, (_, i) => part(i)).join("\n");
  });

  bench("matchAll() of multiline import lines", ({ *setup() {
    const input = source();
    yield () => {
      const specifiers = [...input.matchAll(/^((?:import|export)\b[^;]*?\bfrom\s*)(["'])(\.\.?\/[^"']+)\2/gm)];
    };
  } }).setup);

  bench("replace() of a word", ({ *setup() {
    const input = source();
    yield () => {
      const replaced = input.replace(/\bLedger\b/g, "Book");
    };
  } }).setup);

  bench("match() of the lines that have a word", ({ *setup() {
    const input = source();
    yield () => {
      const lines = input.match(/^.*options.*$/gm);
    };
  } }).setup);

  bench("test() of a pattern that matches nowhere", ({ *setup() {
    const input = source();
    yield () => {
      const found = /^(?:class|enum)\b/m.test(input);
    };
  } }).setup);
});
