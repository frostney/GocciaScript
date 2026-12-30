/** Functions of the program that a script calls, and the script's value. */

import assert from "node:assert/strict";
import { AsyncLocalStorage } from "node:async_hooks";
import { availableParallelism } from "node:os";
import { test } from "node:test";
import { run, runFile } from "gocciascript";

const text = (bytes) => new TextDecoder().decode(bytes);
const sleep = (ms) => new Promise((resolve) => setTimeout(resolve, ms));
/** The value of a script that ran. */
async function result(source, options) {
  const { exitCode, stderr, value } = await run(source, options);
  assert.equal(exitCode, 0, stderr);
  return value;
}

test("the last value of a script is the result's", async () => {
  assert.equal(await result("6 * 7"), 42);
  assert.equal(await result("const n = 1;"), undefined);
  assert.equal(await result("Promise.resolve('later')"), "later");
  assert.equal(await result("await 1; ({ a: 1 }).a"), 1);
  for (const source of ["() => 1", "new Map()", "Symbol()"])
    assert.equal(await result(source), undefined, source);
  assert.deepEqual(await result("[() => 1, 2]"), [undefined, 2]);
  assert.equal((await run("1; throw new Error('no');")).value, undefined);
});

test("with virtualTimers a promise of the program's comes before any timer", async () => {
  const source = `const start = Date.now();
    const first = await Promise.race([
      slow(),
      new Promise((resolve) => setTimeout(resolve, 1, "timer")),
    ]);
    await new Promise((resolve) => setTimeout(resolve, 86_400_000));
    [first, Date.now() - start >= 86_400_000]`;
  const slow = async () => {
    await sleep(50);
    return "answer";
  };
  assert.deepEqual(
    await result(source, { virtualTimers: true, functions: { slow } }),
    ["answer", true],
  );
});

test("a value is not read for a program that does not want it", async () => {
  const source =
    "({ get a() { console.log('read'); throw new Error('mine'); } })";
  const read = await run(source);
  assert.equal(read.exitCode, 1);
  assert.equal(read.stdout, "read\n");
  assert.match(read.stderr, /Error: mine/);
  const without = await run(source, { value: false });
  assert.deepEqual(
    [without.exitCode, without.stdout, without.value],
    [0, "", undefined],
  );
});

test("a script calls a function of the program", async () => {
  const said = [];
  const say = (what) => said.push(`The script says: ${what}`);
  assert.equal(await result('say("good morning")', { functions: { say } }), 1);
  assert.deepEqual(said, ["The script says: good morning"]);
});

const values = [
  undefined,
  null,
  true,
  -0,
  Number.NaN,
  Number.POSITIVE_INFINITY,
  5e-324,
  "",
  "grün 😀 \0",
  "\ud800",
  -(2n ** 200n),
  [1, [undefined, "x"]],
  { a: { b: [] }, "": 1, 7: 2 },
  new Date(1e12),
  Uint8Array.of(0, 255, 10),
  new TypeError("no"),
];

test("values go in and out as copies", async () => {
  const seen = [];
  const same = (...args) => {
    seen.push(args);
    return args;
  };
  assert.deepEqual(
    await result("same(...same(...same().concat(all())))", {
      functions: { same, all: () => values },
    }),
    values,
  );
  assert.deepEqual(seen, [[], values, values]);
  // Node 22's deepEqual finds no two invalid dates equal
  const [invalid] = await result("same(new Date(NaN))", {
    functions: { same },
  });
  assert.equal(`${seen[3][0]}, ${invalid}`, "Invalid Date, Invalid Date");
});

test("a script sees its own kinds of objects", async () => {
  const kinds = `[all().map((v) => v instanceof Object ? v.constructor.name : typeof v),
    all()[13] instanceof Date, all()[14] instanceof Uint8Array, all()[15] instanceof TypeError]`;
  assert.deepEqual(await result(kinds, { functions: { all: () => values } }), [
    "undefined,object,boolean,number,number,number,number,string,string,string,bigint,Array,Object,Date,Uint8Array,TypeError".split(
      ",",
    ),
    true,
    true,
    true,
  ]);
});

test("a copy is the other side's own", async () => {
  const held = { list: [1] };
  assert.deepEqual(
    await result("const a = get(); a.list.push(2); a.x = 1; get()", {
      functions: { get: () => held },
    }),
    { list: [1] },
  );
  assert.deepEqual(held, { list: [1] });
});

test("a script cannot pass what is no value, and the function is not called", async () => {
  let calls = 0;
  const count = () => ++calls;
  const tries = [
    "() => 1",
    "Symbol('s')",
    "new Map()",
    "{ in: [new Set()] }",
    "/x/",
    "new Proxy({}, {})",
    "Promise.resolve()",
    "count",
    "(() => { const a = []; a.push(a); return a; })()",
  ];
  const got = await result(
    `[${tries.map((what) => `() => count(${what})`).join()}].map((f) => { try { return f(); } catch (e) { return e instanceof TypeError ? e.message : e; } })`,
    { functions: { count } },
  );
  for (const [index, message] of got.entries())
    assert.match(
      `${message}`,
      /cannot be passed to a function of the host/,
      tries[index],
    );
  assert.equal(calls, 0);
});

test("a getter runs in the script, and what it throws is the script's", async () => {
  assert.deepEqual(
    await result(
      `const got = [take({ get a() { return take(1); } })];
       try { take({ get a() { throw new RangeError("mine"); } }); } catch (e) { got.push(e.name + e.message); }
       got`,
      { functions: { take: (value) => value } },
    ),
    [{ a: 1 }, "RangeErrormine"],
  );
});

test("an error of the program's has its name and message in the script, and nothing else", async () => {
  class HttpError extends Error {
    name = "HttpError";
    token = "secret";
  }
  const { value, stderr } = await run(
    `const got = []; for (const f of [ranged, custom, text, () => bad()]) try { f(); } catch (e) {
       got.push([e instanceof RangeError, e instanceof Error, String(e), Object.keys(e ?? {}).length, String(e?.stack).includes("functions.test")]);
     } got`,
    {
      functions: {
        ranged() {
          throw new RangeError("too far");
        },
        custom() {
          throw new HttpError("404");
        },
        text() {
          throw "just text";
        },
        bad: () => new Map(),
      },
    },
  );
  assert.equal(stderr, "");
  assert.deepEqual(value.slice(0, 2), [
    [true, true, "RangeError: too far", 0, false],
    [false, true, "HttpError: 404", 0, false],
  ]);
  assert.equal(value[2][2], "just text");
  assert.match(value[3][2], /TypeError: a Map cannot be passed to a script/);
});

test("an error nobody catches fails the script where it called", async () => {
  const fail = () => {
    throw new Error("the program said no");
  };
  const { exitCode, stderr } = await run("const n = 1;\nfail();", {
    functions: { fail },
  });
  assert.equal(exitCode, 1);
  assert.match(stderr, /Error: the program said no\n.*\/script\.ts:2:/);
  const rejected = await run("await fail();", {
    functions: { fail: async () => fail() },
  });
  assert.equal(rejected.exitCode, 1);
  assert.match(rejected.stderr, /the program said no/);
});

test("a function's promise is one in the script", async () => {
  const wait = async (ms, what) => {
    await sleep(ms);
    if (what === "no") throw new RangeError(what);
    return what;
  };
  const started = performance.now();
  const { value, stdout, stderr } = await run(
    `const first = wait(300, "slow");
     console.log(first instanceof Promise);
     const all = await Promise.allSettled([first, wait(200, "fast"), wait(1, "no")]);
     wait(20, "nobody waits").then((what) => console.log(what));
     [all.map((r) => r.value ?? r.reason.name), await Promise.race([wait(200, "b"), wait(1, "a")])]`,
    { functions: { wait } },
  );
  assert.equal(stderr, "");
  assert.deepEqual(value, [["slow", "fast", "RangeError"], "a"]);
  assert.equal(stdout, "true\nnobody waits\n");
  assert.ok(performance.now() - started < 480 + 1000);
});

test("many promises settle in any order", async () => {
  const value = await result(
    "(await Promise.all(Array.from({ length: 500 }, (_, i) => half(i)))).reduce((a, b) => a + b, 0)",
    {
      functions: {
        half: async (n) => {
          await sleep((n * 7) % 20);
          return n / 2;
        },
      },
    },
  );
  assert.equal(value, (499 * 500) / 4);
});

test("an answer too large for the script is an error it can catch", async () => {
  const long = (n) => "x".repeat(n);
  const fail = (n) => {
    throw new RangeError(long(n));
  };
  const functions = {
    long,
    fail,
    longLater: async (n) => long(n),
    failLater: async (n) => fail(n),
    small: async () => "small",
  };
  // a copy of up to 64 Mi characters may be sent, and 40 Mi need 80 MiB
  for (const name of ["long", "fail"]) {
    const { value, stderr } = await run(
      `const size = 40 * 2 ** 20; const got = [];
       const all = [small()];
       try { ${name}(size); } catch (e) { got.push(e.name, e.message.length < 100); }
       try { await ${name}Later(size); } catch (e) { got.push(e.name, e.message.length < 100); }
       [...got, await all[0], await small()]`,
      { functions, timeoutMs: 30_000 },
    );
    assert.deepEqual(
      value,
      ["RangeError", true, "RangeError", true, "small", "small"],
      stderr,
    );
  }
});

test("what promises came to does not pile up while a script is busy", async () => {
  let settled = 0;
  const functions = {
    big: async () => {
      settled++;
      return "x".repeat(2 ** 20);
    },
  };
  const value = await result(
    `const all = Array.from({ length: 40 }, () => big().then((text) => text.length));
     const until = Date.now() + 300;
     while (Date.now() < until);
     (await Promise.allSettled(all)).map((r) => r.reason?.name ?? r.value)`,
    {
      functions,
      maxMemory: 16 * 2 ** 20,
      timeoutMs: 30_000,
      compat: ["while-loops"],
    },
  );
  assert.equal(settled, 40);
  const [came, refused] = [2 ** 20, "RangeError"].map(
    (what) => value.filter((got) => got === what).length,
  );
  assert.ok(came > 3 && came < 16, `${came}`);
  assert.equal(came + refused, 40);
});

test("a promise that never settles ends at the time limit, and the files are kept", async () => {
  const started = performance.now();
  for (const source of ["await never();", "never();"]) {
    const { exitCode, stderr, files } = await run(
      `import fs from "fs"; fs.writeFileSync("kept", "1"); ${source}`,
      { timeoutMs: 200, functions: { never: () => new Promise(() => {}) } },
    );
    assert.equal(exitCode, 1);
    assert.match(stderr, /timed out after 200ms/);
    assert.equal(text(files["/kept"]), "1");
  }
  assert.ok(performance.now() - started < 2000);
});

test("the time a function takes is the script's, and the files are kept", async () => {
  // 100 ms, and one that is past the time the host itself would wait
  for (const ms of [300, 2500]) {
    const block = () => {
      const until = performance.now() + ms;
      while (performance.now() < until);
    };
    const { exitCode, stdout, stderr, files } = await run(
      `import fs from "fs"; fs.writeFileSync("kept", "1");
       try { block(); } catch { console.log("caught"); } console.log("on");`,
      { timeoutMs: 100, functions: { block } },
    );
    assert.equal(exitCode, 1);
    assert.equal(stdout, "");
    assert.match(stderr, /timed out after 100ms/);
    assert.equal(text(files["/kept"]), "1");
  }
});

test("a signal stops a script that waits for a function, which keeps its files", async () => {
  for (const when of ["at once", "later"]) {
    const controller = new AbortController();
    const started = performance.now();
    const result = await run(
      `import fs from "fs"; fs.writeFileSync("kept", "1"); await wait();`,
      {
        signal: controller.signal,
        timeoutMs: 30_000,
        functions: {
          wait() {
            if (when === "at once") controller.abort();
            else setTimeout(() => controller.abort(), 50);
            return new Promise(() => {});
          },
        },
      },
    );
    assert.ok(performance.now() - started < 1900);
    assert.equal(result.aborted, true);
    assert.equal(result.stderr, "");
    assert.equal(result.value, undefined);
    assert.equal(text(result.files["/kept"]), "1");
  }
});

test("a signal ends the calls of a script that makes one after another", async () => {
  for (const _ of Array(30).keys()) {
    const controller = new AbortController();
    let late = 0;
    const running = run("for (const _ of Array(4e9).keys()) f();", {
      signal: controller.signal,
      functions: {
        f() {
          if (controller.signal.aborted) late++;
        },
      },
    });
    await sleep(30);
    controller.abort();
    assert.equal((await running).aborted, true);
    assert.equal(late, 0);
  }
});

test("a promise that settles after its run is in no other run", async () => {
  const settle = [];
  const functions = { later: () => new Promise((r) => settle.push(r)) };
  for (const n of Array(5).keys()) {
    const running = run("await later()", { functions, timeoutMs: 150 });
    if (n > 0) {
      while (settle.length <= n) await sleep(1);
      settle[n - 1]("from the run before");
    }
    const { value, stderr } = await running;
    assert.equal(value, undefined);
    assert.match(stderr, /timed out/);
  }
});

test("a module's functions are imported, and are no globals", async () => {
  const list = (path) => [`${path}/a`];
  const modules = {
    "app:files": { list, "not a name": () => 1, default: () => "default" },
    "app:other": { class: () => "c" },
  };
  const { value, stderr } = await runFile("main.ts", {
    modules,
    functions: { say: () => "said" },
    files: {
      "main.ts": `import files, { list, "not a name" as odd } from "app:files";
        import { deeper } from "./lib";
        const other = await import("app:other");
        [list("x"), odd(), files(), deeper(), other.class(), say(), typeof globalThis.list, Object.keys(other)]`,
      "lib.ts":
        'import { list } from "app:files"; export const deeper = () => list("y");',
    },
  });
  assert.equal(stderr, "");
  assert.deepEqual(value, [
    ["x/a"],
    1,
    "default",
    ["y/a"],
    "c",
    "said",
    "undefined",
    ["class"],
  ]);
  const without = await run('import { list } from "app:files";');
  assert.equal(without.exitCode, 1);
  assert.match(without.stderr, /app:files/);
  const missing = await run('import { none } from "app:files";', { modules });
  assert.equal(missing.exitCode, 1);
  assert.match(missing.stderr, /none/);
});

test("a name that is taken or is none fails the run with a TypeError", async () => {
  for (const name of ["console", "undefined", "Array", "fetch"])
    await assert.rejects(run("1", { functions: { [name]() {} } }), {
      name: "TypeError",
      message: new RegExp(`functions: .* has a global "${name}"`),
    });
  await assert.rejects(run("1", { functions: { "a b"() {} } }), {
    name: "TypeError",
    message: /"a b" is not a name a script can use/,
  });
  await assert.rejects(run("1", { modules: { files: { list() {} } } }), {
    name: "TypeError",
    message: /"files" is not a specifier with a scheme/,
  });
  await assert.rejects(
    run("1", { modules: { "goccia:search": { list() {} } } }),
    { name: "TypeError", message: /goccia:search/ },
  );
  assert.equal(await result("2"), 2);
});

test("a script may have a variable of a function's name", async () => {
  assert.equal(
    await result("const say = (n: number) => n + 1; say(1)", {
      functions: { say: () => "the program's" },
    }),
    2,
  );
});

test("a script has the functions it was given and nothing more", async () => {
  const names = "Object.getOwnPropertyNames(globalThis).sort()";
  const without = await result(names);
  const given = await result(names, { functions: { say() {} } });
  assert.deepEqual(
    given.filter((name) => !without.includes(name)),
    ["say"],
  );
  // and so has the next one on the same worker
  assert.deepEqual(await result(names), without);
  const probe = await result(
    `import fs from "fs";
     const device = ["/.goccia", "/.goccia/host", "/host"].map((path) => fs.existsSync(path));
     [Object.getOwnPropertyNames(say).sort(), say.constructor === Function, Object.getPrototypeOf(say) === Function.prototype, device]`,
    { functions: { say() {} } },
  );
  assert.deepEqual(probe, [
    ["length", "name"],
    true,
    true,
    [false, false, false],
  ]);
});

test("a run a script starts does not have its functions", async () => {
  const value = await result(
    `import { $, runScript } from "goccia"; import fs from "fs";
     fs.writeFileSync("/in.ts", "typeof say");
     fs.writeFileSync("/shell.ts", "console.log(typeof say)");
     fs.writeFileSync("/mod.ts", 'import { list } from "app:files"; list()');
     const none = runScript("/mod.ts");
     [runScript("/in.ts").result, (await $\`goccia /shell.ts\`.text()).trim(), none.exitCode === 0, typeof say, say()]`,
    {
      functions: { say: () => "said" },
      modules: { "app:files": { list: () => 1 } },
    },
  );
  assert.deepEqual(value, [
    "undefined",
    "undefined",
    false,
    "function",
    "said",
  ]);
});

test("nothing a script passes changes the program's objects", async () => {
  let got;
  await result(
    `take(JSON.parse('{ "__proto__": { "admin": true }, "constructor": 1 }'))`,
    {
      functions: {
        take(value) {
          got = value;
        },
      },
    },
  );
  assert.deepEqual(Object.keys(got), ["__proto__", "constructor"]);
  assert.equal(got.admin, undefined);
  assert.equal({}.admin, undefined);
});

test("a copy may be as long as the script's memory, and no longer", async () => {
  const size = 20 * 2 ** 20;
  const functions = {
    count: (what) => what.length,
    make: (n) => "ü".repeat(n),
    bytes: (n) => new Uint8Array(n).fill(7),
  };
  assert.deepEqual(
    await result(
      `[count("x".repeat(${size})), make(${size / 4}).length, bytes(${size}).at(-1), count(bytes(${size}))]`,
      { functions, maxMemory: 256 * 2 ** 20, timeoutMs: 60_000 },
    ),
    [size, size / 4, 7, size],
  );
  const { value, stderr } = await run(
    `const got = []; for (const f of [() => make(2 ** 21), () => bytes(2 ** 22)])
       try { got.push(typeof f()); } catch (e) { got.push(e.name); } got`,
    { functions, maxMemory: 2 ** 20 },
  );
  assert.deepEqual(value, ["RangeError", "RangeError"], stderr);
});

test("a value larger than the script's memory fails the run", async () => {
  const maxMemory = 16 * 2 ** 20;
  // few characters are much memory once they are read, so a value counts for
  // more than its text: value-copy.test.ts has the same sizes
  for (const [what, size] of [
    ['"x".repeat(1000)', 1006 + 8],
    ["null", 1 + 8],
    ["[]", 3 + 72],
    ["{}", 3 + 72],
    ["{ a: null }", 3 + 72 + 4 + 8 + 9],
    ["new Date(0)", 17 + 72],
    ["new Uint8Array(0)", 3 + 328],
    ["new Error('')", 14 + 328],
  ]) {
    const some = (share) =>
      run(
        `const what = ${what}; const many = Array(100).fill(what); Array(${Math.round((maxMemory * share) / size / 100)}).fill(many);`,
        { maxMemory, timeoutMs: 30_000 },
      );
    const within = await some(0.9);
    assert.equal(within.exitCode, 0, `${what}: ${within.stderr}`);
    const { exitCode, stderr, value } = await some(1.01);
    assert.equal(exitCode, 1, what);
    assert.match(stderr, /RangeError: A copy of the value is larger/);
    assert.equal(value, undefined);
  }
});

test("numbers as names do not make a small value a large one", async () => {
  const { memoryUsage } = process;
  for (const key of [320, 1023]) {
    const before = memoryUsage().rss;
    const value = await result(
      `const o = { ${key}: null }; Array.from({ length: 80_000 }, () => o)`,
      { timeoutMs: 30_000 },
    );
    const grown = (memoryUsage().rss - before) / 2 ** 20;
    assert.equal(value.length, 80_000);
    assert.deepEqual(value[79_999], { [key]: null });
    // 220 MiB and more where a JavaScript engine reserves room for the others
    assert.ok(grown < 150, `${key}: ${grown} MiB`);
  }
});

test("calls that are not settled hold no more than the script's memory", async () => {
  let held = 0;
  const functions = {
    hold: async (what) => {
      held += what.length;
      await sleep(100);
    },
  };
  const names = await result(
    `const s = "x".repeat(2 ** 20); const names = [];
     for (const _ of Array(20).keys()) try { hold(s); } catch (e) { names.push(e.name); }
     await hold("");
     hold(s);
     names`,
    { functions, maxMemory: 8 * 2 ** 20 },
  ).catch((error) => error);
  assert.ok(held <= 9 * 2 ** 20, `${held}`);
  assert.deepEqual(new Set(names), new Set(["RangeError"]));
});

test("calls inside each other's arguments share the script's memory", async () => {
  let held = 0;
  const maxMemory = 4 * 2 ** 20;
  const send = (text) => {
    held += text.length;
    return new Promise(() => {});
  };
  const { stderr } = await run(
    `const s = "x".repeat(${maxMemory / 8}); let refused;
     const nest = (n) => {
       try { send(s, { get next() { if (n > 0) nest(n - 1); return 1; } }); }
       catch (e) { refused = e; }
     };
     nest(20);
     throw refused;`,
    { functions: { send }, maxMemory },
  );
  assert.match(stderr, /^RangeError: /);
  assert.ok(held > maxMemory / 2 && held <= maxMemory, `${held}`);
});

test("a call the script saw fail was not made", async () => {
  const calls = [];
  const functions = {
    wait: () => new Promise(() => {}),
    order(n) {
      calls.push(n);
      return new Promise(() => {});
    },
  };
  // as many promises as fill their list, in a heap with no room for a longer one
  // what the script needs once the heap is full, it makes before that
  const { stdout, stderr } = await run(
    `for (const _ of Array(8192).keys()) wait();
     const fill = [], tries = Array(3000), made = Array(30).fill(false), turns = made.keys();
     for (const size of [2 ** 19, 2 ** 16, 2 ** 13, 2 ** 11, 2 ** 10, 2 ** 8])
       try { for (const _ of tries) fill.push(new Uint8Array(size)); } catch {}
     for (const n of turns) { try { order(n); made[n] = true; } catch {} fill.pop(); }
     fill.length = 0;
     console.log([...made.keys()].filter((n) => made[n]).join());
     throw new Error("end");`,
    { functions, maxMemory: 16 * 2 ** 20, timeoutMs: 30_000 },
  );
  assert.match(stderr, /Error: end/);
  assert.equal(stdout.trim(), calls.join());
  assert.ok(calls.length < 30);
});

test("results the script took make room for others", async () => {
  const value = await result(
    `const lengths = [];
     for (const _ of Array(40).keys()) lengths.push((await big()).length);
     lengths`,
    {
      functions: { big: async () => "x".repeat(2 ** 20) },
      maxMemory: 16 * 2 ** 20,
      timeoutMs: 30_000,
    },
  );
  assert.deepEqual(new Set(value), new Set([2 ** 20]));
});

test("a function is called at the depth a script is", async () => {
  const deep = "const down = (n) => (n === 0 ? say() : down(n - 1) + 1); down(";
  const functions = { say: () => 1 };
  assert.equal(await result(`${deep}2000)`, { functions }), 2001);
  let nested = 1;
  for (const _ of Array(900).keys()) nested = [nested];
  assert.deepEqual(
    await result("same(same())", {
      functions: { same: (value) => value ?? nested },
    }),
    nested,
  );
});

test("a script can call thousands of times", async () => {
  let calls = 0;
  await result("for (const i of Array(20_000).keys()) add(i);", {
    timeoutMs: 30_000,
    functions: {
      add() {
        calls++;
      },
    },
  });
  assert.equal(calls, 20_000);
});

test("runs at the same time have functions of their own", async () => {
  const context = new AsyncLocalStorage();
  const got = await Promise.all(
    Array.from({ length: 10 }, (_, i) =>
      context.run(`user ${i}`, () =>
        result(`[me(), await later(), who()].join()`, {
          functions: {
            me: () => i,
            later: async () => {
              await sleep(5);
              return -i;
            },
            who: () => context.getStore(),
          },
        }),
      ),
    ),
  );
  assert.deepEqual(
    got,
    got.map((_, i) => `${i},${i ? -i : 0},user ${i}`),
  );
});

test("a function may start a run", async () => {
  const functions = {
    again: async (source) => (await run(source)).value,
  };
  assert.equal(await result('await again("6 * 7")', { functions }), 42);
});

test("functions that start runs do not wait for each other's place", async () => {
  // more than there are places, each with a run in a run in it
  const again = async (source) => (await run(source, options)).value;
  const options = { functions: { again }, timeoutMs: 60_000 };
  const all = Array.from({ length: 2 * availableParallelism() + 1 }, () =>
    result(
      `(await Promise.all([again('await again("20 + 1")'), again("21")])).reduce((a, b) => a + b)`,
      options,
    ),
  );
  assert.deepEqual(new Set(await Promise.all(all)), new Set([42]));
});
