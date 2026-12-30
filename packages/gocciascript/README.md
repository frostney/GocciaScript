# gocciascript

Run JavaScript and TypeScript that you do not trust, such as code a model wrote, in a sandbox.

This is the [GocciaScript](https://github.com/frostney/GocciaScript) engine as WebAssembly, with the host code for
Node, Bun and browsers. A script sees only the files you give it and reaches only the network addresses you list. It
is stopped at a time limit and at a memory limit. TypeScript runs as it is, with no build step.

```bash
npm install gocciascript
```

## Run a script

```js
import { run } from "gocciascript";

const result = await run(
  `import fs from "fs";
   const rows: { amount: number }[] = JSON.parse(fs.readFileSync("rows.json", "utf8"));
   const total = rows.reduce((sum, row) => sum + row.amount, 0);
   fs.writeFileSync("total.txt", String(total));
   console.log(total);`,
  { files: { "rows.json": '[{ "amount": 2 }, { "amount": 3 }]' }, timeoutMs: 1000 },
);

result.exitCode; // 0
result.stdout; // "5\n"
result.files["/total.txt"]; // a Uint8Array with "5"
```

`runFile("src/main.ts", { files })` runs one of the files, which can import the others.

A script that throws, has a syntax error or reaches a limit does not reject the promise. Its result has an `exitCode`
other than 0, the error in `stderr`, and the files it wrote until then. A wrong option does reject it, with a
`TypeError`.

| Option | Meaning | Default |
| --- | --- | --- |
| `files` | The files the script starts with, by path: text or bytes. A path that ends in `/` is an empty directory | none |
| `cwd` | Where the script's relative paths start | `/` |
| `path` | The path `run` gives the source, for its imports and error messages | `script.ts` |
| `stdin` | What the script reads from `/dev/stdin` | empty |
| `signal` | An `AbortSignal` that stops the run. The result then has `aborted: true` | |
| `timeoutMs` | The time limit, at most 2,147,481,647 (24.8 days) | 5000 |
| `maxMemory` | The engine's heap limit in bytes | 64 MiB |
| `maxOutput` | The bytes kept of `stdout`, and of `stderr`. `truncated` says that there was more | 1 MiB |
| `maxFiles`, `maxFileBytes` | How many files and directories there may be, and the files' bytes together | 20,000 and 64 MiB |
| `allowNet` | Where `fetch` may go: `api.example.com`, `*.example.com`, `10.0.0.0/8`, `GET+HEAD api.example.com:8443` | nowhere |
| `functions`, `modules` | Your own functions, as globals and as modules ([Give it functions](#give-it-functions)) | none |
| `value` | `false` leaves the script's last value unread | `true` |
| `compat` | Older JavaScript forms to switch on ([Syntax](#syntax)) | none |
| `virtualTimers` | Gives the script [timers that take no real time](#timers) | `false` |

A result has `value`, a copy of the script's last value, and `deleted`, the paths the script removed. To give a run's files to the next run, remove those, then
write `files`.

Runs share nothing. Several can go at once, each in a worker of its own that later runs use again.

## Give it functions

```js
const { value } = await run("6 * 7");
value; // 42

await run('say("good morning")', {
  functions: { say: (text) => console.log(`The script says: ${text}`) },
});
// prints: The script says: good morning
```

`functions` are globals. `modules` are for `import`; their names need a scheme such as `app:`:

```js
await run('import { list } from "app:orders"; for (const order of await list("open")) console.log(order.id);', {
  modules: { "app:orders": { list: async (state) => await database.orders(state) } },
});
```

- **Values are copied**, in both directions: strings, numbers, BigInt, booleans, `null`, `undefined`, arrays, objects,
  `Date`, errors and bytes. Any typed array or `ArrayBuffer` arrives as a `Uint8Array` of its bytes, and an instance of a
  class as a plain object, unless your program's class has a `Symbol.toStringTag`. Anything else, such as a function, a
  `Map` or an object that contains itself, is a `TypeError` in the script, and `undefined` in the last value.
- **Copies are limited**, so that a script cannot fill your program's memory. A copy has at most `maxMemory` characters,
  where each value or property name counts 8 beside its text, an array, object or `Date` 72, and an error or bytes 328. The
  arguments of all calls that wait for a promise share that limit, at 1,024 more for each call, and so do the results the
  script has not taken yet. A call past it throws a `RangeError` in the script. A last value past it, or one whose
  getter throws, fails the run, unless you leave it out with `value: false`.
- **An error** your function throws has the same name and message in the script, and nothing else of it. One the script
  does not catch makes the run fail.
- **A promise** your function returns is a promise in the script. The run waits for it.
- **`timeoutMs` counts the time your functions take.** A promise that never settles ends with the run. A function that
  blocks your own thread blocks your program, and no limit of the script's can stop it.
- **A function may start another run**, and wait for it. In a browser, start it before the function first waits: after
  that the run waits for a free worker, and there are as many as the machine has cores. When the inner run gets the
  same function, only your function can say how deep that goes.
- **A name the language or the engine already has**, such as `console`, rejects the run with a `TypeError`.
- **A script can call only what you give it**, with any arguments it likes, so check them. A script it starts with
  `runScript` does not get your functions.

just-bash and eve take `functions` and `modules` too.

## Timers

With `virtualTimers: true` a script has `setTimeout`, `setInterval`, `clearTimeout` and `clearInterval`. They run on a
virtual clock: a wait takes no real time, and `Date` moves on as if it had. An answer that `fetch` or one of your
functions still owes the script comes before any timer.

```js
const { stdout } = await run(
  `const start = Date.now();
   await new Promise((resolve) => setTimeout(resolve, 3 * 24 * 60 * 60 * 1000));
   console.log(Math.floor((Date.now() - start) / 86_400_000), "days");`,
  { virtualTimers: true },
);

stdout; // "3 days\n", in milliseconds
```

Leave them off for a script that waits for something outside it, such as a server it asks again every second: its waits
would be over at once. [Virtual timers](https://www.gocciascript.dev/docs/virtual-timers) has the details.

## just-bash

`gocciascript/just-bash` adds a `goccia` command to a [just-bash](https://github.com/vercel-labs/just-bash) shell. The
script works on the shell's own files.

```js
import { goccia } from "gocciascript/just-bash";
import { Bash } from "just-bash";

const bash = new Bash({
  customCommands: [goccia({ timeoutMs: 1000, allowNet: ["api.example.com"] })],
});
await bash.exec("echo '[1, 2, 3]' > data.json");
await bash.exec(`goccia -e 'import data from "./data.json"; console.log(data.length)'`);
```

`goccia script.ts`, `goccia -e '<code>'` and `goccia < script.ts` all work, in pipes too. When the shell itself is
stopped with its `signal`, the running script's file changes are lost, because just-bash no longer lets the command
write. A script that fails or reaches its own time limit keeps them.

Each `goccia` command copies the shell's files for its script, so `maxFiles` and `maxFileBytes` must have room for all
of them, and a large tree such as `node_modules` makes every command slower.

## eve

`gocciascript/eve` is a sandbox for [eve](https://github.com/vercel/eve) agents: a just-bash shell with the `goccia` command. The
shell, its `curl` and the scripts have no network unless `allowNet` lists an address.

```bash
npm install gocciascript just-bash
```

```ts
// agent/sandbox/sandbox.ts
import { defineSandbox } from "eve/sandbox";
import { GocciaSandbox } from "gocciascript/eve";

export const environment = GocciaSandbox.environment({
  timeoutMs: 1000,
});
export default defineSandbox(() => environment.open());
```

```ts
// agent/agent.ts
import { defineAgent } from "eve";

export default defineAgent({
  model: "…",
  // eve leaves just-bash out of a deployment unless it is named
  build: { externalDependencies: ["just-bash"] },
});
```

Tell the model how to write scripts ([Syntax](#syntax)):

```ts
// agent/instructions/goccia.ts
import { defineInstructions } from "eve/instructions";
import { guidance } from "gocciascript/eve";

export default defineInstructions({ content: guidance });
```

A session's files are kept in the directory that the `directory` option names, or without it in eve's cache directory.
Where that cache cannot be written, as on Vercel Functions, they are kept in the system's temporary directory. **A new
instance of the function starts without them**, so write what must last to a store of your own.

eve's file tools `glob` and `grep` work in this sandbox.

## Command line

```bash
npx gocciascript script.ts
npx gocciascript -e 'console.log(1 + 1)'
npx gocciascript < script.ts
```

The command is `GocciaRunner` with all its options (`--help` lists them), and it works on your real files. Its
[permissions](https://www.gocciascript.dev/docs/permissions) decide what a script may read, write and reach. On Windows
it sees only the files under the current directory.

## Syntax

GocciaScript is a modern subset of JavaScript and TypeScript. Scripts use `const` and `let`, `===`, arrow functions,
classes, modules and `for...of`. `var`, `function`, `==`, `while` and `for (;;)` are left out. There are no timers unless
you [switch them on](#timers).

A model writes that syntax reliably once it is told. `guidance` is the text for its system prompt or for the
description of your tool:

```js
import { guidance } from "gocciascript";
```

It says that there is no `setTimeout`. With `virtualTimers: true`, take that out:

```js
const withTimers = guidance.replace("require, process or setTimeout", "require or process");
```

To run existing code, switch the older forms on with `compat`, for example `compat: ["var", "function"]`. The names
are `annex-b`, `arguments-object`, `asi`, `for-in-loop`, `function`, `label`, `loose-equality`, `non-strict-mode`,
`traditional-for-loop`, `var` and `while-loops`.

## Where it runs

- **Node** 22.12 and newer, and **Bun**. On Bun, the command line runs files only.
- **Chrome and Edge** 137, **Firefox** 131, **Safari** 18.4, and newer. Vite and Next.js need no configuration.

The module is 13 MB (3.4 MB compressed), and the locale data for `Intl` is 9.6 MB. A browser loads the locale data
only when a script first uses it.

The first run in a browser loads the module. It rejects when the download fails or brings nothing for 20 seconds, and the
next run loads it again. A slow download of the module has no limit; `signal` ends the wait. The locale data has 120
seconds, after which the script runs without it. A run also rejects when its worker does not start within 30 seconds.

In a browser:

- A run with `functions` or `modules` needs Chrome or Edge 137, Firefox 153 or Safari 27, and rejects in an older one.
- A script's `fetch` is the page's: CORS applies, and only the address before and after a redirect is checked. A
  request to the page's own origin carries the user's cookies, so list that origin in `allowNet` only for scripts that
  may act as the user.
- On a page that is not
  [cross-origin isolated](https://developer.mozilla.org/docs/Web/API/Window/crossOriginIsolated), a run stopped by
  `signal` loses its files. A run that reaches its time limit keeps them everywhere. On any page, a run stopped while
  its `fetch` waits for a slow server can lose them.
- A content security policy needs `script-src 'wasm-unsafe-eval'` and `worker-src blob:`, and in `connect-src` your own
  origin and what `allowNet` lists.

From Node 22.12 to 24.14, the first run switches V8's `--experimental-wasm-exnref` on for the whole process.

On Next.js, a server that imports `just-bash` needs `serverExternalPackages: ["just-bash"]` in `next.config`.

## License

MIT. The package contains [ICU](https://icu.unicode.org), under the license in `ICU-LICENSE.txt`.
