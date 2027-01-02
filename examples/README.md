# Examples

Programs to copy and change. A folder with an `example.json` is one example. The ones directly in this folder are on [gocciascript.dev/examples](https://www.gocciascript.dev/examples). `scripts/test-examples.ts` runs each of them and compares what it prints with its `example.json`, and the website shows the same files.

`uses/` has the examples behind cards on the website's home page that the Examples page does not show. They are tested in the same way, by a name such as `uses/lockstep`.

The files directly in this folder are single scripts that `GocciaRunner` runs without options. `libgoccia/` has [programs in C, Rust, Nim and C#](#libgoccia) that run scripts themselves, `embedding/` has one in Free Pascal, and `npm-package/` one in JavaScript. `_experimental/` has scripts for unfinished features, and scripts that need options; its `.js` files give their command at the top.

## `example.json`

```json
{
  "title": "Web server",
  "text": "A few sentences: what it is, and what is worth a look.",
  "files": ["server.ts", "http.ts", "package.json"],
  "setup": "npm install",
  "network": "https://registry.npmjs.org/hono",
  "runs": [
    {
      "command": "GocciaRunner server.ts --allow-ffi",
      "output": ["http://localhost:8787"],
      "meanwhile": [
        {
          "command": "curl -s http://localhost:8787/hello",
          "output": ["hello", { "varies": "after 12 ms" }]
        }
      ]
    }
  ]
}
```

| Key | What it says |
|-----|--------------|
| `title`, `text` | What the website shows above the program |
| `files` | Every file of the folder but `example.json`, the one to read first in front. The check runs the example in a folder that has only these |
| `setup` | A command to give once, first. Optional |
| `network` | A URL the example needs. When it does not answer, the check leaves the example out and says so. Optional |
| `page` | How the website runs it in the visitor's browser, [below](#in-the-page). Optional |
| `runs` | The commands to give, one after another |

A run has:

| Key | What it says |
|-----|--------------|
| `command` | A program and its arguments, as in a shell, with quotes but without a pipe. `GocciaRunner`, `GocciaTestRunner` and the others are the built ones; any other program comes from the `PATH` |
| `output` | The lines it prints on standard output, without the two lines about the script and its times that `GocciaRunner` adds. `{ "varies": "…" }` is a line whose numbers differ on each run |
| `errors` | The lines it prints on standard error. Not compared when left out |
| `exitCode` | `0` when left out |
| `meanwhile` | Runs for a second terminal. The command is then one that runs until it is stopped, and these start when it has printed its `output`. It has no `errors` and no `exitCode` |

### In the page

The website runs the commands in the visitor's browser, one after another, each on the files the one before has left. There is a [WebAssembly build](../docs/webassembly.md) of `GocciaRunner` and `GocciaTestRunner` there, and `cat`. The visitor can change the files and the commands. Only text is kept from one command to the next, not images or other binary files. A browser cannot run `setup`: the packages of an example's `package.json` come from the website, which needs each as a dependency named `@examples/<package>`. `page` has, all optional:

| Key | What it says |
|-----|--------------|
| `from` | The first version whose browser build runs it. Until the website has that version, it shows the recorded output and no Run button |
| `note` | What is different in a browser, for the visitor. Markdown, with only `` `code` `` and links |
| `instead` | Files that take the place of others there, such as `{ "tcp.ts": "tcp.page.ts" }`. They lie in the folder, and are not in `files` |
| `shows` | A file the commands write, to show as a page. Its links to other files that were written work |
| `requests` | Requests for a server, as buttons: `[{ "method": "POST", "path": "/hello", "body": "Ada" }]`, where `body` can be left out. The visitor can send others |
| `visitors` | Names, such as `["Ada", "Bo"]`: each has a window with the server's page at `/`, and its WebSockets |

A program that waits for others, such as a server, runs in the page by **replay**. A file in `instead` imports `events.json`, which is `[]` at first. With each event the page adds to it, and runs the first command again from its start, with `--deterministic`. The program answers with lines that the visitor does not see, `@page` and then JSON:

- A server: each event is `{ "connection": 1, "bytes": "…" }`, what a client has sent, in Base64, or `null` when it hangs up. The program prints the same for what it sends. An event also has `after`, how many such lines the program had printed when the client sent it: the program gets it only after as many. `web-server/tcp.page.ts` does this.
- A program with a window: `{ "html": "…" }` is what the window shows, and the last one counts. An element with `data-event='{ "press": 7 }'` adds that object to the events when it is clicked; a field with it adds its `value` too when that has changed.

Run one example with the programs in `build/`:

```sh
bun run scripts/test-examples.ts static-site-generator
```

## `libgoccia`

Programs that run scripts through [the shared library](../docs/libgoccia.md). Its download has a copy of them. [Your First Program with libgoccia](../docs/libgoccia-tutorial.md) has the commands that build `hello.c` and `shop.c` on each system. The first lines of the other programs say how to build them.

| Program | What it does |
|---------|--------------|
| `c/hello.c` | Runs the JavaScript it is given: the tutorial's first program |
| `c/shop.c` | The same with a function for the script: the tutorial's second |
| `c/plugin.c` | Runs scripts that it doesn't trust, with limits, a module and files in memory |
| `checkout` in `c`, `rust`, `nim` and `csharp` | Calls a script's functions, handles an error, waits for a timer and a promise |
| `steps` in `c`, `rust`, `nim` and `csharp` | Runs a line of JavaScript, gives a script a function and calls one of the script's |
| `csharp-await` | Awaits a script's functions, with the engine on a thread of its own |

Those in C use the library's own header. The other languages have files that you can copy into a program of yours:

| Folder | Its declarations of the library | The engine for your program | What finds the library |
|--------|---------------------------------|-----------------------------|------------------------|
| `rust` | `src/goccia.rs`, written by hand | `src/script.rs` | `build.rs`: copy it too |
| `nim` | `goccia.nim`, written by hand, with the constants from the header | `scripting.nim` | `goccia.nim` |
| `csharp` | `Goccia.cs`, written by hand | `Script.cs` | The items with the library in `checkout.csproj`: copy them too |

`steps` is also there [in Free Pascal](embedding/Steps.pas), with [the engine's own units](../docs/embedding.md), and [in JavaScript](npm-package/steps.mjs), with [the npm package `gocciascript`](../docs/webassembly.md#the-npm-package). The website's home page shows what follows each `step` comment in these programs, so keep the lines there short.

These have no `example.json`. A visitor cannot run them with GocciaScript's programs alone: they need the library's package and their own language's compiler. CI runs them against the package: the C programs on each system that the library is released for, those in Rust and C# on all of these but 32-bit Windows, and those in Nim on Linux x64 ([Shared Library](../docs/build-system.md#shared-library)). `steps` in Rust and C# runs on Linux x64 only.
