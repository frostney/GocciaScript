# Examples

Programs to copy and change. A folder with an `example.json` is one example. The ones directly in this folder are on [gocciascript.dev/examples](https://www.gocciascript.dev/examples). `scripts/test-examples.ts` runs each of them and compares what it prints with its `example.json`, and the website shows the same files.

`uses/` has the examples behind cards on the website's home page that the Examples page does not show. They are tested in the same way, by a name such as `uses/lockstep`.

The files directly in this folder are single scripts that `GocciaRunner` runs without options. `libgoccia/` has [two programs in C, Rust, Nim and C#](#libgoccia) that run scripts themselves, `embedding/` has the shorter one in Free Pascal, and `npm-package/` has it in JavaScript. `_experimental/` has scripts for unfinished features, and scripts that need options; its `.js` files give their command at the top.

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

`checkout` is the same small program four times: it runs a script through [the shared library](../docs/installation.md#the-shared-library), gives it a function, calls the script's functions, handles an error, and waits for a timer and a promise. The first lines of each say how to build it. Who owns what is at the top of the C program, and at the top of the wrapper in the other languages. The C program is for every system, the Rust one for Linux and macOS, and the others are written for Linux.

`steps` runs a line of JavaScript, gives a script a function and calls one of the script's. [`embedding/Steps.pas`](embedding/Steps.pas) does the same with [the engine's Free Pascal units](../docs/embedding.md); `scripts/engine/embedding-examples-test.py` runs it. [`npm-package/steps.mjs`](npm-package/steps.mjs) does it with [the npm package `gocciascript`](../docs/webassembly.md#the-npm-package), whose tests run it. The website's home page shows what follows each `step` comment in these programs, so keep the lines there short.

| Folder | Its declarations of the library | A wrapper to copy together with them | What finds the library |
|--------|---------------------------------|--------------------------------------|------------------------|
| `c` | The library's own header | | The compiler's options, in the first lines of each program |
| `rust` | `src/goccia.rs`, written by hand | `src/script.rs` | `build.rs`: copy it too |
| `nim` | `goccia.nim`, written by hand, with the constants from the header | `scripting.nim` | `goccia.nim` |
| `csharp` | `Goccia.cs`, written by hand | `Script.cs` | The item with `libgoccia.so` in `checkout.csproj`: copy it too |

These have no `example.json`. A visitor cannot run them with GocciaScript's programs alone: they need the library's package and their own language's compiler. `scripts/library/package-test.sh` runs the C programs on each system that the library is released for, and `scripts/library/languages-test.sh` the others on Linux x64 ([Shared Library](../docs/build-system.md#shared-library)).
