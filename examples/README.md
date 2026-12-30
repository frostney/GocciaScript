# Examples

Programs to copy and change. A folder with an `example.json` is one example. The ones directly in this folder are on [gocciascript.dev/examples](https://www.gocciascript.dev/examples). `scripts/test-examples.ts` runs each of them and compares what it prints with its `example.json`, and the website shows the same files.

`uses/` has the examples behind cards on the website's home page that the Examples page does not show. They are tested in the same way, by a name such as `uses/lockstep`.

The files directly in this folder are single scripts that `GocciaRunner` runs without options. `libgoccia/` has [one program in C, Rust, Nim and C#](#libgoccia) that runs scripts itself. `_experimental/` has scripts for unfinished features, and scripts that need options; its `.js` files give their command at the top.

## `example.json`

```json
{
  "title": "Web server",
  "text": "A few sentences: what it is, and what is worth a look.",
  "files": ["server.ts", "http.ts", "package.json"],
  "setup": "npm install",
  "network": "https://registry.npmjs.org/hono",
  "systems": ["darwin", "linux"],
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
| `systems` | The systems it runs on, as Node.js names them: `darwin`, `linux`, `win32`. All when left out |
| `runs` | The commands to give, one after another |

A run has:

| Key | What it says |
|-----|--------------|
| `command` | A program and its arguments, as in a shell, with quotes but without a pipe. `GocciaRunner`, `GocciaTestRunner` and the others are the built ones; any other program comes from the `PATH` |
| `output` | The lines it prints on standard output, without the two lines about the script and its times that `GocciaRunner` adds. `{ "varies": "…" }` is a line whose numbers differ on each run |
| `errors` | The lines it prints on standard error. Not compared when left out |
| `exitCode` | `0` when left out |
| `meanwhile` | Runs for a second terminal. The command is then one that runs until it is stopped, and these start when it has printed its `output`. It has no `errors` and no `exitCode` |

Run one example with the programs in `build/`:

```sh
bun run scripts/test-examples.ts static-site-generator
```

## `libgoccia`

The same small program four times: it runs a script through [the shared library](../docs/installation.md#the-shared-library), gives it a function, calls the script's functions, handles an error, and waits for a timer and a promise. The first lines of each say how to build it and who owns what. The C program is for every system, and the others are written for Linux.

| Folder | Its declarations of the library |
|--------|---------------------------------|
| `c` | The library's own header |
| `rust` | `src/goccia.rs`, written by hand |
| `nim` | `goccia.nim`, written by hand, with the constants from the header |
| `csharp` | `Goccia.cs`, written by hand |

These have no `example.json`. A visitor cannot run them with GocciaScript's programs alone: they need the library's package and their own language's compiler. `scripts/library/package-test.sh` runs the C program on each system that the library is released for, and `scripts/library/languages-test.sh` the others on Linux x64 ([Shared Library](../docs/build-system.md#shared-library)).
