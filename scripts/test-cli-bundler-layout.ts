#!/usr/bin/env bun
/** Invocation-wide bundler output planning through the public CLI. */
import {
  existsSync, mkdirSync, readFileSync, readdirSync, realpathSync,
  symlinkSync, writeFileSync,
} from "fs";
import { dirname, join, resolve } from "path";
import { BUNDLER, RUNNER } from "./test-cli/binaries";
import { normalizeLineEndings } from "./test-cli/assertions";
import { clean, mkdtemp } from "./test-cli/tmpdir";
import { spawnSync } from "./test-cli/spawn";

const jsx = 'const createElement = (t, p, ...c) => ({ t, p, c });\nconst el = <div>hello</div>;\n';

function write(path: string, text = "42;\n"): string {
  mkdirSync(dirname(path), { recursive: true });
  writeFileSync(path, text);
  return path;
}

function snapshot(root: string): Record<string, string> {
  const result: Record<string, string> = {};
  for (const entry of readdirSync(root, { withFileTypes: true })) {
    const path = join(root, entry.name);
    if (entry.isDirectory()) {
      for (const [name, bytes] of Object.entries(snapshot(path)))
        result[join(entry.name, name)] = bytes;
    } else if (entry.isFile()) result[entry.name] = readFileSync(path).toString("base64");
    else result[entry.name] = "link";
  }
  return result;
}

export function verifyBundlerLayout(bundler = BUNDLER, runner = RUNNER): void {
  const failures: string[] = [];
  function check(name: string, body: (tmp: string) => void): void {
    const tmp = realpathSync.native(mkdtemp("goccia-bundler-layout-"));
    try {
      body(tmp);
    } catch (error) {
      failures.push(`${name}: ${error instanceof Error ? error.message : error}`);
    } finally {
      clean(tmp);
    }
  }
  function invoke(binary: string, args: string[], input?: string, cwd?: string) {
    const result = spawnSync([resolve(binary), ...args], {
      cwd, stdin: input === undefined ? "ignore" : Buffer.from(input),
      stdout: "pipe", stderr: "pipe", timeout: 60_000,
    });
    const output = normalizeLineEndings(result.stdout.toString() + result.stderr.toString());
    if (result.signalCode) throw new Error(`Process received ${result.signalCode}\n${output}`);
    return { code: result.exitCode, output };
  }
  function succeeds(args: string[], input?: string): string {
    const result = invoke(bundler, args, input);
    if (result.code !== 0) throw new Error(`exit ${result.code}: ${args.join(" ")}\n${result.output}`);
    return result.output;
  }
  function collision(root: string, args: string[], sources: string[], destination: string, input?: string): void {
    const before = JSON.stringify(snapshot(root));
    const result = invoke(bundler, args, input);
    if (result.code === 0 || !result.output.includes("Output collision"))
      throw new Error(`Expected preflight collision refusal, got exit ${result.code}\n${result.output}`);
    for (const text of [...sources, destination])
      if (!result.output.includes(text)) throw new Error(`Diagnostic omits ${text}\n${result.output}`);
    if (JSON.stringify(snapshot(root)) !== before)
      throw new Error(`Collision changed existing files or emitted outputs\n${result.output}`);
    if (result.output.includes("Compiling"))
      throw new Error(`Collision was discovered after compilation started\n${result.output}`);
  }
  function has(path: string): void {
    if (!existsSync(path)) throw new Error(`Missing ${path}`);
  }

  for (const jobs of [1, 4]) {
    for (const extension of ["gbc", "map"]) {
      check(`file destination is another output's parent (${extension}), jobs=${jobs}`, (tmp) => {
        const source = join(tmp, "src");
        write(join(source, "aaa.js"));
        const first = write(join(source, "first.jsx"), jsx);
        const nested = write(join(source, `first.${extension}`, "inner.jsx"), jsx);
        const out = join(tmp, "out");
        write(join(out, "aaa.gbc"), "existing bytecode");
        collision(tmp, [source, `--output=${out}`, "--source-map", `--jobs=${jobs}`],
          [first, nested], join(out, `first.${extension}`));
      });
    }
    check(`same-stem directory collision, jobs=${jobs}`, (tmp) => {
      const source = join(tmp, "src");
      const first = write(join(source, "index.js"));
      const second = write(join(source, "index.ts"));
      write(join(source, "aaa.js")); // Must not write before a later collision.
      const out = join(tmp, "out");
      const destination = write(join(out, "index.gbc"), "existing bytecode");
      write(join(out, "index.map"), "existing map");
      collision(tmp, [source, `--output=${out}`, "--source-map", `--jobs=${jobs}`], [first, second], destination);
    });
    check(`positional files and duplicate paths, jobs=${jobs}`, (tmp) => {
      const first = write(join(tmp, "one", "index.js"));
      const second = write(join(tmp, "two", "index.js"));
      const early = write(join(tmp, "early.js"));
      const out = join(tmp, "out");
      mkdirSync(out);
      const destination = join(out, "index.gbc");
      collision(tmp, [early, first, second, `--output=${out}`, `--jobs=${jobs}`], [first, second], destination);
      collision(tmp, [first, first, `--jobs=${jobs}`], [first], first.replace(/\.js$/, ".gbc"));
    });
    check(`multiple roots and overlapping root/file, jobs=${jobs}`, (tmp) => {
      const left = join(tmp, "left");
      const right = join(tmp, "right");
      const first = write(join(left, "nested", "index.js"));
      const second = write(join(right, "nested", "index.ts"));
      const out = join(tmp, "out");
      mkdirSync(out);
      collision(tmp, [left, right, `--output=${out}`, `--jobs=${jobs}`], [first, second], join(out, "nested", "index.gbc"));
      collision(tmp, [left, first, `--jobs=${jobs}`], [first], first.replace(/\.js$/, ".gbc"));
    });
    check(`multifile expansion collision, jobs=${jobs}`, (tmp) => {
      const source = join(tmp, "src");
      const file = write(join(source, "bundle.js"), "1;\n---\n2;\n");
      const actual = write(join(source, "bundle[part1].ts"));
      const out = join(tmp, "out");
      mkdirSync(out);
      collision(tmp, [file, actual, "--multifile", `--output=${out}`, `--jobs=${jobs}`], [file.replace(/\.js$/, "[part1].js"), actual], join(out, "bundle[part1].gbc"));
    });
    check(`nested directory layout and maps, jobs=${jobs}`, (tmp) => {
      const source = join(tmp, "src");
      write(join(source, "left", "index.jsx"), jsx);
      write(join(source, "right", "deep", "index.jsx"), jsx);
      write(join(source, "right", "deep", "other.jsx"), jsx);
      const out = join(tmp, "out");
      mkdirSync(out);
      succeeds([source, `--output=${out}`, "--source-map", `--jobs=${jobs}`]);
      for (const relative of ["left/index", "right/deep/index", "right/deep/other"]) {
        has(join(out, `${relative}.gbc`));
        const map = JSON.parse(readFileSync(join(out, `${relative}.map`), "utf8"));
        if (map.version !== 3 || !map.mappings || !map.file.endsWith(".gbc") || !map.sources[0].endsWith(".jsx"))
          throw new Error(`Invalid nested map ${relative}: ${JSON.stringify(map)}`);
      }
      if (existsSync(join(out, "index.gbc"))) throw new Error("Directory output was flattened");
    });
    check(`multiple noncolliding roots and explicit file naming, jobs=${jobs}`, (tmp) => {
      const left = join(tmp, "left");
      const right = join(tmp, "right");
      write(join(left, "a", "index.js"));
      write(join(right, "b", "index.js"));
      const explicit = write(join(tmp, "explicit", "nested", "entry.js"));
      const out = join(tmp, "out");
      mkdirSync(out);
      succeeds([left, right, explicit, `--output=${out}`, `--jobs=${jobs}`]);
      for (const file of ["a/index.gbc", "b/index.gbc", "entry.gbc"]) has(join(out, file));
    });
    check(`nested multifile and unchanged companion paths, jobs=${jobs}`, (tmp) => {
      const source = join(tmp, "src");
      write(join(source, "nested", "bundle.js"), "1;\n---\n2;\n");
      const out = join(tmp, "out");
      mkdirSync(out);
      succeeds([source, "--multifile", `--output=${out}`, `--jobs=${jobs}`]);
      succeeds([source, "--multifile", `--jobs=${jobs}`]);
      for (const root of [source, out])
        for (const part of [1, 2]) has(join(root, "nested", `bundle[part${part}].gbc`));
    });
    check(`configured nested output, jobs=${jobs}`, (tmp) => {
      const project = join(tmp, "project");
      const source = join(project, "src");
      write(join(source, "nested", "index.jsx"), jsx);
      write(join(source, "nested", "other.jsx"), jsx);
      const out = join(project, "out");
      mkdirSync(out);
      const config = write(join(project, "goccia.json"), JSON.stringify({ output: "out", "source-map": "" }));
      succeeds([source, `--config=${config}`, `--jobs=${jobs}`]);
      has(join(out, "nested", "index.gbc"));
      has(join(out, "nested", "index.map"));
    });
  }

  function usageError(args: string[], message: string, input?: string, cwd?: string): void {
    const result = invoke(bundler, args, input, cwd);
    if (result.code !== 2 || !result.output.startsWith(`Error: ${message}`))
      throw new Error(`Expected exit 2 with "${message}", got exit ${result.code}\n${result.output}`);
  }

  check("missing output directories are created", (tmp) => {
    const source = write(join(tmp, "a.jsx"), jsx);
    const other = write(join(tmp, "b.js"));
    succeeds([source, `--output=${join(tmp, "file", "deep", "a.gbc")}`, "--source-map"]);
    has(join(tmp, "file", "deep", "a.gbc"));
    has(join(tmp, "file", "deep", "a.map"));
    succeeds([source, `--output=${join(tmp, "one")}/`]);
    has(join(tmp, "one", "a.gbc"));
    succeeds([source, other, `--output=${join(tmp, "two")}/`, "--jobs=2"]);
    for (const name of ["a", "b"]) has(join(tmp, "two", `${name}.gbc`));
    write(join(tmp, "src", "nested", "index.js"));
    succeeds([join(tmp, "src"), `--output=${join(tmp, "tree")}/`]);
    has(join(tmp, "tree", "nested", "index.gbc"));
    succeeds([other, "--multifile", `--output=${join(tmp, "parts")}/`]);
    has(join(tmp, "parts", "b.gbc"));
    succeeds([`--output=${join(tmp, "stdin", "s.gbc")}`], "1;\n");
    has(join(tmp, "stdin", "s.gbc"));
    succeeds(["--multifile", `--output=${join(tmp, "sections")}/`], "1;\n---\n2;\n");
    has(join(tmp, "sections", "_stdin_[part1].gbc"));
    const relative = invoke(bundler, ["b.js", "--output=dist/x.gbc"], undefined, tmp);
    if (relative.code !== 0) throw new Error(`exit ${relative.code}\n${relative.output}`);
    has(join(tmp, "dist", "x.gbc"));
  });
  check("an output directory is only created for a file that compiles", (tmp) => {
    const source = write(join(tmp, "bad.js"), "const = ;\n");
    const result = invoke(bundler, [source, `--output=${join(tmp, "dist", "x.gbc")}`]);
    if (result.code !== 1) throw new Error(`exit ${result.code}\n${result.output}`);
    if (existsSync(join(tmp, "dist"))) throw new Error("A failed compile created its output directory");
  });
  check("an output directory that cannot be created is named", (tmp) => {
    const source = write(join(tmp, "a.js"));
    write(join(tmp, "taken"), "a file");
    const result = invoke(bundler, [source, `--output=${join(tmp, "taken", "x.gbc")}`]);
    if (result.code !== 1 || !result.output.includes(`Cannot create output directory "${join(tmp, "taken")}"`))
      throw new Error(`exit ${result.code}\n${result.output}`);
    const hidden = invoke(bundler, ["a.js", `--output=${join("taken", "x.gbc")}`, "--hide-paths"], undefined, tmp);
    if (hidden.code !== 1 || hidden.output.includes(tmp) || !hidden.output.includes("Cannot create output directory"))
      throw new Error(`exit ${hidden.code}\n${hidden.output}`);
  });
  check("a configured output that cannot be written is named as --hide-paths says", (tmp) => {
    write(join(tmp, "a.js"));
    write(join(tmp, "taken"), "a file");
    write(join(tmp, "goccia.json"), JSON.stringify({ output: "taken/x.gbc" }));
    const shown = invoke(bundler, ["a.js"], undefined, tmp);
    if (shown.code !== 1 || !shown.output.includes(`Refusing to write "${join(tmp, "taken", "x.gbc")}"`))
      throw new Error(`exit ${shown.code}\n${shown.output}`);
    const hidden = invoke(bundler, ["a.js", "--hide-paths"], undefined, tmp);
    if (hidden.code !== 1 || hidden.output.includes(tmp) || !hidden.output.includes('Refusing to write "taken/x.gbc": '))
      throw new Error(`exit ${hidden.code}\n${hidden.output}`);
    write(join(tmp, "b.jsx"), jsx);
    write(join(tmp, "goccia.json"), JSON.stringify({ output: "b.gbc", "source-map": "missing/b.map" }));
    const map = invoke(bundler, ["b.jsx", "--hide-paths"], undefined, tmp);
    if (map.code !== 1 || !map.output.includes('Cannot write "missing/b.map": the directory "missing" does not exist'))
      throw new Error(`exit ${map.code}\n${map.output}`);
  });
  check("output that names no usable destination is a usage error", (tmp) => {
    const first = write(join(tmp, "a.js"));
    const second = write(join(tmp, "b.js"));
    const out = join(tmp, "out");
    usageError([first, second, `--output=${out}`], "--output must be a directory when compiling multiple files.");
    usageError([first, "--multifile", `--output=${out}`], "--output=<file> cannot be combined with --multifile");
    usageError(["--multifile", `--output=${out}`], "--output=<file> cannot be combined with --multifile", "1;\n");
    for (const mixed of [[first, "-"], ["-", first]])
      usageError([...mixed, "--multifile", `--output=${out}/`], "stdin is supported only as the sole input.", "1;\n");
    usageError([`--output=${out}/`], "--output must be a file when compiling from stdin.", "1;\n");
    if (existsSync(out)) throw new Error("A usage error created the output");
  });
  check("configured output creates its directory inside its root only", (tmp) => {
    const project = join(tmp, "project");
    const source = write(join(project, "src", "input.js"));
    const config = write(join(project, "goccia.json"), JSON.stringify({ output: "dist/js/" }));
    succeeds([source, `--config=${config}`]);
    has(join(project, "dist", "js", "input.gbc"));
    for (const output of ["../outside/x.gbc", "../outside/"]) {
      writeFileSync(config, JSON.stringify({ output }));
      const result = invoke(bundler, [source, `--config=${config}`]);
      if (result.code !== 1 || !result.output.includes("inside its own directory"))
        throw new Error(`${output}: exit ${result.code}\n${result.output}`);
      if (existsSync(join(tmp, "outside"))) throw new Error(`${output} created a directory outside the config's`);
    }
  });

  check("output and source map share a destination", (tmp) => {
    const input = write(join(tmp, "input.jsx"), jsx);
    const out = write(join(tmp, "result.gbc"), "keep me");
    collision(tmp, [input, `--output=${out}`, `--source-map=${out}`], [input, "bytecode", "source map"], out);
    const map = write(join(tmp, "result.map"), "keep map");
    collision(tmp, [input, `--output=${map}`, "--source-map"], [input], map);
  });
  check("explicit shared source map", (tmp) => {
    const first = write(join(tmp, "first.jsx"), jsx);
    const second = write(join(tmp, "second.jsx"), jsx);
    const map = write(join(tmp, "result.map"), "keep map");
    collision(tmp, [first, second, `--source-map=${map}`], [first, second], map);
  });
  check("stdin multifile planning and naming", (tmp) => {
    const out = join(tmp, "out");
    mkdirSync(out);
    succeeds(["--multifile", `--output=${out}`], "1;\n---\n2;\n");
    has(join(out, "_stdin_[part1].gbc"));
    has(join(out, "_stdin_[part2].gbc"));
  });
  check("relocated module tree retains companion resolution", (tmp) => {
    const source = join(tmp, "src");
    write(join(source, "nested", "value.mjs"), "export const value = 42;\n");
    write(join(source, "entry.mjs"), 'import { value } from "./nested/value.mjs"; console.log("LAYOUT:" + value);\n');
    const out = join(tmp, "out");
    mkdirSync(out);
    succeeds([source, `--output=${out}`]);
    clean(source);
    const result = invoke(runner, [join(out, "entry.gbc"), "--prefer-bytecode"]);
    if (result.code !== 0 || !result.output.split("\n").includes("LAYOUT:42"))
      throw new Error(`Relocated companions failed\n${result.output}`);
  });
  check("configured output outside its root is rejected", (tmp) => {
    const project = join(tmp, "project");
    const source = write(join(project, "src", "nested", "input.js"));
    const out = join(tmp, "outside");
    mkdirSync(out);
    const config = write(join(project, "goccia.json"), JSON.stringify({ output: "../outside" }));
    const before = JSON.stringify(snapshot(tmp));
    const result = invoke(bundler, [source, `--config=${config}`]);
    if (result.code === 0 || !result.output.includes("inside its own directory") || JSON.stringify(snapshot(tmp)) !== before)
      throw new Error(`Config confinement failed\n${result.output}`);
  });
  if (process.platform !== "win32") {
    check("canonical aliases collide before writing", (tmp) => {
      const source = join(tmp, "src");
      const first = write(join(source, "first", "index.js"));
      const second = write(join(source, "second", "index.js"));
      const out = join(tmp, "out");
      mkdirSync(join(out, "first"), { recursive: true });
      symlinkSync(join(out, "first"), join(out, "second"), "dir");
      collision(tmp, [source, `--output=${out}`], [first, second], join(out, "second", "index.gbc"));
    });
    check("configured nested symlink cannot create outside parents", (tmp) => {
      const project = join(tmp, "project");
      const source = join(project, "src");
      write(join(source, "nested", "deep", "input.js"));
      const out = join(project, "out");
      const outside = join(tmp, "outside");
      mkdirSync(out);
      mkdirSync(outside);
      write(join(outside, "sentinel"), "keep");
      symlinkSync(outside, join(out, "nested"), "dir");
      const config = write(join(project, "goccia.json"), JSON.stringify({ output: "out" }));
      const before = JSON.stringify(snapshot(tmp));
      const result = invoke(bundler, [source, `--config=${config}`]);
      if (result.code === 0 || !result.output.includes("Refusing to write") || JSON.stringify(snapshot(tmp)) !== before)
        throw new Error(`Nested config link was not refused without changes\n${result.output}`);
    });
    check("configured nested map symlink preserves victim", (tmp) => {
      const project = join(tmp, "project");
      const source = join(project, "src");
      write(join(source, "nested", "input.jsx"), jsx);
      const out = join(project, "out");
      mkdirSync(join(out, "nested"), { recursive: true });
      const victim = write(join(tmp, "victim"), "keep");
      symlinkSync(victim, join(out, "nested", "input.map"));
      const config = write(join(project, "goccia.json"), JSON.stringify({ output: "out", "source-map": "" }));
      const result = invoke(bundler, [source, `--config=${config}`]);
      if (result.code === 0 || readFileSync(victim, "utf8") !== "keep")
        throw new Error(`Map symlink write was not refused or changed its target\n${result.output}`);
    });
  }
  if (failures.length) throw new Error(failures.join("\n\n"));
}

if (import.meta.main) {
  verifyBundlerLayout(process.argv[2] ?? BUNDLER, process.argv[3] ?? RUNNER);
  console.log("Bundler output layout checks passed");
}
