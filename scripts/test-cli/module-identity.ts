import assert from "node:assert/strict";
import { existsSync, linkSync, mkdirSync, readFileSync, renameSync, symlinkSync, writeFileSync } from "node:fs";
import { join, resolve } from "node:path";
import { BUNDLER, RUNNER, TESTRUNNER } from "./binaries";
import { clean, mkdtemp } from "./tmpdir";
import { spawnSync } from "./spawn";

export function verifyModuleIdentity() {
  console.log("Filesystem module aliases share a module record...");
  const tmp = mkdtemp("goccia-module-identity-");
  const project = join(tmp, "project");
  const real = join(project, "real");
  const directoryLink = process.platform === "win32" ? "junction" : "dir";

  function write(path: string, lines: string[]) {
    writeFileSync(join(project, path), lines.join("\n") + "\n");
  }

  function run(binary: string, ...args: string[]) {
    const proc = spawnSync([resolve(binary), ...args], { cwd: project, stdout: "pipe", stderr: "pipe" });
    const output = `${proc.stdout}${proc.stderr}`.replaceAll("\r\n", "\n");
    assert.equal(proc.exitCode, 0, `${binary} ${args.join(" ")}\n${output}`);
    return output;
  }

  try {
    mkdirSync(join(real, "inner"), { recursive: true });
    mkdirSync(join(project, "node_modules"));
    symlinkSync(real, join(project, "linked"), directoryLink);
    symlinkSync(real, join(project, "node_modules", "identity-package"), directoryLink);
    write("real/package.json", ['{"type":"module","exports":"./dep.mjs"}']);
    write("import-map.json", ['{"imports":{"mapped":"./linked/dep.mjs"}}']);
    write("real/dep.mjs", [
      "export const identity = {};",
      'console.log("dependency evaluated");',
    ]);
    write("real/data.json", ['{"answer":42}']);
    write("real/invalid.mjs", ["export const = ;"]);

    write("main.mjs", [
      'import * as direct from "./real/dep.mjs";',
      'import * as linked from "./linked/dep.mjs";',
      'import * as dotted from "./real//./inner/../dep.mjs";',
      'import * as mapped from "mapped";',
      'import * as pkg from "identity-package";',
      'import data from "./real/data.json";',
      'import linkedData from "./linked/data.json";',
      'import typed from "./real/data.json" with { type: "json" };',
      'import linkedTyped from "./linked/data.json" with { type: "json" };',
      'const dynamic = await import("./linked/dep.mjs");',
      'const deferred = await import.defer("./real/dep.mjs");',
      'const linkedDeferred = await import.defer("./linked/dep.mjs");',
      'const source = await import.source("./real/dep.mjs");',
      'const linkedSource = await import.source("./linked/dep.mjs");',
      'const parseError = (path) => import(path).catch(error => error);',
      'const firstError = await parseError("./real/invalid.mjs");',
      'const linkedError = await parseError("./linked/invalid.mjs");',
      'console.log("module records match:", [linked, dotted, mapped, pkg, dynamic].every(ns => ns === direct));',
      'console.log("typed records match:", data === linkedData && typed === linkedTyped && data !== typed);',
      'console.log("phase records match:", source === linkedSource && deferred === linkedDeferred);',
      'console.log("failed records match:", firstError instanceof SyntaxError && firstError === linkedError);',
    ]);
    const output = run(
      RUNNER, "main.mjs", "--allow-read=.", "--allow-import=node_modules",
      "--import-map=import-map.json", "--experimental-js-module-source",
    );
    for (const label of ["module", "typed", "phase", "failed"]) {
      assert.ok(output.includes(`${label} records match: true\n`), output);
    }
    assert.equal(output.match(/^dependency evaluated$/gm)?.length, 1, output);

    const caseInsensitive = existsSync(join(real, "DEP.mjs"));
    if (!caseInsensitive) write("real/DEP.mjs", ["export const identity = {};"]);
    write("case.mjs", [
      'import * as upper from "./real/DEP.mjs";',
      'import * as lower from "./real/dep.mjs";',
      'console.log("case aliases match:", upper === lower);',
    ]);
    assert.ok(run(RUNNER, "case.mjs").includes(`case aliases match: ${caseInsensitive}\n`));

    // Names that differ only in non-ASCII case reach one record on a case-insensitive volume, as ASCII ones do.
    write("real/\u00c4rger.mjs", ['console.log("non-ASCII case evaluated");', "export const identity = {};"]);
    const unicodeCaseInsensitive = existsSync(join(real, "\u00e4rger.mjs"));
    write("unicode-case.mjs", [
      'import * as upper from "./real/\u00c4rger.mjs";',
      `import * as lower from "./real/${unicodeCaseInsensitive ? "\u00e4" : "\u00c4"}rger.mjs";`,
      'console.log("non-ASCII case aliases match:", upper === lower);',
    ]);
    const unicodeCaseOutput = run(RUNNER, "unicode-case.mjs");
    assert.ok(unicodeCaseOutput.includes("non-ASCII case aliases match: true\n"), unicodeCaseOutput);
    assert.equal(unicodeCaseOutput.match(/^non-ASCII case evaluated$/gm)?.length, 1, unicodeCaseOutput);

    // A hard link is a second name of one file, and no real path joins the two. The loader takes two names for one
    // record only when they differ in ASCII case alone and the host says they are one file (#3016): a case-only
    // hard link on a case-sensitive volume shares the record, while a hard link of another name, or one whose
    // names differ in non-ASCII case, loads a record of its own. A volume that refuses hard links skips the check.
    write("real/hard.mjs", ['console.log("hard link evaluated");', "export const identity = {};"]);
    write("real/\u00d6l.mjs", ['console.log("non-ASCII hard link evaluated");', "export const identity = {};"]);
    let hardLinked = false;
    try {
      linkSync(join(real, "hard.mjs"), join(real, "other-name.mjs"));
      hardLinked = true;
    } catch {
      // hard links unavailable here
    }
    if (hardLinked) {
      // Each spelling is linked only where the volume does not already take it for the other.
      const caseSensitive = !existsSync(join(real, "HARD.mjs"));
      const accentFolded = existsSync(join(real, "\u00f6l.mjs"));
      if (caseSensitive) linkSync(join(real, "hard.mjs"), join(real, "HARD.mjs"));
      if (!accentFolded) linkSync(join(real, "\u00d6l.mjs"), join(real, "\u00f6l.mjs"));
      write("hard-links.mjs", [
        'import * as lower from "./real/hard.mjs";',
        'import * as upper from "./real/HARD.mjs";',
        'import * as other from "./real/other-name.mjs";',
        'import * as accented from "./real/\u00d6l.mjs";',
        'import * as accentedLower from "./real/\u00f6l.mjs";',
        'console.log("hard link case aliases match:", upper === lower);',
        'console.log("hard link of another name matches:", other === lower);',
        'console.log("non-ASCII case hard links match:", accented === accentedLower);',
      ]);
      const hardOutput = run(RUNNER, "hard-links.mjs");
      assert.ok(hardOutput.includes("hard link case aliases match: true\n"), hardOutput);
      assert.ok(hardOutput.includes("hard link of another name matches: false\n"), hardOutput);
      assert.equal(hardOutput.match(/^hard link evaluated$/gm)?.length, 2, hardOutput);
      // Where the volume folds the accented letter the two spellings are one name of one file; where it does not they
      // are two hard links, which the loader's ASCII-only case judgement keeps apart.
      assert.ok(hardOutput.includes(`non-ASCII case hard links match: ${accentFolded}\n`), hardOutput);
      assert.equal(hardOutput.match(/^non-ASCII hard link evaluated$/gm)?.length, accentFolded ? 1 : 2, hardOutput);
    }

    // import.meta names the real file, whichever spelling loaded the module first, and resolves from its directory.
    write("real/meta.mjs", [
      "export const url = import.meta.url;",
      'export const resolved = import.meta.resolve("./sibling.mjs");',
    ]);
    const metaOf = (first: string, second: string) => {
      write("meta-order.mjs", [
        `import * as first from "./${first}/meta.mjs";`,
        `import * as second from "./${second}/meta.mjs";`,
        'console.log("meta:", first === second, first.url, first.resolved);',
      ]);
      const line = run(RUNNER, "meta-order.mjs").split("\n").find(text => text.startsWith("meta: "));
      assert.ok(line, `no import.meta line for ${first} then ${second}`);
      return line;
    };
    const linkFirst = metaOf("linked", "real");
    assert.equal(linkFirst, metaOf("real", "linked"));
    const [, sameRecord, metaUrl, metaResolved] = linkFirst.split(" ");
    assert.equal(sameRecord, "true", linkFirst);
    assert.match(metaUrl, /^file:\/\/.*\/real\/meta\.mjs$/, linkFirst);
    assert.equal(metaResolved, metaUrl.replace(/meta\.mjs$/, "sibling.mjs"), linkFirst);

    // A vi.mock specifier resolves from the test file's real path, as its imports do, so the mock applies whichever
    // name the file is run under (#3766). An error of the factory still shows the name the run was given.
    write("real/mocked.mjs", ["export const v = 1;"]);
    write("real/importer.mjs", ['export { v as w } from "./mocked.mjs";']);
    const mockTest = (path: string, mocked: string, importer: string, expected: number, ...calls: string[]) =>
      write(path, [
        'import { vi } from "vitest";',
        `import { v } from "${mocked}";`,
        `import { w } from "${importer}";`,
        ...calls,
        `test("mock", () => { expect([v, w]).toEqual([${expected}, ${expected}]); });`,
      ]);
    mockTest("real/mock.test.js", "./mocked.mjs", "./importer.mjs", 2, 'vi.mock("./mocked.mjs", () => ({ v: 2 }));');
    for (const name of ["real", "linked"]) run(TESTRUNNER, "-P", "--no-progress", `${name}/mock.test.js`);
    // the mocked module is matched by its file, whichever name the call and the importers use, and the last call wins
    mockTest("mock-by-link.test.js", "./real/mocked.mjs", "./real/importer.mjs", 2,
      'vi.mock("./linked/mocked.mjs", () => ({ v: 2 }));');
    mockTest("mock-of-link.test.js", "./linked/mocked.mjs", "./real/importer.mjs", 2,
      'vi.mock("./linked/mocked.mjs", () => ({ v: 3 }));', 'vi.mock("./real/mocked.mjs", () => ({ v: 2 }));');
    mockTest("unmock-by-link.test.js", "./linked/mocked.mjs", "./real/importer.mjs", 1,
      'vi.mock("./real/mocked.mjs", () => ({ v: 2 }));', 'vi.unmock("./linked/mocked.mjs");');
    for (const name of ["mock-by-link", "mock-of-link", "unmock-by-link"])
      run(TESTRUNNER, "-P", "--no-progress", `${name}.test.js`);
    // every name reaches one record, whose factory runs once
    write("mock-once.test.js", [
      'import { vi } from "vitest";',
      'import * as direct from "./real/mocked.mjs";',
      'import * as linked from "./linked/mocked.mjs";',
      'vi.mock("./linked/mocked.mjs", () => ({ v: (globalThis.factoryRuns = (globalThis.factoryRuns ?? 0) + 1) }));',
      'test("mock", async () => {',
      "  expect(direct === linked && direct === (await import(\"./linked/mocked.mjs\"))).toBe(true);",
      "  expect([direct.v, globalThis.factoryRuns]).toEqual([1, 1]);",
      "});",
    ]);
    run(TESTRUNNER, "-P", "--no-progress", "mock-once.test.js");
    // A specifier in vi.mock and vi.unmock resolves as it does in an import: by a package, an import map, an alias of a
    // name or of a prefix (#3789). A mock is there to replace a file, so none warns that it shadows one (#3714).
    write("mocked-map.json", ['{"imports":{"mapped":"./linked/mocked.mjs"}}']);
    mkdirSync(join(project, "node_modules", "mock-package"));
    write("node_modules/mock-package/package.json", ['{"type":"module","exports":"./index.js"}']);
    write("node_modules/mock-package/index.js", ["export const v = 1;"]);
    write("package-importer.mjs", ['export { v as w } from "mock-package";']);
    const named: [string, string, string, string, string[]][] = [
      ["package", "mock-package", "./node_modules/mock-package/index.js", "./package-importer.mjs",
        ["--allow-import=node_modules"]],
      ["map", "mapped", "./real/mocked.mjs", "./real/importer.mjs", ["--import-map=mocked-map.json"]],
      ["alias", "named", "./real/mocked.mjs", "./real/importer.mjs", ["--alias", "named=./real/mocked.mjs"]],
      ["prefix", "@/mocked.mjs", "./real/mocked.mjs", "./real/importer.mjs", ["--alias", "@/=./linked/"]],
    ];
    for (const [name, specifier, file, importer, options] of named) {
      const mocks = (path: string, mock: string, value: number) => `vi.mock("${path}", () => ({ v: ${value} }));${mock}`;
      mockTest(`mock-${name}.test.js`, specifier, importer, 2, mocks(specifier, "", 2));
      mockTest(`mock-${name}-file.test.js`, specifier, importer, 2, mocks(file, mocks(specifier, "", 2), 3));
      mockTest(`unmock-${name}.test.js`, specifier, importer, 1, mocks(file, `vi.unmock("${specifier}");`, 2));
      mockTest(`unmock-${name}-file.test.js`, specifier, importer, 1, mocks(specifier, `vi.unmock("${file}");`, 2));
      const output = run(TESTRUNNER, "-P", "--no-progress", ...options, `mock-${name}.test.js`,
        `mock-${name}-file.test.js`, `unmock-${name}.test.js`, `unmock-${name}-file.test.js`);
      assert.ok(!output.includes("shadows module"), output);
    }
    // a mock that names nothing fails only an import of it, and is still told apart as a nested call; a load error names
    // a module as its import does, never as only a mock does nor, for a virtual module at a file's address, by its path
    write("mock-unresolved.test.js", [
      'import { vi } from "vitest";',
      'import { v } from "./real/mocked.mjs";',
      ...["no-such-package", "./no-such-file.mjs"].map((path) => `vi.mock("${path}", () => ({ v: 2 }));`),
      'vi.unmock("named");',
      'test("mock", async () => {',
      '  vi.mock("./no-such-nested.mjs", () => ({ v: 2 }));',
      "  expect(v).toBe(1);",
      '  await expect(import("./no-such-file.mjs")).rejects.toThrow(\'Module not found: "./no-such-file.mjs"\');',
      '  await expect(import("./real/data.json", { with: { type: "json" } })).rejects.toThrow(\'"./real/data.json"\');',
      '  await expect(import("no-such-package")).rejects.toThrow(\'bare module specifier "no-such-package"\');',
      '  await expect(import("./real/invalid.json", { with: { type: "json" } })).rejects.toThrow(\'"./real/invalid.json"\');',
      "});",
    ]);
    write("real/invalid.json", ["{"]);
    const unresolved = run(TESTRUNNER, "-P", "--no-progress", "--alias", "named=./real/invalid.json",
      "--module", "./real/data.json=not JSON", "mock-unresolved.test.js");
    assert.ok(unresolved.includes('A vi.mock("./no-such-nested.mjs") call'), unresolved);
    // a factory's import() and import.meta resolve from the test file's real path, for a module at any address (#3790)
    // whether a file of the same name is beside the mocked module or not
    for (const path of ["real/beside.mjs", "real/inner/beside.mjs"])
      write(path, ["export const beside = import.meta.url;"]);
    for (const path of ["real/only.mjs", "real/inner/factory.mjs"]) write(path, ["export {};"]);
    const factories: [string, string][] = [["virtual", "virtual:factory"], ["file", "./inner/factory.mjs"]];
    for (const [name, specifier] of factories) {
      write(`real/mock-factory-${name}.test.js`, [
        'import { vi } from "vitest";',
        `import { load, only, resolved, url } from "${specifier}";`,
        `vi.mock("${specifier}", () => ({ load: () => import("./beside.mjs"), only: () => import("./only.mjs"),`,
        '  resolved: import.meta.resolve("./beside.mjs"), url: import.meta.url }));',
        'test("mock", async () => {',
        "  expect([(await load()).beside, url]).toEqual([resolved, import.meta.url]);",
        '  expect(resolved).toBe(import.meta.resolve("./beside.mjs"));',
        '  expect(await only()).toBe(await import("./only.mjs"));',
        "});",
      ]);
      for (const directory of ["real", "linked"])
        run(TESTRUNNER, "-P", "--no-progress", "--module", "virtual:factory=export {};",
          `${directory}/mock-factory-${name}.test.js`);
    }
    // two files whose names differ only in case are two modules, where the volume keeps such names apart
    write("real/twin.mjs", ["export const v = 1;"]);
    if (!existsSync(join(real, "TWIN.mjs"))) {
      write("real/TWIN.mjs", ["export const v = 1;"]);
      for (const mocked of ["./real/twin.mjs", "./linked/twin.mjs"]) {
        write("mock-twin.test.js", [
          'import { vi } from "vitest";',
          'import { v as lower } from "./real/twin.mjs";',
          'import { v as upper } from "./real/TWIN.mjs";',
          'import { v as upperLinked } from "./linked/TWIN.mjs";',
          `vi.mock("${mocked}", () => ({ v: 2 }));`,
          'test("mock", () => { expect([lower, upper, upperLinked]).toEqual([2, 1, 1]); });',
        ]);
        run(TESTRUNNER, "-P", "--no-progress", "mock-twin.test.js");
      }
    }
    // a hard link whose name differs only in case shares the record, and so the mock
    if (hardLinked) {
      mockTest("mock-hard.test.js", "./real/hard.mjs", "./hard-importer.mjs", 2,
        'vi.mock("./real/hard.mjs", () => ({ v: 3 }));', 'vi.mock("./linked/HARD.mjs", () => ({ v: 2 }));');
      write("hard-importer.mjs", ['export { v as w } from "./real/HARD.mjs";']);
      write("unmock-hard.test.js", [
        'import { vi } from "vitest";',
        'import * as hard from "./real/hard.mjs";',
        'vi.mock("./real/hard.mjs", () => ({ v: 2 }));',
        'vi.unmock("./real/HARD.mjs");',
        'test("mock", () => { expect(Object.keys(hard)).toEqual(["identity"]); });',
      ]);
      for (const name of ["mock-hard", "unmock-hard"]) run(TESTRUNNER, "-P", "--no-progress", `${name}.test.js`);
    }
    write("real/mock-throws.test.js", [
      'import { vi } from "vitest";',
      'import { v } from "./mocked.mjs";',
      'vi.mock("./mocked.mjs", () => ({ v: (() => { throw new Error("factory"); })() }));',
      'test("mock", () => { expect(v).toBe(2); });',
    ]);
    const mockThrows = spawnSync([resolve(TESTRUNNER), "-P", "--no-progress", "linked/mock-throws.test.js"],
      { cwd: project, stdout: "pipe", stderr: "pipe" });
    const mockThrowsOutput = `${mockThrows.stdout}${mockThrows.stderr}`.replaceAll("\r\n", "\n");
    assert.equal(mockThrows.exitCode, 1, mockThrowsOutput);
    assert.match(mockThrowsOutput, /^ {2}--> linked[\\/]mock-throws\.test\.js:3:\d+$/m, mockThrowsOutput);

    if (process.platform !== "win32") {
      write("real/relative.mjs", [
        'export { identity } from "./dep.mjs";',
        'export const load = () => import("./dep.mjs");',
      ]);
      symlinkSync(join(real, "relative.mjs"), join(project, "file-link.mjs"));
      write("file-main.mjs", [
        'import * as alias from "./file-link.mjs";',
        'import * as direct from "./real/relative.mjs";',
        'console.log("file aliases match:", alias === direct && (await alias.load()).identity === direct.identity);',
      ]);
      assert.ok(run(RUNNER, "file-main.mjs").includes("file aliases match: true\n"));

      // A symlinked file resolves its imports, import.meta and its Script entry's imports from the real file's
      // directory, as Node does: each directory has its own sib.mjs.
      mkdirSync(join(project, "fa"));
      mkdirSync(join(project, "fb"));
      write("fa/sib.mjs", ['export const who = "link directory";']);
      write("fb/sib.mjs", ['export const who = "real directory";']);
      write("fb/lib.mjs", [
        'import { who } from "./sib.mjs";',
        'const dynamic = await import("./sib.mjs");',
        'const realm = await new ShadowRealm().importValue("./sib.mjs", "who");',
        'console.log("lib imports:", who, "|", dynamic.who, "|", realm);',
        'console.log("lib meta:", import.meta.url, import.meta.resolve("./sib.mjs"));',
      ]);
      symlinkSync(join(project, "fb", "lib.mjs"), join(project, "fa", "lib.mjs"));
      write("lib-main.mjs", ['import "./fa/lib.mjs";']);
      write("virtual-lib-main.mjs", ['import "./fa/vlib.mjs";']);
      const libOutput = run(RUNNER, "lib-main.mjs", "--unsafe-shadowrealm", "--allow-read=.");
      assert.ok(libOutput.includes("lib imports: real directory | real directory | real directory\n"), libOutput);
      assert.match(libOutput, /^lib meta: file:\/\/\S*\/fb\/lib\.mjs file:\/\/\S*\/fb\/sib\.mjs$/m, libOutput);

      // So does a symlinked test file's vi.mock: it mocks the module beside the real file.
      mockTest("fb/mock.test.js", "./sib-mock.mjs", "./sib-importer.mjs", 2,
        'vi.mock("./sib-mock.mjs", () => ({ v: 2 }));');
      for (const dir of ["fa", "fb"]) write(`${dir}/sib-mock.mjs`, ["export const v = 1;"]);
      write("fb/sib-importer.mjs", ['export { v as w } from "./sib-mock.mjs";']);
      symlinkSync(join(project, "fb", "mock.test.js"), join(project, "fa", "mock.test.js"));
      run(TESTRUNNER, "-P", "--no-progress", "--allow-read=.", "fa/mock.test.js");

      // Stack traces and diagnostics name a module reached through a symlink by its real file, as import.meta does
      // and as Node does, whichever spelling loaded it first; the entry keeps the name it was run under.
      write("fb/throws.mjs", [
        'export const stack = () => new Error("from the real file").stack;',
        'export const boom = () => { throw new TypeError("thrown in the real file"); };',
      ]);
      symlinkSync(join(project, "fb", "throws.mjs"), join(project, "fa", "throws.mjs"));
      write("fb/broken.mjs", ["export const = ;"]);
      symlinkSync(join(project, "fb", "broken.mjs"), join(project, "fa", "broken.mjs"));
      write("throws-main.mjs", [
        'import { stack, boom } from "./fa/throws.mjs";',
        'import * as again from "./fb/throws.mjs";',
        "console.log(stack());",
        'console.log("stack again:", again.stack().split("\\n")[1]);',
        "boom();",
      ]);
      symlinkSync(join(project, "throws-main.mjs"), join(project, "fa", "throws-main-link.mjs"));
      write("broken-main.mjs", ['import "./fa/broken.mjs";']);
      const failing = (...args: string[]) => {
        const proc = spawnSync([resolve(RUNNER), ...args], { cwd: project, stdout: "pipe", stderr: "pipe" });
        const output = `${proc.stdout}${proc.stderr}`.replaceAll("\r\n", "\n");
        assert.equal(proc.exitCode, 1, `${args.join(" ")}\n${output}`);
        return output;
      };
      const throwsOutput = failing("throws-main.mjs");
      assert.match(throwsOutput, /^ {4}at stack \(\S*\/fb\/throws\.mjs:1:\d+\)$/m, throwsOutput);
      assert.match(throwsOutput, /^stack again: {5}at stack \(\S*\/fb\/throws\.mjs:1:\d+\)$/m, throwsOutput);
      assert.match(throwsOutput, /^ {2}--> \S*\/fb\/throws\.mjs:2:\d+$/m, throwsOutput);
      assert.ok(throwsOutput.includes('throw new TypeError("thrown in the real file")'), throwsOutput);
      assert.ok(!/\/fa\/throws\.mjs/.test(throwsOutput), throwsOutput);
      const throwsJson = JSON.parse(failing("throws-main.mjs", "--output=json"));
      assert.match(throwsJson.error.fileName, /\/fb\/throws\.mjs$/, JSON.stringify(throwsJson.error));
      const brokenOutput = failing("broken-main.mjs");
      assert.match(brokenOutput, /^ {2}--> \S*\/fb\/broken\.mjs:1:\d+$/m, brokenOutput);
      assert.ok(!/\/fa\/broken\.mjs/.test(brokenOutput), brokenOutput);
      // A virtual module at the real path takes that name: the file reached through the link keeps its own, so its
      // error still has its code frame and never shows the virtual module's.
      write("fb/claimed.mjs", ['export const boom = () => { throw new TypeError("thrown by the linked file"); };']);
      symlinkSync(join(project, "fb", "claimed.mjs"), join(project, "fa", "claimed.mjs"));
      write("claimed-main.mjs", [
        'import * as virtual from "./fb/claimed.mjs";',
        'import { boom } from "./fa/claimed.mjs";',
        'console.log("virtual:", virtual.kind);',
        "boom();",
      ]);
      const claimedOutput = failing(
        "claimed-main.mjs", "--module", `${join(project, "fb", "claimed.mjs")}=export const kind = "virtual";`,
      );
      assert.ok(claimedOutput.includes("virtual: virtual\n"), claimedOutput);
      assert.match(claimedOutput, /^ {2}--> \S*\/fa\/claimed\.mjs:1:\d+$/m, claimedOutput);
      assert.ok(claimedOutput.includes('throw new TypeError("thrown by the linked file")'), claimedOutput);
      const entryOutput = failing("fa/throws-main-link.mjs", "--allow-read=.");
      assert.match(entryOutput, /^ {4}at <module> \(\S*\/fa\/throws-main-link\.mjs:3:\d+\)$/m, entryOutput);

      // A virtual module whose address is a symlink to another file resolves all three from its own address.
      write("fb/vsib.mjs", ['export const who = "disk target";']);
      write("fb/vlib.mjs", ['export const who = "disk module";']);
      symlinkSync(join(project, "fb", "vlib.mjs"), join(project, "fa", "vlib.mjs"));
      const virtualLib = join(project, "fa", "vlib.mjs");
      const virtualOutput = run(
        RUNNER, "virtual-lib-main.mjs", "--unsafe-shadowrealm",
        "--module", `${virtualLib}=${[
          'import { who } from "./vsib.mjs";',
          'const dynamic = await import("./vsib.mjs");',
          'const realm = await new ShadowRealm().importValue("./vsib.mjs", "who");',
          'console.log("virtual imports:", who, "|", dynamic.who, "|", realm);',
        ].join(" ")}`,
        "--module", `${join(project, "fa", "vsib.mjs")}=export const who = "configured";`,
      );
      assert.ok(virtualOutput.includes("virtual imports: configured | configured | configured\n"), virtualOutput);

      // importValue resolves from its caller's own record, even when the ShadowRealm holds a virtual module
      // registered under the caller's path.
      write("fb/who.mjs", ['export const who = "real directory";']);
      write("fa/who.mjs", ['export const who = "link directory";']);
      write("fb/realm-entry.mjs", [
        "const realm = new ShadowRealm();",
        `const preloaded = await realm.importValue(${JSON.stringify(join(project, "fa", "realm-entry.mjs"))}, "kind");`,
        'const who = await realm.importValue("./who.mjs", "who");',
        'console.log("realm caller:", preloaded, "|", who);',
      ]);
      symlinkSync(join(project, "fb", "realm-entry.mjs"), join(project, "fa", "realm-entry.mjs"));
      const realmOutput = run(
        RUNNER, "fa/realm-entry.mjs", "--unsafe-shadowrealm", "--allow-read=.",
        "--module", `${join(project, "fa", "realm-entry.mjs")}=export const kind = "virtual";`,
      );
      assert.ok(realmOutput.includes("realm caller: virtual | real directory\n"), realmOutput);

      write("fb/script.js", [
        'import { who } from "./sib.mjs";',
        'console.log("script static:", who);',
        'import("./sib.mjs").then(m => console.log("script dynamic:", m.who));',
      ]);
      symlinkSync(join(project, "fb", "script.js"), join(project, "fa", "script.js"));
      const scriptOutput = run(RUNNER, "fa/script.js", "--source-type=script", "--allow-read=.");
      assert.ok(scriptOutput.includes("script static: real directory\n"), scriptOutput);
      assert.ok(scriptOutput.includes("script dynamic: real directory\n"), scriptOutput);

      // A Script compiled to bytecode whose source is gone resolves from the real bytecode file's directory.
      run(BUNDLER, "fb/script.js", "--source-type=script");
      renameSync(join(project, "fb", "script.gbc"), join(project, "fb", "standalone.gbc"));
      symlinkSync(join(project, "fb", "standalone.gbc"), join(project, "fa", "standalone.gbc"));
      const standaloneOutput = run(RUNNER, "fa/standalone.gbc", "--allow-read=.");
      assert.ok(standaloneOutput.includes("script static: real directory\n"), standaloneOutput);
      assert.ok(standaloneOutput.includes("script dynamic: real directory\n"), standaloneOutput);

      write("real/asset.payload", ['{"answer":42}']);
      for (const alias of ["asset.json", "asset-alias.json", "asset.txt"]) {
        symlinkSync(join(real, "asset.payload"), join(project, alias));
      }
      write("asset-main.mjs", [
        'import * as json from "./asset.json";',
        'import * as alias from "./asset-alias.json";',
        'import text from "./asset.txt";',
        'console.log("asset aliases match:", json === alias && json.answer === 42 && JSON.parse(text).answer === 42);',
      ]);
      const assetOutput = run(RUNNER, "asset-main.mjs");
      assert.ok(assetOutput.includes("asset aliases match: true\n"), assetOutput);

      run(BUNDLER, "file-link.mjs");
      write("artifact-main.mjs", [
        'import * as compiled from "./file-link.gbc";',
        'import * as direct from "./real/relative.mjs";',
        'console.log("artifact and source match:", compiled === direct && (await compiled.load()).identity === direct.identity);',
      ]);
      const artifactOutput = run(RUNNER, "artifact-main.mjs");
      assert.ok(artifactOutput.includes("artifact and source match: true\n"), artifactOutput);

      write("real/artifact-self.mjs", [
        'import "./artifact-self.mjs";',
        'console.log("file-linked entry evaluated");',
      ]);
      symlinkSync(join(real, "artifact-self.mjs"), join(project, "artifact-self-link.mjs"));
      run(BUNDLER, "artifact-self-link.mjs");
      const artifactEntryOutput = run(RUNNER, "artifact-self-link.gbc");
      assert.equal(artifactEntryOutput.match(/^file-linked entry evaluated$/gm)?.length, 1, artifactEntryOutput);

      write("real/payload.mjs", ['export const label = "bytecode payload";']);
      run(BUNDLER, "real/payload.mjs");
      renameSync(join(real, "payload.gbc"), join(real, "payload.bin"));
      symlinkSync(join(real, "payload.bin"), join(project, "payload-link.gbc"));
      write("artifact-link-main.mjs", [
        'import { label } from "./payload-link.gbc";',
        'console.log(label);',
      ]);
      const artifactLinkOutput = run(RUNNER, "artifact-link-main.mjs");
      assert.match(artifactLinkOutput, /^bytecode payload$/m);
    }

    // A Script's imports module has no file of its own: a file named like it is a module of its own.
    write("hash-script.js", [
      'import { identity } from "./real/dep.mjs";',
      'import("./hash-script.js#script-imports").then(m => console.log("suffix-named file:", m.value));',
    ]);
    writeFileSync(join(project, "hash-script.js#script-imports"), "export const value = 42;\n");
    const hashOutput = run(RUNNER, "hash-script.js", "--source-type=script");
    assert.ok(hashOutput.includes("suffix-named file: 42\n"), hashOutput);

    write("real/self.mjs", [
      'import "../linked/self.mjs";',
      'console.log("entry evaluated");',
    ]);
    run(BUNDLER, "real/self.mjs");
    for (const entry of ["real/self.mjs", "linked/self.mjs", "real/self.gbc", "linked/self.gbc"]) {
      const result = run(RUNNER, entry);
      assert.equal(result.match(/^entry evaluated$/gm)?.length, 1, result);
    }
    write("real/source-map.jsx", ["export const element = <div />;"]);
    run(BUNDLER, "linked/source-map.jsx", "--source-map");
    const sourceMap = JSON.parse(readFileSync(join(real, "source-map.map"), "utf8"));
    assert.ok(sourceMap.sources.some((source: string) => source.endsWith("source-map.jsx")));

    write("real/entry-test.mjs", [
      'import "../linked/entry-test.mjs";',
      'globalThis.entryRuns = (globalThis.entryRuns ?? 0) + 1;',
      'test("evaluates once", () => expect(globalThis.entryRuns).toBe(1));',
    ]);
    run(TESTRUNNER, "-P", "real/entry-test.mjs", "--coverage", "--coverage-format=lcov", "--coverage-output=coverage.lcov");
    const coverage = readFileSync(join(project, "coverage.lcov"), "utf8");
    assert.equal(coverage.match(/^SF:.*entry-test\.mjs\r?$/gm)?.length, 1, coverage);

    write("real/host.mjs", [
      "globalThis.hostRuns = (globalThis.hostRuns ?? 0) + 1;",
      "export const hostValue = {};",
    ]);
    write("host-main.mjs", [
      'import { hostValue as linked } from "./linked/host.mjs";',
      'console.log("host and guest share a record:", linked === hostValue, globalThis.hostRuns);',
    ]);
    assert.ok(run(RUNNER, "host-main.mjs", "--globals", "real/host.mjs").includes("host and guest share a record: true 1\n"));

    const outside = join(tmp, "outside");
    mkdirSync(outside);
    writeFileSync(join(outside, "disallowed.mjs"), 'export default "outside";\n');
    symlinkSync(outside, join(project, "outside-link"), directoryLink);
    write("permissions.mjs", [
      'import "./real/dep.mjs";',
      'const cached = ["./linked", "dep.mjs"].join("/");',
      'const checked = await import(cached).catch(error => error.name);',
      'const outside = await import("./outside-link/disallowed.mjs").catch(error => error.name);',
      'console.log("read checks:", checked, outside);',
    ]);
    const checked = run(RUNNER, "permissions.mjs");
    assert.ok(checked.includes("read checks: PermissionDenied PermissionDenied\n"), checked);

    const overlay = JSON.stringify(join(outside, "disallowed.mjs"));
    write("virtual.mjs", [
      `import value from ${overlay};`,
      `import source from ${overlay} with { type: "text" };`,
      'console.log("virtual source:", value, source.includes("registered fixture"));',
    ]);
    const outputWithOverlay = run(
      RUNNER, "virtual.mjs", "--module", `${join(outside, "disallowed.mjs")}=export default "registered fixture";`,
    );
    assert.ok(outputWithOverlay.includes("virtual source: registered fixture true\n"), outputWithOverlay);

    const snapshotPath = join(real, "snapshot-state.mjs");
    write("real/snapshot-state.mjs", ["export const read = () => 'disk';"]);
    write("overlay-snapshot.mjs", [
      `import { read } from ${JSON.stringify(snapshotPath)};`,
      'test("round trips a registered module closure", () => {',
      '  expect(read()).toBe("overlay");',
      '  const observed = { read };',
      '  expect(observed).toBe(observed);',
      '});',
    ]);
    const snapshotOutput = run(
      TESTRUNNER, "-P", "overlay-snapshot.mjs", "--heap-snapshots", "--no-progress",
      "--module", `${snapshotPath}=export const read = () => 'overlay';`,
    );
    assert.match(snapshotOutput, /Heap snapshots: observations=1 objects=1 passed=1 refused=0 failed=0/);
  } finally {
    clean(tmp);
  }
}

// A rewritten module is loaded again (ADR 0139), and every later import of the file, a new importer's included, gets
// the newest record and not one it replaced, now that records are found through tables (#3016).
export function verifyReloadedModuleRecord() {
  console.log("A rewritten module's newest record is the one later imports find...");
  const tmp = mkdtemp("goccia-module-reload-");
  try {
    writeFileSync(join(tmp, "reload.js"), [
      'import fs from "fs";',
      "// a rewrite is seen when the file is newer than the loaded one: wait for the clock to move on",
      "const later = () => {",
      "  const until = Date.now() + 20;",
      "  for (const _ of { [Symbol.iterator]: () => ({ next: () => ({ done: Date.now() > until }) }) });",
      "};",
      'fs.writeFileSync("/m.js", "export const v = 1;");',
      'const first = await import("/m.js");',
      "later();",
      'fs.writeFileSync("/m.js", "export const v = 2;");',
      'const second = await import("/m.js");',
      'const third = await import("/m.js");',
      'fs.writeFileSync("/user.js", \'import { v } from "./m.js";\\nexport const seen = v;\');',
      'const user = await import("/user.js");',
      "later();",
      'fs.writeFileSync("/m.js", "export const v = 3;");',
      'const fourth = await import("/m.js");',
      'const fifth = await import("/m.js");',
      'console.log("values:", [first.v, second.v, third.v, user.seen, fourth.v, fifth.v].join(" "));',
      'console.log("records:", first !== second, second === third, fourth !== second, fourth === fifth);',
    ].join("\n") + "\n");
    const proc = spawnSync(
      [resolve(RUNNER), "--copy", `${tmp}=/`, "--entry=/reload.js", "--source-type=module"],
      { stdout: "pipe", stderr: "pipe" },
    );
    const output = `${proc.stdout}${proc.stderr}`.replaceAll("\r\n", "\n");
    assert.equal(proc.exitCode, 0, output);
    assert.ok(output.includes("values: 1 2 2 2 3 3\n"), output);
    assert.ok(output.includes("records: true true true true\n"), output);
  } finally {
    clean(tmp);
  }
}
