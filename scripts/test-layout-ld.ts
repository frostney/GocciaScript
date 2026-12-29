#!/usr/bin/env bun
/**
 * test-layout-ld.ts
 *
 * Unit tests for scripts/layout/ld.bfd, the linker wrapper that links a
 * program again with its code at other addresses (ADR 0243): which procedure
 * a seed moves, how its object's section header is rewritten, and which
 * objects an FPC link script names.
 *
 * Run: bun run scripts/test-layout-ld.ts
 */

import { createRequire } from "node:module";
import { mkdtempSync, mkdirSync, readdirSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { spawnSync } from "./test-cli/spawn";

const require = createRequire(import.meta.url);
const { procedureSections, textAddress, rankSections, droppedSections, sectionsToMove, shiftSection, scriptObjects, scriptPath, layoutSeeds, ENGINE_PREFIX } = require("./layout/ld.bfd");

let passed = 0;

function assert(condition: unknown, message: string): void {
  if (!condition) throw new Error(`Assertion failed: ${message}`);
  passed++;
}

function assertEqual<T>(actual: T, expected: T, message: string): void {
  const a = JSON.stringify(actual);
  const e = JSON.stringify(expected);
  if (a !== e) throw new Error(`${message}\n  expected: ${e}\n  actual:   ${a}`);
  passed++;
}

function throws(fn: () => unknown, pattern: RegExp, message: string): void {
  try {
    fn();
  } catch (error) {
    assert(pattern.test((error as Error).message), `${message}: ${(error as Error).message}`);
    return;
  }
  throw new Error(`Assertion failed: ${message} (no error)`);
}

// A relocatable ELF64 little-endian object with these sections (after the
// null section and before .shstrtab), each with its alignment and 16 bytes of
// contents, and the offsets of each section header's sh_addralign.
function elfObject(sections: Array<[string, number]>): { bytes: Buffer; alignAt: number[] } {
  const names = ["", ...sections.map(([name]) => name), ".shstrtab"];
  let strtab = "\0";
  const nameOffsets = names.map((name) => {
    if (name === "") return 0;
    const offset = strtab.length;
    strtab += `${name}\0`;
    return offset;
  });
  const contentAt = 64;
  const strtabAt = contentAt + sections.length * 16;
  const shoff = Math.ceil((strtabAt + strtab.length) / 8) * 8;
  const shnum = names.length;
  const bytes = Buffer.alloc(shoff + shnum * 64);
  bytes.writeUInt32BE(0x7f454c46, 0);
  bytes[4] = 2; // ELF64
  bytes[5] = 1; // little endian
  bytes[6] = 1;
  bytes.writeUInt16LE(1, 16); // ET_REL
  bytes.writeUInt16LE(62, 18); // x86-64
  bytes.writeBigUInt64LE(BigInt(shoff), 40);
  bytes.writeUInt16LE(64, 52);
  bytes.writeUInt16LE(64, 58);
  bytes.writeUInt16LE(shnum, 60);
  bytes.writeUInt16LE(shnum - 1, 62);
  bytes.write(strtab, strtabAt, "latin1");
  const alignAt: number[] = [];
  sections.forEach(([, align], i) => {
    const at = shoff + (i + 1) * 64;
    bytes.writeUInt32LE(nameOffsets[i + 1], at);
    bytes.writeUInt32LE(1, at + 4); // SHT_PROGBITS
    bytes.writeBigUInt64LE(BigInt(contentAt + i * 16), at + 24);
    bytes.writeBigUInt64LE(16n, at + 32);
    bytes.writeBigUInt64LE(BigInt(align), at + 48);
    bytes.fill(0xc3, contentAt + i * 16, contentAt + i * 16 + 16);
    alignAt.push(at + 48);
  });
  const str = shoff + (shnum - 1) * 64;
  bytes.writeUInt32LE(nameOffsets[shnum - 1], str);
  bytes.writeUInt32LE(3, str + 4); // SHT_STRTAB
  bytes.writeBigUInt64LE(BigInt(strtabAt), str + 24);
  bytes.writeBigUInt64LE(BigInt(strtab.length), str + 32);
  bytes.writeBigUInt64LE(1n, str + 48);
  return { bytes, alignAt };
}

console.log("procedureSections()...");
{
  const { bytes, alignAt } = elfObject([
    [".text.n_unit_$$_a", 16],
    [".text", 16],
    [".data.n_unit_$$_d", 8],
    [".text.n_unit_$$_c", 16],
  ]);
  const sections = procedureSections(bytes);
  assertEqual(sections.map((s: { name: string }) => s.name), [".text.n_unit_$$_a", ".text.n_unit_$$_c"], "only FPC's procedure sections, in order");
  assertEqual(sections.map((s: { alignAt: number }) => s.alignAt), [alignAt[0], alignAt[3]], "each with its sh_addralign offset");
  throws(() => procedureSections(Buffer.from("not an object at all, just some text padding it out to length".repeat(2))), /not an ELF file/, "other files are refused");
  const executable = Buffer.from(bytes);
  executable.writeUInt16LE(2, 16);
  throws(() => procedureSections(executable), /not a relocatable object/, "a linked program is refused");
}

console.log("textAddress()...");
{
  const { bytes, alignAt } = elfObject([
    [".init", 4],
    [".text", 16],
  ]);
  const program = Buffer.from(bytes);
  program.writeUInt16LE(2, 16); // ET_EXEC
  program.writeBigUInt64LE(0x4024a0n, alignAt[1] - 32); // sh_addr
  assertEqual(String(textAddress(program)), String(0x4024a0n), "a linked program's .text address");
  throws(() => textAddress(bytes), /not a linked program/, "an object is not a linked program");
  const noText = elfObject([[".init", 4]]).bytes;
  noText.writeUInt16LE(3, 16);
  throws(() => textAddress(noText), /no \.text/, "a program without .text is refused");
}

console.log("rankSections()...");
{
  const objects = [
    Array.from({ length: 50 }, (_, i) => ({ name: `.text.n_a_$$_p${i}`, alignAt: i })),
    Array.from({ length: 50 }, (_, i) => ({ name: `.text.n_b_$$_p${i}`, alignAt: 100 + i })),
  ];
  const firsts = ["1", "2", "3", "4", "5", "6", "7", "8"].map((seed) => rankSections(objects, seed)[0]);
  assert(new Set(firsts.map((p) => p.name)).size >= 6, "seeds put different procedures first");
  assert(new Set(firsts.map((p) => p.object)).size === 2, "from any object");
  assertEqual(rankSections(objects, "3").length, 100, "every procedure is ranked");
  assertEqual(rankSections(objects, "3")[0].name, firsts[2].name, "the same seed ranks the same way");
  // Another build: the PR adds a procedure and drops none; a seed's first stays unless the new one hashes lower.
  const grown = [[...objects[0], { name: ".text.n_a_$$_added", alignAt: 999 }], objects[1]];
  const kept = firsts.filter((p, i) => rankSections(grown, String(i + 1))[0].name === p.name).length;
  assert(kept >= 6, `a build with one more procedure keeps most seeds' first picks (${kept} of 8)`);
  assertEqual(rankSections([[], []], "1").length, 0, "no procedure, nothing ranked");
}

console.log("droppedSections()...");
{
  const map = [
    "Archive member included to satisfy reference by file (symbol)",
    " .text.n_unit_$$_before",
    "",
    "Discarded input sections",
    "",
    " .text.n_a      0x0000000000000000       0x10 build/unit.o",
    " .text.n_goccia.unit_$$_long_name$longint",
    "                0x0000000000000000       0x1f build dir/unit.o",
    "",
    "Memory Configuration",
    "",
    " .text.n_unit_$$_kept",
    "                0x0000000000401000       0x10 build/unit.o",
    "",
  ].join("\n");
  assertEqual([...droppedSections(map)], [".text.n_a", ".text.n_goccia.unit_$$_long_name$longint"], "the sections the map lists as discarded, short names and long");
  assertEqual(droppedSections("Memory Configuration\n\n .text.n_a 0x0\n").size, 0, "a map without discarded sections: none");
  throws(() => droppedSections(""), /not one that GNU ld writes/, "another linker's map is refused, not taken for one that drops nothing");
}

console.log("sectionsToMove()...");
{
  const section = (name: string) => ({ name: `.text.n_${name}`, alignAt: 0 });
  const objects = [
    [section("system_$$_a"), section("system_$$_b")],
    [section("goccia.vm$_$tlimittimer_$__$$_run"), section("goccia.vm_$$_first"), section("goccia.vm_$$_fastloop")],
    [section("goccia.embed_$$_c")],
  ];
  const names = (sections: Array<Array<{ name: string }>>) => sections.map((object) => object.map(({ name }) => name.slice(8)));
  assertEqual(
    names(sectionsToMove(objects)),
    [["system_$$_a", "system_$$_b"], ["goccia.vm$_$tlimittimer_$__$$_run", "goccia.vm_$$_first"], []],
    "nothing behind the interpreter's first procedure, so every layout moves the interpreter",
  );
  assertEqual(names(sectionsToMove([objects[0], objects[2]])), names([objects[0], objects[2]]), "a program without the engine: any procedure");
  // The prefix is the interpreter unit's name: without it every procedure could be picked again, and nothing would say so.
  const unit = /^unit ([\w.]+);/m.exec(readFileSync(join(import.meta.dir, "..", "source", "engine", "Goccia.VM.pas"), "utf8"))?.[1];
  assertEqual(ENGINE_PREFIX, `.text.n_${unit?.toLowerCase()}_$$_`, "the interpreter's unit has the name its procedures are found by");
}

console.log("shiftSection()...");
{
  const { bytes, alignAt } = elfObject([
    [".text.n_unit_$$_a", 16],
    [".text.n_unit_$$_b", 16],
  ]);
  const out = shiftSection(bytes, alignAt[1]);
  assertEqual([out.readBigUInt64LE(alignAt[0]), out.readBigUInt64LE(alignAt[1])].map(String), ["16", "4096"], "the picked section asks for 4096 bytes");
  const differing = [...out.keys()].filter((i) => out[i] !== bytes[i]);
  assert(differing.every((i) => i >= alignAt[1] && i < alignAt[1] + 8), "no other byte changes");
  assertEqual(String(bytes.readBigUInt64LE(alignAt[1])), "16", "the input is left as it was");
  const { bytes: wide, alignAt: wideAt } = elfObject([[".text.n_unit_$$_w", 8192]]);
  assertEqual(String(shiftSection(wide, wideAt[0]).readBigUInt64LE(wideAt[0])), "8192", "a larger alignment stays");
}

console.log("scriptPath()...");
{
  assertEqual(scriptPath("/tmp/a b/x.o"), '"/tmp/a b/x.o"', "a path is quoted, spaces and all");
  throws(() => scriptPath('/tmp/a"b.o'), /has a quote/, "a quote cannot be named in a linker script");
}

console.log("scriptObjects()...");
{
  const script = [
    'SEARCH_DIR("/usr/lib/")',
    "INPUT(",
    "/lib/x86_64-linux-gnu/crti.o",
    "build/units/benchmarkrunner/GocciaBenchmarkRunner.o",
    "/opt/fpc/units/rtl/system.o",
    ")",
    "INPUT(",
    "-lpthread",
    ")",
    "GROUP(",
    "-lc",
    ")",
    "SECTIONS",
    "{",
    "  .fpcdata : { KEEP (*(.fpc .fpc.n_version)) }",
    "}",
  ].join("\n");
  assertEqual(
    scriptObjects(script),
    [
      { file: "/lib/x86_64-linux-gnu/crti.o", line: 2 },
      { file: "build/units/benchmarkrunner/GocciaBenchmarkRunner.o", line: 3 },
      { file: "/opt/fpc/units/rtl/system.o", line: 4 },
    ],
    "the objects of the INPUT lists, in order, with their lines, without libraries",
  );
  assertEqual(
    scriptObjects('INPUT(\n"/build dir/a.o"\n  /indented/b.o\n)'),
    [
      { file: "/build dir/a.o", line: 1 },
      { file: "/indented/b.o", line: 2 },
    ],
    "a quoted path is unquoted, and an indented one is taken",
  );
}

console.log("layoutSeeds()...");
{
  assertEqual(layoutSeeds(undefined), [], "no seeds: the wrapper only links");
  assertEqual(layoutSeeds("1 2,3  4"), ["1", "2", "3", "4"], "spaces or commas separate seeds");
  assertEqual(layoutSeeds("2 2"), ["2"], "a repeated seed links once");
  throws(() => layoutSeeds("0"), /whole number of 1 or more/, "seed 0 is the program as built");
  throws(() => layoutSeeds("x"), /whole number/, "a seed is a number");
}

// The wrapper end to end, on a program GNU as and ld build: its layouts keep
// .text's start and the code before the moved procedure, move the rest, differ
// from each other, and run. Linux on x86-64 with binutils only.
const binutils = (tool: string) => spawnSync(["sh", "-c", `command -v ${tool}`]).exitCode === 0;
if (process.platform === "linux" && process.arch === "x64" && binutils("as") && binutils("ld.bfd") && binutils("nm")) {
  console.log("ld.bfd relinks...");
  const dir = mkdtempSync(join(tmpdir(), "goccia-layout-test-"));
  try {
    // A space in the path: FPC then quotes the object in its link script.
    const build = join(dir, "build dir");
    mkdirSync(build);
    // p20 is the interpreter's first procedure, so a layout may move p0 to p20's section only.
    const engineAt = 20;
    const section = (i: number) => (i === engineAt ? ".text.n_goccia.vm_$$_p20" : `.text.n_p${i}`);
    const procedures = Array.from({ length: 40 }, (_, i) => `.section ${section(i)},"ax",@progbits\n.globl p${i}\np${i}: ret\n.skip ${(i * 7) % 40}, 0x90\n`);
    // 2,000 procedures that nothing calls, which the linker drops: a layout that moved one would be the program's own.
    const unused = Array.from({ length: 2000 }, (_, i) => `.section .text.n_unused${i},"ax",@progbits\nret\n`);
    writeFileSync(
      join(build, "t.s"),
      `${unused.join("")}${procedures.join("")}.section .text.n_start,"ax",@progbits\n.globl _start\n_start: ${procedures.map((_, i) => `call p${i}\n`).join("")} mov $60, %eax\n xor %edi, %edi\n syscall\n`,
    );
    const as = spawnSync(["as", "--64", "-o", join(build, "t.o"), join(build, "t.s")]);
    assertEqual(as.exitCode, 0, `as assembles the test program: ${as.stderr.toString()}`);
    // FPC's link scripts add to ld's default script, as this one does.
    writeFileSync(join(build, "link.res"), `INPUT(\n"${join(build, "t.o")}"\n)\nSECTIONS\n{\n  .fpcdata : { KEEP (*(.fpc)) }\n}\nINSERT AFTER .data;\n`);
    const program = join(build, "prog");
    const seeds = ["1", "2", "3", "4", "5", "6"];
    const wrap = (output: string, layoutSeeds: string[], ...extra: string[]) => {
      const wrapper = spawnSync(["node", join(import.meta.dir, "layout", "ld.bfd"), "-o", output, "-T", join(build, "link.res"), "-e", "_start", "--gc-sections", ...extra], {
        env: { ...process.env, GOCCIA_LAYOUT_SEEDS: layoutSeeds.join(" "), TMPDIR: build },
      });
      assertEqual(wrapper.exitCode, 0, `the wrapper links the program and its layouts: ${wrapper.stderr.toString()}`);
    };
    // As the layout entries of lwpt.toml build, without a map, then with the map of a build that asks for one.
    const mapless = join(build, "mapless");
    wrap(mapless, seeds.slice(0, 1));
    wrap(program, seeds, "-Map", join(build, "prog.map"));
    for (const suffix of ["", "-layout1"]) {
      assert(readFileSync(mapless + suffix).equals(readFileSync(program + suffix)), `the map changes nothing in the program${suffix}`);
    }
    assertEqual(readdirSync(build).filter((name) => name.startsWith("goccia-layout-")).length, 0, "no temporary directory is left");
    const symbols = (file: string) =>
      new Map(
        spawnSync(["nm", file])
          .stdout.toString()
          .trim()
          .split("\n")
          .map((line) => line.split(" "))
          .filter(([, type, name]) => type === "T" && /^p\d+$/.test(name))
          .map(([address, , name]) => [name, BigInt(`0x${address}`)]),
      );
    assert(readFileSync(join(build, "prog.map"), "latin1").includes(`${join(build, "t.o")}`), "the map that the build asked for is the program's, not a layout's");
    const base = symbols(program);
    assertEqual(base.size, 40, "the program has its 40 procedures");
    const layouts = seeds.map((seed) => `${program}-layout${seed}`);
    const moves: number[] = [];
    for (const layout of layouts) {
      assertEqual(String(textAddress(readFileSync(layout))), String(textAddress(readFileSync(program))), `${layout}: .text starts where it did`);
      const laid = symbols(layout);
      const moved = [...base.keys()].filter((name) => laid.get(name) !== base.get(name));
      assert(moved.length > 0, `${layout}: some code moved`);
      const first = Math.min(...moved.map((name) => Number(name.slice(1))));
      assert([...base.keys()].every((name) => (Number(name.slice(1)) < first) === (laid.get(name) === base.get(name))), `${layout}: code before the moved procedure stays, and from it on moves`);
      assert(first <= engineAt, `${layout}: the interpreter moved (from p${first} on)`);
      assertEqual(spawnSync([layout]).exitCode, 0, `${layout} runs`);
      moves.push(first);
    }
    assertEqual(new Set(moves).size, seeds.length, "each seed moves code from another procedure");
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

console.log(`\nlayout-ld: ${passed} assertions passed.`);
