#!/usr/bin/env bun
/**
 * test-layout-ld.ts
 *
 * Unit tests for scripts/layout/ld.bfd, the linker wrapper that links a
 * program again with its code at other addresses (ADR 0243): which procedure
 * a seed moves, how its object's section header is rewritten, how a random
 * layout shuffles the objects, and which objects an FPC link script names.
 *
 * Run: bun run scripts/test-layout-ld.ts
 */

import { createRequire } from "node:module";
import { mkdtempSync, mkdirSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { spawnSync } from "./test-cli/spawn";

const require = createRequire(import.meta.url);
const { procedureSections, textAddress, rankSections, sectionsToMove, shiftSection, shuffledLayout, scriptObjects, scriptPath, layoutSeeds, mapAddresses, mapKey, shiftAt, linePlace, ENGINE_PREFIX } = require("./layout/ld.bfd");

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

console.log("shuffledLayout()...");
{
  // Every third object has no procedure, as startup code has none.
  const objects = Array.from({ length: 60 }, (_, object) =>
    object % 3 === 0 ? [] : Array.from({ length: 100 }, (_, i) => ({ name: `.text.n_u${object}_$$_p${i}`, alignAt: i })),
  );
  const one = shuffledLayout(objects, "main", "1");
  assertEqual(one.units.length, 40, "only the objects with procedures");
  assertEqual([...one.order].sort((a: number, b: number) => a - b), one.units, "each of them once");
  assertEqual(shuffledLayout(objects, "main", "1"), one, "the same name and seed give the same layout");
  const share = one.pageStarts.length / 4000;
  assert(share > 0.01 && share < 0.03, `about one procedure in fifty starts a page (${one.pageStarts.length} of 4000)`);
  // Two orders of 40 have one object at the same place on average.
  const alike = (other: { order: number[] }) => one.order.filter((object: number, place: number) => other.order[place] === object).length;
  assert(alike(shuffledLayout(objects, "main", "2")) < 8, "another seed gives another order");
  assert(alike(shuffledLayout(objects, "change", "1")) < 8, "another name gives another order for the same seed");
  // Every order is as likely as another: each of the 24 of four objects about 200 times in 4800 seeds.
  const counts = new Map<string, number>();
  for (let seed = 1; seed <= 4800; seed += 1) {
    const order = shuffledLayout(objects.slice(0, 6), "main", String(seed)).order.join();
    counts.set(order, (counts.get(order) ?? 0) + 1);
  }
  assertEqual(counts.size, 24, "four objects come in all their orders");
  assert([...counts.values()].every((count) => count > 130 && count < 270), `each about as often (${[...counts.values()].join(" ")})`);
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

console.log("mapAddresses()...");
{
  const map = [
    "Discarded input sections",
    "",
    " .text.n_gone   0x0000000000000000       0x10 /a b/t.o",
    "",
    "Linker script and memory map",
    "",
    " *(.text .stub .text.*)",
    " .text.n_p1     0x0000000000401000       0x17 /a b/t.o",
    " .text.n_a_long_name$$boolean",
    "                0x0000000000401020       0x30 /a b/u.o",
    "                0x0000000000401020                a_long_name$$boolean",
    "",
  ].join("\n");
  assertEqual(
    [...mapAddresses(map)].map(([key, address]) => [key, Number(address)]),
    [[mapKey("/a b/t.o", ".text.n_p1"), 0x401000], [mapKey("/a b/u.o", ".text.n_a_long_name$$boolean"), 0x401020]],
    "the procedures a map places, and none the linker dropped",
  );
  assertEqual([0x401000n, 0x401010n, 0x401ff0n].map(shiftAt), [0, 4080, 16], "the padding up to the next 4096-byte boundary");
}

console.log("linePlace()...");
{
  assertEqual([0, 16, 32, 48, 64, 80, 4080].map(linePlace), [0, 1, 2, 3, 0, 1, 3], "a shift's 16-byte step within a 64-byte line");
}

// The wrapper end to end, on a program GNU as and ld build: its layouts keep
// .text's start and the code before the moved procedure, move the rest, by the
// distance within a cache line that is the seed's turn, differ from each other,
// and run. Linux on x86-64 with binutils only.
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
    // Each is aligned to 16 bytes, as FPC's are. Behind each are two that nothing uses, which the linker drops.
    const procedures = Array.from({ length: 40 }, (_, i) => `.section ${section(i)},"ax",@progbits\n.balign 16\n.globl p${i}\np${i}: ret\n.skip ${(i * 7) % 40}, 0x90\n${["a", "b"].map((x) => `.section .text.n_unused${i}${x},"ax",@progbits\n.balign 16\nret\n`).join("")}`);
    writeFileSync(
      join(build, "t.s"),
      `${procedures.join("")}.section .text.n_start,"ax",@progbits\n.globl _start\n_start: lea used(%rip), %rax\n call p0\n mov $60, %eax\n xor %edi, %edi\n syscall\n.section .data.used,"aw",@progbits\nused: ${Array.from({ length: 40 }, (_, i) => `.quad p${i}`).join("\n")}\n`,
    );
    const as = spawnSync(["as", "--64", "-o", join(build, "t.o"), join(build, "t.s")]);
    assertEqual(as.exitCode, 0, `as assembles the test program: ${as.stderr.toString()}`);
    // FPC's link scripts add to ld's default script, as this one does.
    writeFileSync(join(build, "link.res"), `INPUT(\n"${join(build, "t.o")}"\n)\nSECTIONS\n{\n  .fpcdata : { KEEP (*(.fpc)) }\n}\nINSERT AFTER .data;\n`);
    const program = join(build, "prog");
    // From 2 on, so that a seed's turn is not its number.
    const seeds = ["2", "3", "4", "5", "6", "7", "8", "9"];
    const wrapper = spawnSync(["node", join(import.meta.dir, "layout", "ld.bfd"), "-o", program, "-T", join(build, "link.res"), "-e", "_start", "--gc-sections"], {
      env: { ...process.env, GOCCIA_LAYOUT_SEEDS: seeds.join(" "), TMPDIR: build },
    });
    assertEqual(wrapper.exitCode, 0, `the wrapper links the program and its layouts: ${wrapper.stderr.toString()}`);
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
    const base = symbols(program);
    assertEqual(base.size, 40, "the program has its 40 procedures");
    const layouts = seeds.map((seed) => `${program}-layout${seed}`);
    const moves: number[] = [];
    const places: number[] = [];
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
      places.push(Number((laid.get("p39")! - base.get("p39")!) % 64n));
    }
    assertEqual(new Set(moves).size, seeds.length, "each seed moves code from another procedure");
    assertEqual(places, [16, 32, 48, 0, 16, 32, 48, 0], "the layouts put the code at each place in a cache line in turn");

    // Random layouts, of a program with ten objects of 40 procedures each.
    const units = Array.from({ length: 10 }, (_, unit) => join(build, `u${unit}.o`));
    units.forEach((object, unit) => {
      const source = object.replace(/o$/, "s");
      const start = unit === 0 ? `.section .text.n_start,"ax",@progbits\n.globl _start\n_start: mov $60, %eax\n xor %edi, %edi\n syscall\n` : "";
      writeFileSync(source, start + Array.from({ length: 40 }, (_, i) => `.section .text.n_p${unit * 40 + i},"ax",@progbits\n.balign 16\n.globl p${unit * 40 + i}\np${unit * 40 + i}: ret\n.skip ${(i * 7 + unit) % 40}, 0x90\n`).join(""));
      const assembled = spawnSync(["as", "--64", "-o", object, source]);
      assertEqual(assembled.exitCode, 0, `as assembles ${object}: ${assembled.stderr.toString()}`);
    });
    writeFileSync(join(build, "units.res"), `INPUT(\n${units.map((object) => `"${object}"`).join("\n")}\n)\nSECTIONS\n{\n  .fpcdata : { KEEP (*(.fpc)) }\n}\nINSERT AFTER .data;\n`);
    // Each procedure's address in every layout of one name.
    const shuffled = (name: string, folder: string): Array<{ file: string; at: Map<string, bigint> }> => {
      mkdirSync(join(build, folder));
      const output = join(build, folder, "prog");
      const run = spawnSync(["node", join(import.meta.dir, "layout", "ld.bfd"), "-o", output, "-T", join(build, "units.res"), "-e", "_start"], {
        env: { ...process.env, GOCCIA_LAYOUT_SEEDS: "1 2 3", GOCCIA_LAYOUT_SHUFFLE: name, TMPDIR: build },
      });
      assertEqual(run.exitCode, 0, `the wrapper links ${name}'s random layouts: ${run.stderr.toString()}`);
      return ["1", "2", "3"].map((seed) => ({ file: `${output}-layout${seed}`, at: symbols(`${output}-layout${seed}`) }));
    };
    const main = shuffled("main", "a");
    const again = shuffled("main", "b");
    const change = shuffled("change", "c");
    const unitOrder = (at: Map<string, bigint>) => [...at].sort((a, b) => Number(a[1] - b[1])).map(([name]) => Math.floor(Number(name.slice(1)) / 40));
    const sections = units.map((object) => procedureSections(readFileSync(object)));
    let twoInOne = false;
    const orders = [...main, ...change].map(({ file, at }, i) => {
      assertEqual(at.size, 400, `${file} has every procedure`);
      const { pageStarts } = shuffledLayout(sections, i < 3 ? "main" : "change", String((i % 3) + 1));
      for (const { object, alignAt } of pageStarts) {
        const { name } = sections[object].find((section: { alignAt: number }) => section.alignAt === alignAt);
        assertEqual(Number(at.get(name.slice(".text.n_".length))! % 4096n), 0, `${file}: ${name} starts a page`);
      }
      twoInOne ||= new Set(pageStarts.map((start: { object: number }) => start.object)).size < pageStarts.length;
      assertEqual(spawnSync([file]).exitCode, 0, `${file} runs`);
      const order = unitOrder(at);
      assert(order.every((unit, place) => unit === order[place - (place % 40)]), `${file}: an object's procedures stay together`);
      return order.join();
    });
    assertEqual(new Set(orders).size, 6, "each name and seed links the objects in another order");
    assert(twoInOne, "an object has two procedures that start a page");
    main.forEach(({ file }, i) => assert(readFileSync(file).equals(readFileSync(again[i].file)), `${file}: the same name and seed give the same program`));
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

console.log(`\nlayout-ld: ${passed} assertions passed.`);
