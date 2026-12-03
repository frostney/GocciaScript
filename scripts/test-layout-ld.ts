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

const require = createRequire(import.meta.url);
const { procedureSections, textAddress, pickSection, shiftSection, scriptObjects, layoutSeeds } = require("./layout/ld.bfd");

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

console.log("pickSection()...");
{
  const objects = [
    Array.from({ length: 50 }, (_, i) => ({ name: `.text.n_a_$$_p${i}`, alignAt: i })),
    Array.from({ length: 50 }, (_, i) => ({ name: `.text.n_b_$$_p${i}`, alignAt: 100 + i })),
  ];
  const picks = ["1", "2", "3", "4", "5", "6", "7", "8"].map((seed) => pickSection(objects, seed));
  assert(new Set(picks.map((p) => p.name)).size >= 6, "seeds pick different procedures");
  assert(new Set(picks.map((p) => p.object)).size === 2, "in any object");
  assertEqual(pickSection(objects, "3").name, picks[2].name, "the same seed picks the same procedure");
  // Another build: the PR adds a procedure and drops none; a seed's pick stays unless the new one hashes lower.
  const grown = [[...objects[0], { name: ".text.n_a_$$_added", alignAt: 999 }], objects[1]];
  const kept = picks.filter((p, i) => pickSection(grown, String(i + 1)).name === p.name).length;
  assert(kept >= 6, `a build with one more procedure keeps most seeds' picks (${kept} of 8)`);
  assertEqual(pickSection([[], []], "1"), null, "no procedure, no pick");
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

console.log("scriptObjects()...");
{
  const script = [
    'SEARCH_DIR("/usr/lib/")',
    "INPUT(",
    "/lib/x86_64-linux-gnu/crti.o",
    "build/compiled/targets/benchmarkrunner/GocciaBenchmarkRunner.o",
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
    ["/lib/x86_64-linux-gnu/crti.o", "build/compiled/targets/benchmarkrunner/GocciaBenchmarkRunner.o", "/opt/fpc/units/rtl/system.o"],
    "the objects of the INPUT lists, in order, without libraries",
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

console.log(`\nlayout-ld: ${passed} assertions passed.`);
