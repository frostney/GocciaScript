#!/usr/bin/env bun
/**
 * test-layout-ld.ts
 *
 * Unit tests for scripts/layout/ld.bfd, the linker wrapper that links a
 * program again with its code at other addresses (ADR 0241): which alignment
 * a seed asks of a procedure section, how an object's section headers are
 * rewritten, and which objects an FPC link script names.
 *
 * Run: bun run scripts/test-layout-ld.ts
 */

import { createRequire } from "node:module";

const require = createRequire(import.meta.url);
const { alignmentFor, realignObject, scriptObjects, layoutSeeds } = require("./layout/ld.bfd");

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

console.log("alignmentFor()...");
{
  const names = Array.from({ length: 300 }, (_, i) => `.text.n_unit_$$_proc${i}`);
  const chosen = names.map((name) => alignmentFor("1", name, 16n));
  assert(chosen.every((a) => a === 16n || a === 32n || a === 64n), "a seed asks for 16, 32 or 64 bytes");
  for (const a of [16n, 32n, 64n]) assert(chosen.filter((c) => c === a).length > 60, `each alignment is chosen often (${a})`);
  assertEqual(names.map((name) => String(alignmentFor("1", name, 16n))), chosen.map(String), "the same seed and name choose the same alignment");
  const other = names.map((name) => alignmentFor("2", name, 16n));
  assert(other.some((a, i) => a !== chosen[i]), "another seed chooses otherwise");
  assertEqual(String(alignmentFor("1", names[0], 128n)), "128", "a section keeps a larger alignment it already had");
}

console.log("realignObject()...");
{
  const { bytes, alignAt } = elfObject([
    [".text.n_unit_$$_a", 16],
    [".text.n_unit_$$_b", 16],
    [".text", 16],
    [".data.n_unit_$$_d", 8],
    [".text.n_unit_$$_c", 16],
  ]);
  const seed = "7";
  const { bytes: out, changed } = realignObject(bytes, seed);
  const aligns = alignAt.map((at) => out.readBigUInt64LE(at));
  const expected = [".text.n_unit_$$_a", ".text.n_unit_$$_b", null, null, ".text.n_unit_$$_c"].map((name, i) =>
    name ? alignmentFor(seed, name, 16n) : bytes.readBigUInt64LE(alignAt[i]),
  );
  assertEqual(aligns.map(String), expected.map(String), "only procedure sections take the seed's alignment");
  assertEqual(changed, expected.filter((a, i) => a !== bytes.readBigUInt64LE(alignAt[i])).length, "the count is of sections that changed");
  const differing = [...out.keys()].filter((i) => out[i] !== bytes[i]);
  assert(differing.every((i) => alignAt.some((at) => i >= at && i < at + 8)), "no byte outside an sh_addralign field changes");
  assert(bytes.readBigUInt64LE(alignAt[0]) === 16n, "the input is left as it was");
  assertEqual(realignObject(bytes, seed).bytes.equals(out), true, "the same seed rewrites the same way");
  throws(() => realignObject(Buffer.from("not an object at all, just some text padding it out to length".repeat(2)), seed), /not an ELF file/, "other files are refused");
  const executable = Buffer.from(bytes);
  executable.writeUInt16LE(2, 16);
  throws(() => realignObject(executable, seed), /not a relocatable object/, "a linked program is refused");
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
