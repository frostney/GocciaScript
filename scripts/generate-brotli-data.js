#!/usr/bin/env node

// Generates source/generated/Generated.BrotliData.pas: the static dictionary
// of the Brotli format (RFC 7932 Appendix A) and its word transforms
// (Appendix B), from one commit of the reference implementation.

const crypto = require("crypto");
const fs = require("fs");
const os = require("os");
const path = require("path");
const { downloadFileToDisk, downloadText } = require("./lib/resource-container");

const REPO_ROOT = path.resolve(__dirname, "..");
// google/brotli v1.2.1
const DEFAULT_COMMIT = "db24a98aed38a16de78cc05ca15cdd8dc2a0d92d";
const DEFAULT_OUTPUT = path.join(
  REPO_ROOT,
  "source",
  "generated",
  "Generated.BrotliData.pas",
);

// The format fixes both tables, so a source that differs is a wrong source.
const DICTIONARY_LENGTH = 122784;
const DICTIONARY_SHA256 =
  "20e42eb1b511c21806d4d227d07e5dd06877d8ce7b3a817f378f313653f35c70";
const TRANSFORM_COUNT = 121;

// google/brotli's LICENSE.
const LICENSE = [
  "Copyright (c) 2009, 2010, 2013-2016 by the Brotli Authors.",
  "",
  "Permission is hereby granted, free of charge, to any person obtaining a copy",
  "of this software and associated documentation files (the \"Software\"), to deal",
  "in the Software without restriction, including without limitation the rights",
  "to use, copy, modify, merge, publish, distribute, sublicense, and/or sell",
  "copies of the Software, and to permit persons to whom the Software is",
  "furnished to do so, subject to the following conditions:",
  "",
  "The above copyright notice and this permission notice shall be included in",
  "all copies or substantial portions of the Software.",
  "",
  "THE SOFTWARE IS PROVIDED \"AS IS\", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR",
  "IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,",
  "FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT.  IN NO EVENT SHALL THE",
  "AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER",
  "LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,",
  "OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN",
  "THE SOFTWARE.",
];

// The order of BrotliWordTransformType in c/common/transform.h.
const TRANSFORM_TYPES = [
  "IDENTITY",
  "OMIT_LAST_1", "OMIT_LAST_2", "OMIT_LAST_3", "OMIT_LAST_4", "OMIT_LAST_5",
  "OMIT_LAST_6", "OMIT_LAST_7", "OMIT_LAST_8", "OMIT_LAST_9",
  "UPPERCASE_FIRST", "UPPERCASE_ALL",
  "OMIT_FIRST_1", "OMIT_FIRST_2", "OMIT_FIRST_3", "OMIT_FIRST_4",
  "OMIT_FIRST_5", "OMIT_FIRST_6", "OMIT_FIRST_7", "OMIT_FIRST_8",
  "OMIT_FIRST_9",
];

function parseArguments() {
  if (process.argv.length > 4) {
    throw new Error(
      "Usage: node scripts/generate-brotli-data.js [brotli-commit] [output-file]",
    );
  }
  return {
    commit: process.argv[2] || DEFAULT_COMMIT,
    outputFile: process.argv[3] ? path.resolve(process.argv[3]) : DEFAULT_OUTPUT,
  };
}

// The bytes of a C string literal's adjacent parts, with the escapes the
// source uses: octal, \xHH and single characters.
function parseCString(source) {
  const bytes = [];
  for (const [, literal] of source.matchAll(/"((?:[^"\\]|\\.)*)"/gs)) {
    const token = /\\([0-7]{1,3})|\\x([0-9a-fA-F]{2})|\\(.)|([^\\])/gs;
    for (const [, octal, hex, escape, plain] of literal.matchAll(token)) {
      if (octal !== undefined) bytes.push(parseInt(octal, 8));
      else if (hex !== undefined) bytes.push(parseInt(hex, 16));
      else if (escape !== undefined) {
        const value = { n: 10, t: 9, '"': 34, "'": 39, "\\": 92 }[escape];
        if (value === undefined) throw new Error(`Unknown escape \\${escape}`);
        bytes.push(value);
      } else bytes.push(plain.charCodeAt(0));
    }
  }
  return bytes;
}

function section(source, start, end) {
  const from = source.indexOf(start);
  const to = source.indexOf(end, from);
  if (from < 0 || to < 0) throw new Error(`transform.c has no ${start}`);
  return source.slice(from + start.length, to).replace(/\/\*.*?\*\//gs, "");
}

function parseTransforms(source) {
  const strings = parseCString(section(source, "kPrefixSuffix[217] =", ";"));
  strings.push(0); // the literal's implicit terminator, an empty string
  const offsets = section(source, "kPrefixSuffixMap[50] = {", "}")
    .match(/0x[0-9A-Fa-f]+/g)
    .map(Number);
  const triplets = [
    ...section(source, "kTransformsData[] = {", "}").matchAll(
      /(\d+),\s*BROTLI_TRANSFORM_(\w+),\s*(\d+)/g,
    ),
  ];
  if (triplets.length !== TRANSFORM_COUNT) {
    throw new Error(`Expected ${TRANSFORM_COUNT} transforms, found ${triplets.length}`);
  }
  const data = triplets.flatMap(([, prefix, type, suffix]) => {
    const kind = TRANSFORM_TYPES.indexOf(type);
    if (kind < 0) throw new Error(`Unknown transform ${type}`);
    return [offsets[Number(prefix)], kind, offsets[Number(suffix)]];
  });
  for (let index = 0; index < data.length; index += 3) {
    for (const offset of [data[index], data[index + 2]]) {
      if (!(offset < strings.length) || offset + strings[offset] >= strings.length) {
        throw new Error(`Transform ${index / 3} reads past the affixes`);
      }
    }
  }
  return { strings, data };
}

function emitArray(lines, name, values) {
  lines.push("", `  ${name}: array[0..${values.length - 1}] of Byte = (`);
  for (let index = 0; index < values.length; index += 24) {
    const end = index + 24 >= values.length ? "" : ",";
    lines.push(`    ${values.slice(index, index + 24).join(", ")}${end}`);
  }
  lines.push("  );");
}

function generatePascal(commit, dictionary, transforms) {
  const lines = [
    "unit Generated.BrotliData;",
    "",
    "{$I Shared.inc}",
    "",
    "// Generated by scripts/generate-brotli-data.js",
    "// Source: c/common/dictionary.bin and c/common/transform.c of",
    `// github.com/google/brotli at ${commit},`,
    "// used under its MIT license:",
    "//",
    ...LICENSE.map((line) => `// ${line}`.trimEnd()),
    "",
    "interface",
    "",
    "const",
    "  // BROTLI_TRANSFORMS: three bytes a transform, its prefix and suffix as",
    "  // offsets in BROTLI_AFFIXES around what it does to the word: a value",
    "  // from BROTLI_OMIT_LAST to BROTLI_OMIT_LAST + 9 drops that many of its",
    "  // last bytes (0 leaves it as it is), one from BROTLI_OMIT_FIRST drops",
    "  // one and more of its first. BROTLI_AFFIXES: strings, each a length",
    "  // byte and that many bytes",
    "  BROTLI_OMIT_LAST = 0;",
    `  BROTLI_UPPERCASE_FIRST = ${TRANSFORM_TYPES.indexOf("UPPERCASE_FIRST")};`,
    `  BROTLI_UPPERCASE_ALL = ${TRANSFORM_TYPES.indexOf("UPPERCASE_ALL")};`,
    `  BROTLI_OMIT_FIRST = ${TRANSFORM_TYPES.indexOf("OMIT_FIRST_1")};`,
    `  BROTLI_TRANSFORM_COUNT = ${TRANSFORM_COUNT};`,
  ];
  emitArray(lines, "BROTLI_TRANSFORMS", transforms.data);
  emitArray(lines, "BROTLI_AFFIXES", transforms.strings);
  emitArray(lines, "BROTLI_DICTIONARY", [...dictionary]);
  lines.push("", "implementation", "", "end.");
  return `${lines.join("\n")}\n`;
}

async function main() {
  const { commit, outputFile } = parseArguments();
  const base = `https://raw.githubusercontent.com/google/brotli/${commit}/c/common`;
  const directory = fs.mkdtempSync(path.join(os.tmpdir(), "goccia-brotli-"));
  let dictionary;
  try {
    const file = path.join(directory, "dictionary.bin");
    await downloadFileToDisk(`${base}/dictionary.bin`, file);
    dictionary = fs.readFileSync(file);
  } finally {
    fs.rmSync(directory, { recursive: true, force: true });
  }
  const digest = crypto.createHash("sha256").update(dictionary).digest("hex");
  if (dictionary.length !== DICTIONARY_LENGTH || digest !== DICTIONARY_SHA256) {
    throw new Error(`Not the RFC 7932 dictionary: ${dictionary.length} bytes, SHA-256 ${digest}`);
  }
  const transforms = parseTransforms(await downloadText(`${base}/transform.c`));
  fs.writeFileSync(outputFile, generatePascal(commit, dictionary, transforms), "utf8");
  console.log(`Wrote ${outputFile}`);
}

main().catch((error) => {
  console.error(error.message);
  process.exit(1);
});
