#!/usr/bin/env node

// Generates source/generated/Generated.EncodingData.pas: the WHATWG Encoding
// Standard's labels for the encodings TextDecoder decodes (every encoding but
// the replacement encoding) and the indexes their decoders read: each
// single-byte encoding's, and the legacy multi-byte encodings' (index gb18030
// and its ranges, index Big5, index jis0208, index jis0212, index EUC-KR),
// from one commit of the standard's repository (whatwg/encoding).

const fs = require("fs");
const path = require("path");
const { downloadText } = require("./lib/resource-container");

const REPO_ROOT = path.resolve(__dirname, "..");
// whatwg/encoding main on 2026-11-20 ("Reset TextDecoder when decode() throws")
const DEFAULT_COMMIT = "7d2e3e08e11f57ba1b080390b490d53648c6f69c";
const DEFAULT_OUTPUT = path.join(
  REPO_ROOT,
  "source",
  "generated",
  "Generated.EncodingData.pas",
);

function parseArguments() {
  if (process.argv.length > 4) {
    throw new Error(
      "Usage: node scripts/generate-encoding-data.js [whatwg-encoding-commit] [output-file]",
    );
  }
  return {
    commit: process.argv[2] || DEFAULT_COMMIT,
    outputFile: process.argv[3] ? path.resolve(process.argv[3]) : DEFAULT_OUTPUT,
  };
}

async function download(commit, file) {
  return downloadText(
    `https://raw.githubusercontent.com/whatwg/encoding/${commit}/${file}`,
  );
}

// The encodings TextDecoder decodes: UTF-8, then every encoding of the
// standard's "Legacy single-byte encodings" group, in the standard's order,
// then x-user-defined, then UTF-16BE and UTF-16LE. Each single-byte encoding's
// index is the one named by its lowercased name, except ISO-8859-8-I, which
// decodes with ISO-8859-8's index (§9.1). x-user-defined has no index in
// indexes.json: its decoder maps byte 0x80 + i to U+F780 + i ("x-user-defined
// decoder"), the index written for it, so the single-byte decoder decodes it
// too. UTF-16BE and UTF-16LE have no index: the host decodes them. The legacy
// multi-byte encodings follow, in the standard's order; their decoders read the
// multi-byte indexes (selectMultiByteIndexes), not an index of their own here.
const MULTI_BYTE_HEADINGS = [
  "Legacy multi-byte Chinese (simplified) encodings",
  "Legacy multi-byte Chinese (traditional) encodings",
  "Legacy multi-byte Japanese encodings",
  "Legacy multi-byte Korean encodings",
];
const MULTI_BYTE_NAMES = ["GBK", "gb18030", "Big5", "EUC-JP", "ISO-2022-JP", "Shift_JIS", "EUC-KR"];

function selectEncodings(groups, indexes) {
  const byHeading = new Map(groups.map((g) => [g.heading, g.encodings]));
  const utf8 = (byHeading.get("The Encoding") || []).find(
    (e) => e.name === "UTF-8",
  );
  const singleByte = byHeading.get("Legacy single-byte encodings");
  const miscellaneous = byHeading.get("Legacy miscellaneous encodings") || [];
  const [userDefined, utf16be, utf16le] = ["x-user-defined", "UTF-16BE", "UTF-16LE"].map(
    (name) => miscellaneous.find((e) => e.name === name),
  );
  if (!utf8 || !singleByte || singleByte.length === 0 || !userDefined || !utf16be || !utf16le) {
    throw new Error("encodings.json lacks UTF-8, the single-byte group, x-user-defined or UTF-16");
  }
  const multiByte = MULTI_BYTE_HEADINGS.flatMap((h) => byHeading.get(h) || []);
  if (multiByte.map((e) => e.name).join() !== MULTI_BYTE_NAMES.join()) {
    throw new Error(
      `encodings.json's multi-byte encodings are ${multiByte.map((e) => e.name).join(", ")}, ` +
      `not ${MULTI_BYTE_NAMES.join(", ")}: their decoders need review`,
    );
  }
  return [utf8, ...singleByte, userDefined, utf16be, utf16le, ...multiByte].map((e) => {
    const name = e.name.toLowerCase();
    if (e === utf8 || e === utf16be || e === utf16le || multiByte.includes(e)) {
      return { name, labels: e.labels, index: null, multiByte: multiByte.includes(e) };
    }
    if (e === userDefined) {
      return { name, labels: e.labels, index: Array.from({ length: 128 }, (_, k) => 0xf780 + k) };
    }
    const indexName = name === "iso-8859-8-i" ? "iso-8859-8" : name;
    const index = indexes[indexName];
    if (!Array.isArray(index) || index.length !== 128) {
      throw new Error(`indexes.json has no 128-pointer index ${indexName}`);
    }
    for (const cp of index) {
      if (cp !== null && (!Number.isInteger(cp) || cp < 0x80 || cp > 0xfffc)) {
        throw new Error(`index ${indexName} maps a pointer to ${cp}`);
      }
    }
    return { name, labels: e.labels, index };
  });
}

// The multi-byte indexes the decoders read, each trimmed to the pointers from
// its first to its last that have a code point. Every code point is a Word but
// index Big5's, which run to plane 2: a Word holds its low 16 bits and a bit
// set marks the pointers whose code point is in plane 2. index gb18030 ranges
// is a list of [pointer, code point] pairs, sorted by pointer. Each check here
// guards a property the decoders in Goccia.HostAPI rely on.
function selectMultiByteIndexes(indexes) {
  const trimmed = (name, maxCodePoint) => {
    const index = indexes[name];
    if (!Array.isArray(index)) throw new Error(`indexes.json has no index ${name}`);
    let first = 0;
    while (first < index.length && index[first] === null) first++;
    let last = index.length - 1;
    while (last >= 0 && index[last] === null) last--;
    if (first > last) throw new Error(`index ${name} is empty`);
    const codePoints = index.slice(first, last + 1);
    for (const cp of codePoints) {
      // 0 is written for a pointer with no code point, so no code point may be 0
      if (cp !== null && (!Number.isInteger(cp) || cp < 0x80 || cp > maxCodePoint ||
          (cp >= 0xd800 && cp <= 0xdfff))) {
        throw new Error(`index ${name} maps a pointer to ${cp}`);
      }
    }
    return { first, codePoints };
  };
  const big5 = trimmed("big5", 0x2ffff);
  for (const cp of big5.codePoints) {
    // a plane-2 code point's low 16 bits are never 0, which would read as no code point
    if (cp !== null && cp > 0xffff && (cp < 0x20000 || (cp & 0xffff) === 0)) {
      throw new Error(`index big5 maps a pointer to ${cp}, which INDEX_BIG5 cannot hold`);
    }
  }
  const ranges = indexes["gb18030-ranges"];
  if (!Array.isArray(ranges) || ranges.length === 0 || ranges[0][0] !== 0) {
    throw new Error("indexes.json has no index gb18030-ranges starting at pointer 0");
  }
  for (let i = 0; i < ranges.length; i++) {
    const [pointer, cp] = ranges[i];
    if (!Number.isInteger(pointer) || !Number.isInteger(cp) || cp < 0x80 || cp > 0x10ffff ||
        (i > 0 && pointer <= ranges[i - 1][0])) {
      throw new Error(`index gb18030-ranges has the entry ${pointer}, ${cp}`);
    }
  }
  return {
    gb18030: trimmed("gb18030", 0xffff),
    gb18030Ranges: ranges,
    big5,
    jis0208: trimmed("jis0208", 0xffff),
    jis0212: trimmed("jis0212", 0xffff),
    eucKr: trimmed("euc-kr", 0xffff),
  };
}

// a Pascal constant name for an encoding's name: ENCODING_ and the name in
// upper case, each character other than a letter or digit an underscore
function encodingConstant(name) {
  return `ENCODING_${name.toUpperCase().replace(/[^A-Z0-9]/g, "_")}`;
}

function pascalString(s) {
  return `'${s.replace(/'/g, "''")}'`;
}

function hex4(n) {
  return `$${n.toString(16).toUpperCase().padStart(4, "0")}`;
}

// a Pascal typed array constant: the values from the array's low bound on, a
// comment line before it and 16 values a line
function pascalArray(lines, comment, name, low, type, values) {
  for (const line of comment) lines.push(`  // ${line}`);
  lines.push(`  ${name}: array[${low}..${low + values.length - 1}] of ${type} = (`);
  for (let i = 0; i < values.length; i += 16) {
    const chunk = values.slice(i, i + 16).map(String);
    lines.push(`    ${chunk.join(", ")}${i + 16 < values.length ? "," : ""}`);
  }
  lines.push("  );");
  lines.push("");
}

// a trimmed Word index as a Pascal constant: 0 where a pointer has no code point
function pascalWordIndex(lines, comment, name, index) {
  pascalArray(lines, comment, name, index.first, "Word",
    index.codePoints.map((cp) => (cp === null ? 0 : cp & 0xffff)));
}

function generatePascal(commit, encodings, multiByteIndexes) {
  const labels = [];
  for (let i = 0; i < encodings.length; i++) {
    for (const label of encodings[i].labels) labels.push({ label, target: i });
  }
  // sorted by code unit, as the lookup's binary search compares
  labels.sort((a, b) => (a.label < b.label ? -1 : a.label > b.label ? 1 : 0));
  for (let i = 1; i < labels.length; i++) {
    if (labels[i].label === labels[i - 1].label) {
      throw new Error(`label ${labels[i].label} names two encodings`);
    }
  }
  for (const { label } of labels) {
    if (!/^[\x21-\x7e]+$/.test(label) || label !== label.toLowerCase()) {
      throw new Error(`label ${label} is not lowercase printable ASCII`);
    }
  }

  const longest = Math.max(...labels.map((l) => l.label.length));
  // the single-byte encodings, those with an index, follow UTF-8 and come before UTF-16BE and UTF-16LE
  const singleByte = encodings.filter((e) => e.index !== null);
  const utf16be = encodings.findIndex((e) => e.name === "utf-16be");
  const utf16le = encodings.findIndex((e) => e.name === "utf-16le");
  const multiByte = encodings.filter((e) => e.multiByte);
  if (encodings.slice(1, singleByte.length + 1).some((e) => e.index === null) ||
      utf16be !== singleByte.length + 1 || utf16le !== singleByte.length + 2 ||
      encodings.slice(utf16le + 1).some((e) => !e.multiByte) ||
      encodings.length !== singleByte.length + 3 + multiByte.length) {
    throw new Error(
      "expected UTF-8, the single-byte encodings, UTF-16BE, UTF-16LE and the multi-byte encodings, in that order",
    );
  }
  const lines = [];
  lines.push("unit Generated.EncodingData;");
  lines.push("");
  lines.push("{$I Shared.inc}");
  lines.push("");
  lines.push("// Generated by scripts/generate-encoding-data.js");
  lines.push(
    `// Source: whatwg/encoding ${commit} encodings.json and indexes.json`,
  );
  lines.push(
    "// (the Encoding Standard's labels, the index of each single-byte encoding, and the",
  );
  lines.push("// indexes the legacy multi-byte encodings' decoders read).");
  lines.push("");
  lines.push("interface");
  lines.push("");
  lines.push("const");
  lines.push(`  GeneratedEncodingDataCommit = ${pascalString(commit)};`);
  lines.push("");
  lines.push(
    "  // the encodings TextDecoder decodes: UTF-8 first, then the single-byte encodings, then UTF-16BE and UTF-16LE,",
  );
  lines.push("  // then the legacy multi-byte encodings");
  lines.push("  ENCODING_UTF8 = 0;");
  lines.push(`  ENCODING_SINGLE_BYTE_LAST = ${singleByte.length};`);
  lines.push(`  ENCODING_UTF16BE = ${utf16be};`);
  lines.push(`  ENCODING_UTF16LE = ${utf16le};`);
  for (const e of multiByte) {
    lines.push(`  ${encodingConstant(e.name)} = ${encodings.indexOf(e)};`);
  }
  lines.push(`  ENCODING_MULTI_BYTE_FIRST = ${utf16le + 1};`);
  lines.push(`  ENCODING_MULTI_BYTE_LAST = ${encodings.length - 1};`);
  lines.push(`  ENCODING_COUNT = ${encodings.length};`);
  lines.push("");
  lines.push(
    "  // each encoding's name, ASCII lowercased, as TextDecoder's encoding getter answers it",
  );
  lines.push(
    `  ENCODING_NAMES: array[0..${encodings.length - 1}] of string = (`,
  );
  encodings.forEach((e, i) => {
    lines.push(
      `    ${pascalString(e.name)}${i < encodings.length - 1 ? "," : ""}`,
    );
  });
  lines.push("  );");
  lines.push("");
  lines.push(`  ENCODING_LABEL_COUNT = ${labels.length};`);
  lines.push(
    "  // the longest label's length: a longer one, without ASCII whitespace at its ends, names none",
  );
  lines.push(`  ENCODING_LONGEST_LABEL = ${longest};`);
  lines.push("");
  lines.push(
    "  // every label of those encodings, sorted, and the encoding each one names",
  );
  lines.push(
    `  ENCODING_LABELS: array[0..${labels.length - 1}] of string = (`,
  );
  labels.forEach((l, i) => {
    lines.push(
      `    ${pascalString(l.label)}${i < labels.length - 1 ? "," : ""}`,
    );
  });
  lines.push("  );");
  lines.push(
    `  ENCODING_LABEL_TARGETS: array[0..${labels.length - 1}] of Byte = (`,
  );
  for (let i = 0; i < labels.length; i += 16) {
    const chunk = labels.slice(i, i + 16).map((l) => String(l.target));
    lines.push(
      `    ${chunk.join(", ")}${i + 16 < labels.length ? "," : ""}`,
    );
  }
  lines.push("  );");
  lines.push("");
  lines.push(
    "  // each single-byte encoding's index: the code point of each byte $80-$FF, 0 where its",
  );
  lines.push(
    "  // index has none (the decoder's error); bytes $00-$7F decode to themselves",
  );
  lines.push(
    `  SINGLE_BYTE_INDEXES: array[1..${singleByte.length}, 0..127] of Word = (`,
  );
  singleByte.forEach((e, k) => {
    lines.push(`    ( // ${e.name}`);
    for (let i = 0; i < 128; i += 8) {
      const chunk = e.index
        .slice(i, i + 8)
        .map((cp) => (cp === null ? "0" : hex4(cp)));
      lines.push(`      ${chunk.join(", ")}${i + 8 < 128 ? "," : ""}`);
    }
    lines.push(`    )${k < singleByte.length - 1 ? "," : ""}`);
  });
  lines.push("  );");
  lines.push("");
  const { gb18030, gb18030Ranges, big5, jis0208, jis0212, eucKr } = multiByteIndexes;
  lines.push(
    "  // the legacy multi-byte encodings' indexes (Encoding §5), each from its first pointer with a code point to its",
  );
  lines.push("  // last: the code point of each pointer, 0 where the index has none");
  lines.push("");
  pascalWordIndex(lines, ["index gb18030, which GBK's and gb18030's decoder read"], "INDEX_GB18030", gb18030);
  pascalArray(lines, ["index gb18030 ranges: each range's first pointer, ascending, and the code point it maps to"],
    "INDEX_GB18030_RANGE_POINTERS", 0, "Cardinal", gb18030Ranges.map((r) => r[0]));
  pascalArray(lines, [], "INDEX_GB18030_RANGE_CODE_POINTS", 0, "Cardinal", gb18030Ranges.map((r) => r[1]));
  pascalWordIndex(lines, [
    "index Big5: the low 16 bits of each pointer's code point; INDEX_BIG5_PLANE_2 marks those in plane 2",
  ], "INDEX_BIG5", big5);
  const plane2 = new Array(Math.ceil(big5.codePoints.length / 8)).fill(0);
  big5.codePoints.forEach((cp, k) => {
    if (cp !== null && cp > 0xffff) plane2[k >> 3] |= 1 << (k & 7);
  });
  pascalArray(lines, [
    "bit (pointer - Low(INDEX_BIG5)) and 7 of byte (pointer - Low(INDEX_BIG5)) shr 3 is set when index Big5 maps",
    "pointer to $20000 plus its INDEX_BIG5 entry",
  ], "INDEX_BIG5_PLANE_2", 0, "Byte", plane2);
  pascalWordIndex(lines, ["index jis0208, which EUC-JP's, ISO-2022-JP's and Shift_JIS's decoders read"],
    "INDEX_JIS0208", jis0208);
  pascalWordIndex(lines, ["index jis0212, which EUC-JP's decoder reads"], "INDEX_JIS0212", jis0212);
  pascalWordIndex(lines, ["index EUC-KR"], "INDEX_EUC_KR", eucKr);
  lines.push("implementation");
  lines.push("");
  lines.push("end.");
  lines.push("");
  return lines.join("\n");
}

async function main() {
  const { commit, outputFile } = parseArguments();
  if (!/^[0-9a-f]{40}$/.test(commit)) {
    throw new Error(`${commit} is not a full commit SHA`);
  }
  const [encodingsJson, indexesJson] = await Promise.all([
    download(commit, "encodings.json"),
    download(commit, "indexes.json"),
  ]);
  const indexes = JSON.parse(indexesJson);
  const encodings = selectEncodings(JSON.parse(encodingsJson), indexes);
  fs.writeFileSync(
    outputFile,
    generatePascal(commit, encodings, selectMultiByteIndexes(indexes)),
    "utf8",
  );
  console.log(
    `Wrote ${outputFile} (${encodings.length} encodings, ` +
    `${encodings.reduce((n, e) => n + e.labels.length, 0)} labels)`,
  );
}

main().catch((error) => {
  console.error(error.message);
  process.exit(1);
});
