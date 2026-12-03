#!/usr/bin/env node

// Generates source/generated/Generated.EncodingData.pas: the WHATWG Encoding
// Standard's labels for the encodings TextDecoder decodes (UTF-8 and the
// single-byte encodings, §4.2 and §9) and each single-byte encoding's index,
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
// too. UTF-16BE and UTF-16LE have no index: the host decodes them.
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
  return [utf8, ...singleByte, userDefined, utf16be, utf16le].map((e) => {
    const name = e.name.toLowerCase();
    if (e === utf8 || e === utf16be || e === utf16le) return { name, labels: e.labels, index: null };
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

function pascalString(s) {
  return `'${s.replace(/'/g, "''")}'`;
}

function hex4(n) {
  return `$${n.toString(16).toUpperCase().padStart(4, "0")}`;
}

function generatePascal(commit, encodings) {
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
  if (encodings.slice(1, singleByte.length + 1).some((e) => e.index === null) ||
      utf16be !== singleByte.length + 1 || utf16le !== singleByte.length + 2 ||
      encodings.length !== singleByte.length + 3) {
    throw new Error("expected UTF-8, the single-byte encodings, UTF-16BE and UTF-16LE, in that order");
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
    "// (the Encoding Standard's labels, and the index of each single-byte encoding).",
  );
  lines.push("");
  lines.push("interface");
  lines.push("");
  lines.push("const");
  lines.push(`  GeneratedEncodingDataCommit = ${pascalString(commit)};`);
  lines.push("");
  lines.push(
    "  // the encodings TextDecoder decodes: UTF-8 first, then the single-byte encodings, then UTF-16BE and UTF-16LE",
  );
  lines.push("  ENCODING_UTF8 = 0;");
  lines.push(`  ENCODING_SINGLE_BYTE_LAST = ${singleByte.length};`);
  lines.push(`  ENCODING_UTF16BE = ${utf16be};`);
  lines.push(`  ENCODING_UTF16LE = ${utf16le};`);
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
  const encodings = selectEncodings(
    JSON.parse(encodingsJson),
    JSON.parse(indexesJson),
  );
  fs.writeFileSync(outputFile, generatePascal(commit, encodings), "utf8");
  console.log(
    `Wrote ${outputFile} (${encodings.length} encodings, ` +
    `${encodings.reduce((n, e) => n + e.labels.length, 0)} labels)`,
  );
}

main().catch((error) => {
  console.error(error.message);
  process.exit(1);
});
