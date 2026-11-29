#!/usr/bin/env node

// Generates source/generated/Generated.IDNAData.pas: the UTS #46 IDNA Mapping
// Table (statuses and mappings) and the character properties UTS #46's
// validity criteria read (General_Category=Mark, Bidi_Class for CheckBidi and
// Joining_Type for CheckJoiners), for one Unicode version.

const fs = require("fs");
const path = require("path");
const { downloadText } = require("./lib/resource-container");

const REPO_ROOT = path.resolve(__dirname, "..");
const DEFAULT_UNICODE_VERSION = "17.0.0";
const DEFAULT_OUTPUT = path.join(
  REPO_ROOT,
  "source",
  "generated",
  "Generated.IDNAData.pas",
);

// Range kinds, in the top three bits of each IDNA_RANGE_DATA entry.
const KIND_VALID = 0; // valid, and deviation (Nontransitional_Processing)
const KIND_IGNORED = 1;
const KIND_DISALLOWED = 2;
const KIND_MAPPED_DELTA = 3; // one code point, mapped to itself plus a delta
const KIND_MAPPED_POOL = 4; // mapped to code units in IDNA_MAPPING_CODE_UNITS
const KIND_SHIFT = 29;
const DELTA_BIAS = 0x800000;
const POOL_LENGTH_BITS = 8;

// The Bidi_Class values RFC 5893 names; every other class is 0.
const BIDI_CLASSES = ["L", "R", "AL", "AN", "EN", "ES", "CS", "ET", "ON", "BN", "NSM"];
// The Joining_Type values RFC 5892 Appendix A.1 names; U and C are 0.
const JOINING_TYPES = ["L", "D", "R", "T"];
const MARK_CATEGORIES = new Set(["Mn", "Mc", "Me"]);
const MAX_CODE_POINT = 0x10ffff;

function parseArguments() {
  if (process.argv.length > 4) {
    throw new Error(
      "Usage: node scripts/generate-idna-data.js [unicode-version] [output-file]",
    );
  }
  return {
    unicodeVersion: process.argv[2] || DEFAULT_UNICODE_VERSION,
    outputFile: process.argv[3] ? path.resolve(process.argv[3]) : DEFAULT_OUTPUT,
  };
}

async function download(version, name) {
  const url = `https://www.unicode.org/Public/${version}/${name}`;
  console.log(`Downloading ${name}...`);
  return downloadText(url);
}

function parseRange(text) {
  const bounds = text.trim().split("..").map((item) => parseInt(item, 16));
  return [bounds[0], bounds.length === 1 ? bounds[0] : bounds[1]];
}

function dataLines(text) {
  const lines = [];
  for (const rawLine of text.split(/\r?\n/)) {
    const line = rawLine.replace(/#.*/, "").trim();
    if (line) {
      lines.push(line.split(";").map((part) => part.trim()));
    }
  }
  return lines;
}

function utf16CodeUnits(codePoint) {
  if (codePoint <= 0xffff) {
    return [codePoint];
  }
  const supplementary = codePoint - 0x10000;
  return [0xd800 + (supplementary >> 10), 0xdc00 + (supplementary & 0x3ff)];
}

// UTS #46 §5: each line is a range, a status and, for mapped and deviation,
// a mapping. Deviation code points are valid under Nontransitional_Processing,
// the only processing the URL Standard uses, so their mapping is not kept.
function parseMappingTable(text) {
  const ranges = [];
  const codeUnits = [];
  const poolOffsets = new Map();
  const valid = [];
  let expected = 0;
  for (const fields of dataLines(text)) {
    const [first, last] = parseRange(fields[0]);
    if (first !== expected) {
      throw new Error(`IdnaMappingTable.txt skips from U+${expected.toString(16)}`);
    }
    expected = last + 1;
    const status = fields[1];
    let kind;
    let payload = 0;
    if (status === "valid" || status === "deviation") {
      kind = KIND_VALID;
      valid.push([first, last]);
    } else if (status === "ignored") {
      kind = KIND_IGNORED;
    } else if (status === "disallowed") {
      kind = KIND_DISALLOWED;
    } else if (status === "mapped") {
      const mapping = fields[2].split(/\s+/).map((item) => parseInt(item, 16));
      if (first === last && mapping.length === 1) {
        kind = KIND_MAPPED_DELTA;
        payload = mapping[0] - first + DELTA_BIAS;
      } else {
        const units = mapping.flatMap(utf16CodeUnits);
        const key = units.join(",");
        if (!poolOffsets.has(key)) {
          poolOffsets.set(key, codeUnits.length);
          codeUnits.push(...units);
        }
        if (units.length >= 1 << POOL_LENGTH_BITS) {
          throw new Error(`Mapping of U+${first.toString(16)} is too long`);
        }
        kind = KIND_MAPPED_POOL;
        payload = (poolOffsets.get(key) << POOL_LENGTH_BITS) | units.length;
      }
    } else {
      throw new Error(`Unknown IDNA status ${status}`);
    }
    // Adjacent code points with the same kind and payload share a range: a
    // delta maps each to itself plus the delta, a pool entry to one text.
    const previous = ranges[ranges.length - 1];
    if (previous && previous.kind === kind && previous.payload === payload) {
      continue;
    }
    ranges.push({ start: first, kind, payload });
  }
  if (expected !== MAX_CODE_POINT + 1) {
    throw new Error("IdnaMappingTable.txt does not reach U+10FFFF");
  }
  return { ranges, codeUnits, valid };
}

// The @missing lines name a default by its long alias, the data lines by
// the short one.
const LONG_ALIASES = {
  Left_To_Right: "L",
  Right_To_Left: "R",
  Arabic_Letter: "AL",
  European_Terminator: "ET",
  Non_Joining: "U",
  Unassigned: "Cn",
};

// A UCD property file as a code point -> value map, defaults from its
// @missing lines first.
function parseProperty(text, defaultValue) {
  const values = new Array(MAX_CODE_POINT + 1).fill(defaultValue);
  for (const rawLine of text.split(/\r?\n/)) {
    const missing = /^#\s*@missing:\s*([0-9A-F.]+)\s*;\s*([A-Za-z_]+)/.exec(rawLine);
    if (missing) {
      const [first, last] = parseRange(missing[1]);
      for (let codePoint = first; codePoint <= last; codePoint += 1) {
        values[codePoint] = LONG_ALIASES[missing[2]] || missing[2];
      }
    }
  }
  for (const fields of dataLines(text)) {
    const [first, last] = parseRange(fields[0]);
    for (let codePoint = first; codePoint <= last; codePoint += 1) {
      values[codePoint] = fields[1];
    }
  }
  return values;
}

// One byte per code point: the Bidi_Class index in the low four bits, the
// Joining_Type index in the next three, and General_Category=Mark in the top
// bit. Only valid code points are read, so the others take whichever value
// keeps the range table shortest.
function buildPropertyRanges(valid, bidi, joining, category) {
  const isValid = new Uint8Array(MAX_CODE_POINT + 1);
  for (const [first, last] of valid) {
    isValid.fill(1, first, last + 1);
  }
  const starts = [];
  const values = [];
  for (let codePoint = 0; codePoint <= MAX_CODE_POINT; codePoint += 1) {
    if (!isValid[codePoint]) {
      continue;
    }
    const value = (BIDI_CLASSES.indexOf(bidi[codePoint]) + 1) |
      ((JOINING_TYPES.indexOf(joining[codePoint]) + 1) << 4) |
      (MARK_CATEGORIES.has(category[codePoint]) ? 0x80 : 0);
    if (values.length === 0 || values[values.length - 1] !== value) {
      starts.push(values.length === 0 ? 0 : codePoint);
      values.push(value);
    }
  }
  return { starts, values };
}

function pascalNumber(value) {
  return `$${value.toString(16).toUpperCase()}`;
}

function emitArray(lines, name, type, values, perLine = 12) {
  lines.push(`  ${name}: array[0..${values.length - 1}] of ${type} = (`);
  for (let start = 0; start < values.length; start += perLine) {
    const row = values.slice(start, start + perLine).map(pascalNumber);
    const suffix = start + perLine < values.length ? "," : "";
    lines.push(`    ${row.join(", ")}${suffix}`);
  }
  lines.push("  );");
}

function generatePascal(version, table, properties) {
  const lines = [
    "unit Generated.IDNAData;",
    "",
    "{$I Shared.inc}",
    "",
    "// Generated by scripts/generate-idna-data.js",
    `// Source: Unicode ${version} idna/IdnaMappingTable.txt (UTS #46 §5) and`,
    "// ucd/extracted DerivedBidiClass.txt, DerivedJoiningType.txt and",
    "// DerivedGeneralCategory.txt.",
    "",
    "interface",
    "",
    "type",
    "  // UTS #46 §5 status under Nontransitional_Processing: deviation is valid.",
    "  TIDNAStatus = (idnaValid, idnaIgnored, idnaMapped, idnaDisallowed);",
    "",
    "const",
    `  GeneratedIDNADataVersion = '${version}';`,
    "",
    "  // IDNAProperties: Bidi_Class (RFC 5893) in bits 0-3, 0 for a class it",
    "  // does not name",
    ...BIDI_CLASSES.map((name, index) =>
      `  IDNA_BIDI_${name} = ${index + 1};`),
    "  IDNA_BIDI_MASK = $0F;",
    "  // Joining_Type (RFC 5892 Appendix A.1) in bits 4-6, 0 for U and C",
    ...JOINING_TYPES.map((name, index) =>
      `  IDNA_JOINING_${name} = ${(index + 1) << 4};`),
    "  IDNA_JOINING_MASK = $70;",
    "  // General_Category=Mark",
    "  IDNA_MARK = $80;",
    "",
    "// The status of ACodePoint and, when it is mapped, what it maps to.",
    "function IDNAStatus(const ACodePoint: Cardinal;",
    "  out AMapping: string): TIDNAStatus;",
    "// The properties of a code point whose status is valid; meaningless for",
    "// any other code point.",
    "function IDNAProperties(const ACodePoint: Cardinal): Byte;",
    "",
    "implementation",
    "",
    "const",
    `  KIND_SHIFT = ${KIND_SHIFT};`,
    `  PAYLOAD_MASK = ${pascalNumber((1 << KIND_SHIFT) - 1)};`,
    `  DELTA_BIAS = ${pascalNumber(DELTA_BIAS)};`,
    `  POOL_LENGTH_BITS = ${POOL_LENGTH_BITS};`,
    "",
  ];
  emitArray(lines, "IDNA_RANGE_STARTS", "Cardinal",
    table.ranges.map((range) => range.start));
  emitArray(lines, "IDNA_RANGE_DATA", "Cardinal",
    table.ranges.map((range) => ((range.kind << KIND_SHIFT) | range.payload) >>> 0));
  emitArray(lines, "IDNA_MAPPING_CODE_UNITS", "Word", table.codeUnits);
  emitArray(lines, "IDNA_PROPERTY_STARTS", "Cardinal", properties.starts);
  emitArray(lines, "IDNA_PROPERTY_VALUES", "Byte", properties.values, 16);

  lines.push(`
// The index of the last entry of AStarts at or below ACodePoint; AStarts
// begins at 0, so there is one.
function FindRange(const ACodePoint: Cardinal;
  const AStarts: array of Cardinal): Integer;
var
  LowIndex, HighIndex, MiddleIndex: Integer;
begin
  LowIndex := 0;
  HighIndex := High(AStarts);
  while LowIndex < HighIndex do
  begin
    MiddleIndex := LowIndex + (HighIndex - LowIndex + 1) div 2;
    if AStarts[MiddleIndex] <= ACodePoint then
      LowIndex := MiddleIndex
    else
      HighIndex := MiddleIndex - 1;
  end;
  Result := LowIndex;
end;

function CodePointText(const ACodePoint: Cardinal): string;
begin
  if ACodePoint <= $FFFF then
    Result := Char(ACodePoint)
  else
    Result := Char($D800 + ((ACodePoint - $10000) shr 10)) +
      Char($DC00 + ((ACodePoint - $10000) and $3FF));
end;

function IDNAStatus(const ACodePoint: Cardinal;
  out AMapping: string): TIDNAStatus;
var
  Data, Payload, Offset, Count, I: Cardinal;
begin
  AMapping := '';
  if ACodePoint > $10FFFF then
    Exit(idnaDisallowed);
  Data := IDNA_RANGE_DATA[FindRange(ACodePoint, IDNA_RANGE_STARTS)];
  Payload := Data and PAYLOAD_MASK;
  case Data shr KIND_SHIFT of
    ${KIND_VALID}:
      Result := idnaValid;
    ${KIND_IGNORED}:
      Result := idnaIgnored;
    ${KIND_MAPPED_DELTA}:
      begin
        Result := idnaMapped;
        AMapping := CodePointText(Cardinal(Int64(ACodePoint) + Int64(Payload) -
          DELTA_BIAS));
      end;
    ${KIND_MAPPED_POOL}:
      begin
        Result := idnaMapped;
        Offset := Payload shr POOL_LENGTH_BITS;
        Count := Payload and ((1 shl POOL_LENGTH_BITS) - 1);
        SetLength(AMapping, Count);
        for I := 0 to Count - 1 do
          AMapping[I + 1] := Char(IDNA_MAPPING_CODE_UNITS[Offset + I]);
      end;
  else
    Result := idnaDisallowed;
  end;
end;

function IDNAProperties(const ACodePoint: Cardinal): Byte;
begin
  if ACodePoint > $10FFFF then
    Exit(0);
  Result := IDNA_PROPERTY_VALUES[FindRange(ACodePoint, IDNA_PROPERTY_STARTS)];
end;

end.`);
  return `${lines.join("\n")}\n`;
}

async function main() {
  const { unicodeVersion, outputFile } = parseArguments();
  const [mappingTable, bidiClass, joiningType, generalCategory] =
    await Promise.all([
      download(unicodeVersion, "idna/IdnaMappingTable.txt"),
      download(unicodeVersion, "ucd/extracted/DerivedBidiClass.txt"),
      download(unicodeVersion, "ucd/extracted/DerivedJoiningType.txt"),
      download(unicodeVersion, "ucd/extracted/DerivedGeneralCategory.txt"),
    ]);
  const table = parseMappingTable(mappingTable);
  const properties = buildPropertyRanges(
    table.valid,
    parseProperty(bidiClass, "L"),
    parseProperty(joiningType, "U"),
    parseProperty(generalCategory, "Cn"),
  );
  fs.writeFileSync(
    outputFile,
    generatePascal(unicodeVersion, table, properties),
    "utf8",
  );
  console.log(
    `Wrote ${outputFile} (${table.ranges.length} mapping ranges, ` +
    `${table.codeUnits.length} mapping code units, ` +
    `${properties.starts.length} property ranges)`,
  );
}

main().catch((error) => {
  console.error(error.message);
  process.exit(1);
});
