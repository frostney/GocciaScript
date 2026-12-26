#!/usr/bin/env node
/*
 * Writes source/shared/WindowsManifest.res, the application manifest every
 * program that links Goccia.FileUtils embeds on Windows (every shipped GocciaScript
 * program does). The manifest
 * declares the program long-path aware, so where the system enables long
 * paths (the LongPathsEnabled policy) its file calls take paths of 260
 * characters and more (#2904). It changes nothing else: no execution level,
 * no supported-OS list, no DPI awareness.
 *
 *   node scripts/generate-windows-manifest.js           regenerate the resource
 *   node scripts/generate-windows-manifest.js --check   exit 1 when it is stale
 *
 * The resource is written directly in the 32-bit Windows .res format (the one
 * fpcres and rc.exe write), so neither needs a resource compiler.
 */

const fs = require("fs");
const path = require("path");

const REPO_ROOT = path.resolve(__dirname, "..");
const OUTPUT = path.join(REPO_ROOT, "source", "shared", "WindowsManifest.res");

// RT_MANIFEST (24), CREATEPROCESS_MANIFEST_RESOURCE_ID (1): the manifest the
// loader reads for an executable.
const RT_MANIFEST = 24;
const RESOURCE_ID = 1;
// MOVEABLE | PURE, as resource compilers mark a manifest; en-US
const MEMORY_FLAGS = 0x1010;
const LANGUAGE_ID = 0x0409;
const HEADER_SIZE = 32;

const MANIFEST = `<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<assembly xmlns="urn:schemas-microsoft-com:asm.v1" manifestVersion="1.0">
  <application xmlns="urn:schemas-microsoft-com:asm.v3">
    <windowsSettings xmlns:ws2="http://schemas.microsoft.com/SMI/2016/WindowsSettings">
      <ws2:longPathAware>true</ws2:longPathAware>
    </windowsSettings>
  </application>
</assembly>
`;

// One resource header: sizes, then the type and the name as ordinals
// (0xFFFF followed by the number), then the fixed fields.
function header(dataSize, type, name, memoryFlags, languageId) {
  const bytes = Buffer.alloc(HEADER_SIZE);
  bytes.writeUInt32LE(dataSize, 0);
  bytes.writeUInt32LE(HEADER_SIZE, 4);
  bytes.writeUInt16LE(0xffff, 8);
  bytes.writeUInt16LE(type, 10);
  bytes.writeUInt16LE(0xffff, 12);
  bytes.writeUInt16LE(name, 14);
  bytes.writeUInt32LE(0, 16); // DataVersion
  bytes.writeUInt16LE(memoryFlags, 20);
  bytes.writeUInt16LE(languageId, 22);
  bytes.writeUInt32LE(0, 24); // Version
  bytes.writeUInt32LE(0, 28); // Characteristics
  return bytes;
}

function resourceBytes() {
  const data = Buffer.from(MANIFEST, "utf8");
  // a .res file starts with an empty entry that marks it as 32-bit
  return Buffer.concat([
    header(0, 0, 0, 0, 0),
    header(data.length, RT_MANIFEST, RESOURCE_ID, MEMORY_FLAGS, LANGUAGE_ID),
    data,
  ]);
}

const bytes = resourceBytes();
const shown = path.relative(REPO_ROOT, OUTPUT);
if (process.argv.includes("--check")) {
  if (!fs.existsSync(OUTPUT) || !fs.readFileSync(OUTPUT).equals(bytes)) {
    console.error(`${shown} is stale: run node scripts/generate-windows-manifest.js`);
    process.exitCode = 1;
  } else {
    console.log(`${shown} is current.`);
  }
} else {
  fs.writeFileSync(OUTPUT, bytes);
  console.log(`Wrote ${shown}`);
}
