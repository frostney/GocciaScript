#!/usr/bin/env node
/*
 * Writes source/shared/WindowsManifest.res, the application manifest every
 * GocciaScript program on Windows embeds (FileUtils links it). The manifest
 * declares the program long-path aware, so where the system enables long
 * paths (the LongPathsEnabled policy) its file calls take paths of 260
 * characters and more (#2904). It changes nothing else: no execution level,
 * no supported-OS list, no DPI awareness.
 *
 *   node scripts/generate-windows-manifest.js           regenerate the resource
 *   node scripts/generate-windows-manifest.js --check   exit 1 when it is stale
 *
 * Needs fpcres, which compiles the resource script into the resource.
 */

const fs = require("fs");
const os = require("os");
const path = require("path");
const { execFileSync } = require("child_process");

const REPO_ROOT = path.resolve(__dirname, "..");
const OUTPUT = path.join(REPO_ROOT, "source", "shared", "WindowsManifest.res");

// RT_MANIFEST (24), CREATEPROCESS_MANIFEST_RESOURCE_ID (1): the manifest the
// loader reads for an executable.
const RESOURCE_ID = 1;
const RT_MANIFEST = 24;

const MANIFEST = `<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<assembly xmlns="urn:schemas-microsoft-com:asm.v1" manifestVersion="1.0">
  <application xmlns="urn:schemas-microsoft-com:asm.v3">
    <windowsSettings xmlns:ws2="http://schemas.microsoft.com/SMI/2016/WindowsSettings">
      <ws2:longPathAware>true</ws2:longPathAware>
    </windowsSettings>
  </application>
</assembly>
`;

function generate(outputFile) {
  const directory = fs.mkdtempSync(path.join(os.tmpdir(), "goccia-windows-manifest-"));
  try {
    const manifestFile = path.join(directory, "goccia.manifest");
    const scriptFile = path.join(directory, "manifest.rc");
    fs.writeFileSync(manifestFile, MANIFEST, "utf8");
    fs.writeFileSync(scriptFile, `${RESOURCE_ID} ${RT_MANIFEST} "${manifestFile.replaceAll("\\", "\\\\")}"\n`, "utf8");
    execFileSync("fpcres", ["-of", "res", scriptFile, "-o", outputFile], { stdio: "inherit" });
  } finally {
    fs.rmSync(directory, { recursive: true, force: true });
  }
}

if (process.argv.includes("--check")) {
  const directory = fs.mkdtempSync(path.join(os.tmpdir(), "goccia-windows-manifest-check-"));
  try {
    const fresh = path.join(directory, "WindowsManifest.res");
    generate(fresh);
    if (!fs.existsSync(OUTPUT) || !fs.readFileSync(fresh).equals(fs.readFileSync(OUTPUT))) {
      console.error(`${path.relative(REPO_ROOT, OUTPUT)} is stale: run node scripts/generate-windows-manifest.js`);
      process.exitCode = 1;
    } else {
      console.log(`${path.relative(REPO_ROOT, OUTPUT)} is current.`);
    }
  } finally {
    fs.rmSync(directory, { recursive: true, force: true });
  }
} else {
  generate(OUTPUT);
  console.log(`Wrote ${path.relative(REPO_ROOT, OUTPUT)}`);
}
