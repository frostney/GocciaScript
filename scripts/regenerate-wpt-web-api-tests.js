#!/usr/bin/env node

// Maintainer-only adapter: normal runs execute the committed generated
// JavaScript suites and need neither Node.js nor the network.
//
// Downloads web-platform-tests' testharness.js tests for the web APIs at one
// revision and writes them into the given directory (tests/web-platform-tests)
// as GocciaTestRunner suites:
//
// - helpers/testharness.js: WPT's resources/testharness.js, unchanged after a
//   header naming the revision;
// - LICENSE.md: WPT's licence, which covers that file and the tests;
// - <WPT path>: for each test file run, a suite that holds the META scripts it
//   names and then the file itself, in the order WPT's own worker wrapper
//   (tools/serve/serve.py) loads them, and calls done() after them as that
//   wrapper does. helpers/wpt-harness.js turns each subtest into a runner test.
//
// Every .any.js file in each directory listed below is either run or left out
// with its reason, so a revision that adds a test file fails here until the
// file is placed in one list or the other.

const fs = require("fs");
const path = require("path");
const { downloadText } = require("./lib/resource-container");

// directory: the WPT directory whose .any.js files are classified.
// run: file name -> { variant, leftOutVariants } for the files run. A file whose variants only
//   split its subtests into ranges (?1-1000) runs once, whole; a variant that
//   selects what the file tests is named here, and the file runs under it;
//   each of its other variants is left out with its reason.
// leftOut: file name -> the reason it is not run.
const AREAS = [
  {
    directory: "encoding",
    run: {
      "api-basics.any.js": {},
      "api-invalid-label.any.js": {},
      "api-replacement-encodings.any.js": {},
      "api-surrogates-utf8.any.js": {},
      "encodeInto.any.js": {},
      "encodeInto-tail-unmodified.any.js": {},
      "iso-2022-jp-decoder.any.js": {},
      "single-byte-decoder.any.js": {
        variant: "?TextDecoder",
        leftOutVariants: { "?XMLHttpRequest": "XMLHttpRequest, which GocciaScript does not ship" },
      },
      "textdecoder-arguments.any.js": {},
      "textdecoder-byte-order-marks.any.js": {},
      "textdecoder-copy.any.js": {},
      "textdecoder-eof.any.js": {},
      "textdecoder-fatal.any.js": {},
      "textdecoder-fatal-single-byte.any.js": {},
      "textdecoder-fatal-streaming.any.js": {},
      "textdecoder-ignorebom.any.js": {},
      "textdecoder-labels.any.js": {},
      "textdecoder-mistakes.any.js": {},
      "textdecoder-streaming.any.js": {},
      "textdecoder-utf16-surrogates.any.js": {},
      "textencoder-constructor-non-utf.any.js": {},
      "textencoder-utf16-surrogates.any.js": {},
    },
    leftOut: {
      "idlharness.any.js": "idlharness.js fetches the IDL from wptserve",
      "replacement-encodings.any.js": "every subtest decodes through XMLHttpRequest, which GocciaScript does not ship",
      "unsupported-encodings.any.js": "every subtest decodes through XMLHttpRequest, which GocciaScript does not ship",
    },
  },
  {
    directory: "dom/events",
    run: {
      "AddEventListenerOptions-once.any.js": {},
      "AddEventListenerOptions-passive.any.js": {},
      "AddEventListenerOptions-signal.any.js": {},
      "Event-constructors.any.js": {},
      "Event-isTrusted.any.js": {},
      "EventTarget-add-remove-listener.any.js": {},
      "EventTarget-addEventListener.any.js": {},
      "EventTarget-constructible.any.js": {},
      "EventTarget-removeEventListener.any.js": {},
    },
    leftOut: {},
  },
  {
    directory: "dom/abort",
    run: {
      "abort-signal-any.any.js": {},
      "AbortSignal.any.js": {},
      "event.any.js": {},
      "timeout.any.js": {},
    },
    leftOut: {},
  },
  {
    directory: "html/webappapis/atob",
    run: {
      "base64.any.js": {},
    },
    leftOut: {},
  },
  {
    directory: "html/webappapis/microtask-queuing",
    run: {
      "queue-microtask-exceptions.any.js": {},
      "queue-microtask.any.js": {},
    },
    leftOut: {},
  },
  {
    directory: "html/webappapis/timers",
    run: {
      "clearinterval-from-callback.any.js": {},
      "cleartimeout-clearinterval.any.js": {},
      "missing-timeout-setinterval.any.js": {},
      "setinterval-settimeout-clamping.any.js": {},
      "zero-settimeout.any.js": {},
    },
    leftOut: {
      "evil-spec-example.any.js": "its timer handler is a string, which needs eval, and GocciaScript's hosts have none",
      "negative-setinterval.any.js": "its one subtest passes, and then a timer it set calls assert_unreached; a browser reports that to the global error event, which GocciaScript has not got (#2596), and GocciaTestRunner fails the file",
      "negative-settimeout.any.js": "its one subtest passes, and then a timer it set calls assert_unreached; a browser reports that to the global error event, which GocciaScript has not got (#2596), and GocciaTestRunner fails the file",
      "type-long-setinterval.any.js": "its one subtest passes, and then a timer it set calls assert_unreached; a browser reports that to the global error event, which GocciaScript has not got (#2596), and GocciaTestRunner fails the file",
      "type-long-settimeout.any.js": "its one subtest passes, and then a timer it set calls assert_unreached; a browser reports that to the global error event, which GocciaScript has not got (#2596), and GocciaTestRunner fails the file",
    },
  },
  {
    directory: "FileAPI",
    run: {
      "unicode.any.js": {},
    },
    leftOut: {
      "fileReader.any.js": "FileReader, which GocciaScript does not ship",
      "idlharness.any.js": "idlharness.js fetches the IDL from wptserve",
    },
  },
  {
    directory: "FileAPI/blob",
    run: {
      "Blob-array-buffer.any.js": {},
      "Blob-bytes.any.js": {},
      "Blob-constructor.any.js": {},
      "Blob-constructor-detached-buffer.any.js": {},
      "Blob-constructor-endings.any.js": {},
      "Blob-newobject.any.js": {},
      "Blob-slice.any.js": {},
      "Blob-slice-overflow.any.js": {},
      "Blob-text.any.js": {},
    },
    leftOut: {
      "Blob-stream.any.js": "Blob.prototype.stream() returns a ReadableStream, which GocciaScript does not ship (#1562)",
      "Blob-textStream.any.js": "Blob.prototype.textStream() returns a ReadableStream, which GocciaScript does not ship (#1562)",
    },
  },
  {
    directory: "FileAPI/file",
    run: {
      "File-constructor.any.js": {},
      "File-constructor-endings.any.js": {},
    },
    leftOut: {
      "send-file-formdata.any.js": "it uploads a File through FormData and fetch() to wptserve's echo-content.py; GocciaScript ships no FormData",
      "send-file-formdata-controls.any.js": "it uploads a File through FormData and fetch() to wptserve's echo-content.py; GocciaScript ships no FormData",
      "send-file-formdata-punctuation.any.js": "it uploads a File through FormData and fetch() to wptserve's echo-content.py; GocciaScript ships no FormData",
      "send-file-formdata-utf-8.any.js": "it uploads a File through FormData and fetch() to wptserve's echo-content.py; GocciaScript ships no FormData",
    },
  },
  {
    directory: "html/webappapis/structured-clone",
    run: {
      "structured-clone.any.js": {},
    },
    leftOut: {},
  },
];

// WPT support scripts replaced by a stand-in in helpers/, with the reason.
const STAND_INS = {
  "common/sab.js": {
    file: "helpers/common-sab.js",
    reason: "makes SharedArrayBuffers with their constructor, as GocciaScript has no WebAssembly.Memory",
  },
};

const SUBSET_VARIANT = /^\?\d+-(\d+|last)$/;

// The line that marks a suite as this script's, which it removes when the
// file is no longer run.
const GENERATED_MARK = "Generated by scripts/regenerate-wpt-web-api-tests.js";

if (process.argv.length !== 4) {
  console.error("Usage: regenerate-wpt-web-api-tests.js <wpt-revision> <output-directory>");
  process.exit(2);
}

const revision = process.argv[2];
const outputDirectory = path.resolve(process.argv[3]);
if (!/^[0-9a-f]{40}$/.test(revision)) {
  throw new Error(`Expected a full commit SHA, got ${revision}`);
}

const downloads = new Map();
function wptText(wptPath) {
  if (!downloads.has(wptPath)) {
    console.log(`Downloading ${wptPath}...`);
    downloads.set(
      wptPath,
      downloadText(`https://raw.githubusercontent.com/web-platform-tests/wpt/${revision}/${wptPath}`),
    );
  }
  return downloads.get(wptPath);
}

// GitHub's API lists a directory. Unauthenticated, it allows few requests an
// hour, so a GITHUB_TOKEN in the environment is sent when there is one.
async function anyFilesIn(directory) {
  const headers = { "User-Agent": "regenerate-wpt-web-api-tests", Accept: "application/vnd.github+json" };
  if (process.env.GITHUB_TOKEN) {
    headers.Authorization = `Bearer ${process.env.GITHUB_TOKEN}`;
  }
  const response = await fetch(
    `https://api.github.com/repos/web-platform-tests/wpt/contents/${directory}?ref=${revision}`,
    { headers },
  );
  if (!response.ok) {
    throw new Error(`HTTP ${response.status} listing ${directory}`);
  }
  return (await response.json())
    .filter((entry) => entry.type === "file" && entry.name.endsWith(".any.js"))
    .map((entry) => entry.name);
}

// "// META: key=value" lines, which WPT reads from the top of the file.
function metaOf(source) {
  const meta = [];
  for (const line of source.split("\n")) {
    const match = /^\/\/ META: ([a-z]+)=(.*)$/.exec(line.trimEnd());
    if (!match) {
      break;
    }
    meta.push([match[1], match[2]]);
  }
  return meta;
}

// Whether a script's code starts with a "use strict" directive, after its
// comments and blank lines.
function isStrict(source) {
  const code = source.replace(/^(?:\s+|\/\/[^\n]*\n|\/\*[\s\S]*?\*\/)*/, "");
  return /^(['"])use strict\1\s*(?:;|\n)/.test(code);
}

// A META script path is absolute from the WPT root, or relative to the test.
function resolveScript(testPath, script) {
  return script.startsWith("/")
    ? script.slice(1)
    : path.posix.normalize(path.posix.join(path.posix.dirname(testPath), script));
}

async function suiteFor(testPath, options) {
  const source = await wptText(testPath);
  const meta = metaOf(source);
  const variants = meta.filter(([key]) => key === "variant").map(([, value]) => value);
  const variant = options.variant ?? "";
  if (variant !== "" && !variants.includes(variant)) {
    throw new Error(`${testPath} has no variant ${variant}`);
  }
  const leftOutVariants = options.leftOutVariants ?? {};
  const unplaced = variants.filter((value) =>
    value !== variant && !(value in leftOutVariants) && !(variant === "" && SUBSET_VARIANT.test(value)));
  if (unplaced.length > 0) {
    throw new Error(`${testPath}: run or leave out its variants ${unplaced.join(", ")}`);
  }
  const name = `${testPath}${variant}`;
  const depth = testPath.split("/").length - 1;
  const helpers = `${"../".repeat(depth)}helpers`;

  const parts = [];
  for (const [key, value] of meta) {
    if (key === "title") {
      parts.push(`self.META_TITLE = ${JSON.stringify(value)};`);
    } else if (key === "script") {
      const scriptPath = resolveScript(testPath, value);
      const standIn = STAND_INS[scriptPath];
      parts.push(standIn
        ? `// /${scriptPath}, replaced by ${standIn.file}: it ${standIn.reason}.\n` +
          fs.readFileSync(path.join(outputDirectory, standIn.file), "utf8").trimEnd()
        : `// /${scriptPath}\n${(await wptText(scriptPath)).trimEnd()}`);
    }
  }
  parts.push(`// /${testPath}\n${source.trimEnd()}`);

  // A directive is only one at the start of the callback's body, so the suite
  // states it there for a strict test file; the support scripts before the
  // file then run as strict code too.
  const strictLine = isStrict(source)
    ? `"use strict"; // the test file is strict code\n`
    : "";
  const locationLine = variants.length > 0
    ? `// The file reads its variant from location.search, as WPT serves it.\nself.location = { search: ${JSON.stringify(variant)} };\n\n`
    : "";

  return {
    file: testPath,
    source: `/*---
description: web-platform-tests ${name}
---*/

// ${GENERATED_MARK} from web-platform-tests
// revision ${revision}.
// Do not edit: a subtest that is expected not to pass is listed in
// helpers/expectations.js.
//
// The suite is a classic script, as WPT's worker wrapper loads the test.
// Once helpers/wpt-harness.js has loaded testharness.js, it runs the META
// scripts the test file names and then the file itself, in one scope that is
// strict code only when the test file is, and calls done() after them as that
// wrapper does. A subtest declared from then on is reported as late.
import(${JSON.stringify(`${helpers}/wpt-harness.js`)}).then((harness) => {
${strictLine}${locationLine}${parts.join("\n\n")}

harness.endLoading();
done();
describe(${JSON.stringify(`web-platform-tests ${name}`)}, () => harness.wptSubtests(${JSON.stringify(name)}));
});
`,
  };
}

// Every file is built before any is written, so a failed download leaves all
// of them at the revision they were at.
async function main() {
  const files = [];
  const harness = await wptText("resources/testharness.js");
  files.push({
    file: "helpers/testharness.js",
    source: `// web-platform-tests resources/testharness.js at revision ${revision},
// written by scripts/regenerate-wpt-web-api-tests.js. Do not edit.

${harness}`,
  });
  files.push({ file: "LICENSE.md", source: await downloadText(
    `https://raw.githubusercontent.com/web-platform-tests/wpt/${revision}/LICENSE.md`,
  ) });

  let run = 0;
  for (const area of AREAS) {
    const listed = new Set([...Object.keys(area.run), ...Object.keys(area.leftOut)]);
    const present = await anyFilesIn(area.directory);
    const unlisted = present.filter((file) => !listed.has(file));
    const missing = [...listed].filter((file) => !present.includes(file));
    if (unlisted.length > 0 || missing.length > 0) {
      throw new Error(
        `${area.directory}: classify ${unlisted.join(", ") || "nothing"}; ` +
        `no longer present: ${missing.join(", ") || "nothing"}`,
      );
    }
    for (const [file, options] of Object.entries(area.run)) {
      files.push(await suiteFor(`${area.directory}/${file}`, options));
      run += 1;
    }
  }

  for (const { file, source } of files) {
    const outputPath = path.join(outputDirectory, file);
    fs.mkdirSync(path.dirname(outputPath), { recursive: true });
    fs.writeFileSync(outputPath, source, "utf8");
  }

  // A suite this script wrote for a file it no longer runs is removed, so the
  // suites on disk are exactly the files run.
  const written = new Set(files.map(({ file }) => path.join(outputDirectory, file)));
  let removed = 0;
  for (const area of AREAS) {
    const directory = path.join(outputDirectory, area.directory);
    for (const entry of fs.readdirSync(directory)) {
      const suitePath = path.join(directory, entry);
      if (!written.has(suitePath) && entry.endsWith(".js") &&
          fs.readFileSync(suitePath, "utf8").includes(GENERATED_MARK)) {
        fs.unlinkSync(suitePath);
        removed += 1;
      }
    }
  }
  console.log(`Wrote ${run} suites and helpers/testharness.js to ${outputDirectory}, removed ${removed} suites no longer run`);
}

main().catch((error) => {
  console.error(error.message);
  process.exit(1);
});
