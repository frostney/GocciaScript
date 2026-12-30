#!/usr/bin/env bun
/**
 * Writes the npm package to a directory `npm pack` and `npm publish` take
 * (docs/webassembly.md#the-npm-package):
 *
 *   bun scripts/build.ts --version <version> --wasm <directory> --out <directory>
 *
 * `--wasm` is an extracted `wasm32-wasip1` release archive, or any directory
 * with its `GocciaRunner.wasm` and `icu/icudt<major>l.dat`: the package carries
 * those bytes unchanged.
 */

import { execFileSync } from "node:child_process";
import {
  copyFileSync,
  mkdirSync,
  mkdtempSync,
  readdirSync,
  readFileSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import path from "node:path";
import { parseArgs } from "node:util";
import { brotliCompressSync, constants } from "node:zlib";
import { build, type Plugin } from "esbuild";

const root = path.resolve(import.meta.dirname, "..");
const repository = path.resolve(root, "../..");
const source = (name: string) => path.join(root, "src", name);

const { values } = parseArgs({
  options: {
    version: { type: "string" },
    wasm: { type: "string" },
    out: { type: "string" },
  },
});
if (!values.version || !values.wasm || !values.out)
  throw new Error("--version, --wasm and --out are needed");
const { version } = values;
if (!/^\d+\.\d+\.\d+(?:-[0-9A-Za-z.-]+)?$/.test(version))
  throw new Error(`--version ${version} is not a version such as 0.22.0`);
const wasmDirectory = path.resolve(values.wasm);
const out = path.resolve(values.out);

const icuDirectory = path.join(wasmDirectory, "icu");
const icuFiles = readdirSync(icuDirectory);
if (icuFiles.length !== 1 || !/^icudt\d+l\.dat$/.test(icuFiles[0]))
  throw new Error(
    `${icuDirectory} holds ${icuFiles}, not one icudt<major>l.dat`,
  );
const [icuFile] = icuFiles;

rmSync(out, { recursive: true, force: true });
mkdirSync(out, { recursive: true });
const inOut = (name: string) => path.join(out, name);

const constantsOf = (worker = "") => ({
  ICU_DATA_FILE: JSON.stringify(icuFile),
  ICU_DATA_PATH: JSON.stringify(`./${icuFile}`),
  PACKAGE_VERSION: JSON.stringify(version),
  WORKER_SOURCE: JSON.stringify(worker),
});

/** The package's own entries as its other entries import them: they stay
 *  imports, by the package's name. */
const packageEntries: Record<string, string> = {
  "./main.package": "gocciascript",
  "./just-bash.package": "gocciascript/just-bash",
};
const keepPackageEntries: Plugin = {
  name: "package-entries",
  setup({ onResolve }) {
    onResolve({ filter: /\.package$/ }, (args) => ({
      path: packageEntries[args.path],
      external: true,
    }));
  },
};

/** What a bundle of a CommonJS file calls for Node's own modules. */
const REQUIRE =
  'import { createRequire } from "node:module"; const require = createRequire(import.meta.url);';

async function bundle(
  entry: string,
  options: {
    platform: "node" | "browser";
    worker?: string;
    commonJs?: boolean;
  },
): Promise<string> {
  const result = await build({
    entryPoints: [source(entry)],
    bundle: true,
    write: false,
    target: options.platform === "node" ? "node22.12" : "es2022",
    platform: options.platform,
    format: options.worker === undefined ? "iife" : "esm",
    minifySyntax: true,
    minifyWhitespace: options.worker === undefined,
    define: {
      ...constantsOf(options.worker),
      // scripts/lib/wasi-fetch-device.js finds its helper beside itself
      __dirname: "import.meta.dirname",
    },
    banner: { js: options.commonJs ? REQUIRE : "" },
    external: ["eve", "just-bash", "./GocciaRunner.wasm.js", "./icu-data.js"],
    plugins: [keepPackageEntries],
    logLevel: "warning",
  });
  return result.outputFiles[0].text;
}

const nodeWorker = await bundle("worker.node.ts", { platform: "node" });
const browserWorker = await bundle("worker.browser.ts", {
  platform: "browser",
});
const files: Record<string, string> = {
  "index.js": await bundle("node.ts", { platform: "node", worker: nodeWorker }),
  "browser.js": await bundle("browser.ts", {
    platform: "browser",
    worker: browserWorker,
  }),
  "just-bash.js": await bundle("just-bash.ts", {
    platform: "browser",
    worker: "",
  }),
  "eve.js": await bundle("eve.ts", { platform: "node", worker: "" }),
  "cli.js": await bundle("cli.ts", {
    platform: "node",
    worker: "",
    commonJs: true,
  }),
  "wasi-fetch-device-request.mjs": await bundle(
    "../../../scripts/lib/wasi-fetch-device-request.mjs",
    { platform: "node", worker: "" },
  ),
};
for (const [name, text] of Object.entries(files))
  writeFileSync(inOut(name), text);

const wasmFile = path.join(wasmDirectory, "GocciaRunner.wasm");
copyFileSync(wasmFile, inOut("GocciaRunner.wasm"));
copyFileSync(path.join(icuDirectory, icuFile), inOut(icuFile));
/** The same bytes as a JavaScript file, which a bundler takes along. */
function embed(from: string, name: string): void {
  const bytes = readFileSync(from);
  const compressed = brotliCompressSync(bytes, {
    params: {
      [constants.BROTLI_PARAM_QUALITY]: constants.BROTLI_MAX_QUALITY,
      [constants.BROTLI_PARAM_LGWIN]: constants.BROTLI_MAX_WINDOW_BITS,
      [constants.BROTLI_PARAM_SIZE_HINT]: bytes.length,
    },
  });
  writeFileSync(
    inOut(name),
    `export default ${JSON.stringify(compressed.toString("base64"))};\n`,
  );
}
embed(wasmFile, "GocciaRunner.wasm.js");
embed(path.join(icuDirectory, icuFile), "icu-data.js");

copyFileSync(path.join(root, "README.md"), inOut("README.md"));
copyFileSync(path.join(repository, "LICENSE"), inOut("LICENSE"));
copyFileSync(
  path.join(repository, "packaging/THIRD-PARTY-LICENSES.txt"),
  inOut("THIRD-PARTY-LICENSES.txt"),
);
copyFileSync(
  path.join(wasmDirectory, "ICU-LICENSE.txt"),
  inOut("ICU-LICENSE.txt"),
);

/** The type declarations of the entries and of what they name, side by side. */
function writeDeclarations(): void {
  const emitted = mkdtempSync(path.join(tmpdir(), "gocciascript-types-"));
  try {
    execFileSync(
      path.join(root, "node_modules/.bin/tsc"),
      [
        ...["--noEmit", "false", "--declaration", "--emitDeclarationOnly"],
        ...["--rootDir", repository, "--outDir", emitted],
      ],
      { cwd: root, stdio: "inherit" },
    );
    const from = path.join(emitted, path.relative(repository, root), "src");
    const names: Record<string, string> = { "./node": "index" };
    const written = new Set<string>();
    const write = (module: string) => {
      const name = names[module] ?? module.slice(2);
      if (written.has(name)) return;
      written.add(name);
      const text = readFileSync(path.join(from, `${module}.d.ts`), "utf8");
      const local: string[] = [];
      const linked = text.replace(
        /(from |import\()"(\.[^"]*)"/g,
        (_match, keyword, specifier) => {
          if (packageEntries[specifier])
            return `${keyword}"${packageEntries[specifier]}"`;
          local.push(specifier);
          return `${keyword}"./${names[specifier] ?? specifier.slice(2)}.js"`;
        },
      );
      writeFileSync(inOut(`${name}.d.ts`), linked);
      local.forEach(write);
    };
    for (const entry of ["./node", "./just-bash", "./eve"]) write(entry);
  } finally {
    rmSync(emitted, { recursive: true, force: true });
  }
}
writeDeclarations();

writeFileSync(
  inOut("package.json"),
  `${JSON.stringify(
    {
      name: "gocciascript",
      version,
      ...JSON.parse(readFileSync(path.join(root, "publish.json"), "utf8")),
    },
    null,
    2,
  )}\n`,
);
