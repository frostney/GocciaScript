/**
 * Writes what the site shows of the repository's `examples/`, from the files
 * `scripts/test-examples.ts` runs:
 *
 *   - `src/generated/example-folders.json`, every example with the text of its
 *     files, which `src/lib/example-folders.ts` imports;
 *   - `public/examples/<folder>.tgz`, such as `public/examples/web-server.tgz`, the
 *     folder to download;
 *   - `public/examples/<folder>.page.json`, for an example that needs files in
 *     a web page that a visitor does not see (`lib/page-files.ts`);
 *   - `src/generated/program-steps.json`, the steps the home page shows in
 *     several languages (`lib/program-steps.ts`).
 *
 * `postinstall`, `dev`, `build`, `test` and `typecheck` run it.
 */
import { spawnSync } from "node:child_process";
import { mkdirSync, readFileSync, writeFileSync } from "node:fs";
import path from "node:path";
import { readExamples } from "../../scripts/lib/examples";
import { pageFiles } from "./lib/page-files";
import { readProgramSteps } from "./lib/program-steps";

const ROOT = path.join(import.meta.dirname, "../..");
const EXAMPLES = path.join(ROOT, "examples");
const PUBLIC = path.join(import.meta.dirname, "../public/examples");
const GENERATED = path.join(import.meta.dirname, "../src/generated");

const examples = readExamples(EXAMPLES).map((example) => ({
  ...example,
  hidden: pageFiles(example, EXAMPLES),
  files: example.files.map((name) => ({
    name,
    text: readFileSync(path.join(EXAMPLES, example.folder, name), "utf8"),
  })),
}));
mkdirSync(GENERATED, { recursive: true });
writeFileSync(
  path.join(GENERATED, "program-steps.json"),
  JSON.stringify(readProgramSteps(ROOT)),
);
writeFileSync(
  path.join(GENERATED, "example-folders.json"),
  JSON.stringify(
    examples.map(({ hidden, ...example }) => ({
      ...example,
      hasPageFiles: Object.keys(hidden).length > 0,
    })),
  ),
);

for (const { folder, files, hidden } of examples) {
  const archive = path.join(PUBLIC, `${folder}.tgz`);
  const { dir, base } = path.parse(folder);
  mkdirSync(path.dirname(archive), { recursive: true });
  if (Object.keys(hidden).length > 0)
    writeFileSync(
      path.join(PUBLIC, `${folder}.page.json`),
      JSON.stringify(hidden),
    );
  const tar = spawnSync(
    "tar",
    ["-czf", archive, ...files.map(({ name }) => `${base}/${name}`)],
    // Without the files macOS adds for its own attributes.
    {
      cwd: path.join(EXAMPLES, dir),
      env: { ...process.env, COPYFILE_DISABLE: "1" },
    },
  );
  if (tar.status !== 0) {
    throw new Error(`${folder}: ${tar.error?.message ?? tar.stderr}`);
  }
}
console.log(`examples: ${examples.map(({ folder }) => folder).join(", ")}`);
