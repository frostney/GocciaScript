// Runs src/booking.ts with `import … from "npm:zod@4"` in it. Packages come from
// esm.sh, which serves npm as modules, and stay in memory: nothing is installed.
import fs from "fs";

const CDN = "https://esm.sh";
const IMPORTED_PATH = /(?:from|import)\s*"(\.{0,2}\/[^"]+)"/g;

// A module gets the path here that it has on esm.sh, so that the packages'
// own imports find each other without a change.
const download = async (path: string) => {
  if (fs.existsSync(path)) return;
  fs.mkdirSync(path.replace(/[^/]*$/, ""), { recursive: true });
  fs.writeFileSync(path, ""); // Taken: a second import does not download it again.

  const response = await fetch(CDN + path);
  if (!response.ok) throw new Error(`${response.status} for ${response.url}`);
  const source = await response.text();
  fs.writeFileSync(path, source);
  await downloadImports(source, response.url);
};

const downloadImports = (source: string, url: string) =>
  Promise.all([...source.matchAll(IMPORTED_PATH)].map(([, path]) => download(new URL(path, url).pathname)));

for (const file of fs.globSync("/src/**/*.ts")) {
  const source = fs.readFileSync(file, "utf8").replaceAll('"npm:', '"/');
  fs.writeFileSync(file, source);
  await downloadImports(source, CDN + file);
}
await import("/src/booking.ts");
