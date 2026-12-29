// Runs src/booking.ts with `import … from "npm:zod@4"` in it. Packages come from
// esm.sh, which serves npm as modules, and stay in memory: nothing is installed.
import fs from "fs";

const CDN = "https://esm.sh/";
const NPM_IMPORT = /["']npm:([^"']+)["']/g;
const PACKAGE_IMPORT = /(?<=(?:from|import)\s*)"(\.{0,2}\/[^"]+)"/g;

// One file name for each address: on esm.sh, /zod@4.1.0 is a module and a folder of others.
const fileOf = (url: URL) => `/npm/${url.pathname.slice(1).replaceAll("/", "+")}`;

const download = async (url: URL) => {
  const file = fileOf(url);
  if (fs.existsSync(file)) return;
  fs.writeFileSync(file, ""); // Taken: a second import does not download it again.

  const response = await fetch(url);
  if (!response.ok) throw new Error(`${response.status} for ${url}`);
  fs.writeFileSync(file, await withFiles(await response.text(), PACKAGE_IMPORT, response.url));
};

// Downloads what `source` imports, and gives the source that imports the files.
const withFiles = async (source: string, imports: RegExp, base: string) => {
  const urls = [...source.matchAll(imports)].map(([, path]) => new URL(path, base));
  await Promise.all(urls.map(download));
  return source.replace(imports, (_, path) => `"${fileOf(new URL(path, base))}"`);
};

fs.mkdirSync("/npm");
for (const file of fs.globSync("/src/**/*.ts")) {
  fs.writeFileSync(file, await withFiles(fs.readFileSync(file, "utf8"), NPM_IMPORT, CDN));
}
await import("/src/booking.ts");
