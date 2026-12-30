// npm("zod@4") gives a package from npm, with nothing to install: esm.sh serves npm as modules.
import fs from "fs";

const CDN = "https://esm.sh/";
const PATHS = /(?<=(?:from|import)\s*)"(\.{0,2}\/[^"]+)"/g;

// One file name for each address: on esm.sh, /zod@4.1.0 is a module and a folder of others.
const fileOf = ({ pathname, search }: URL) =>
  `/npm/${`${pathname.slice(1)}${search}`.replace(/[^\w@.-]/g, "+")}.js`;

const download = async (url: URL) => {
  const file = fileOf(url);
  if (fs.existsSync(file)) return file;
  fs.mkdirSync("/npm", { recursive: true });
  fs.writeFileSync(file, ""); // Taken: a second import does not download it again.

  const response = await fetch(url);
  if (!response.ok) throw new Error(`${response.status} for ${url}`);
  const source = await response.text();
  const addressOf = (path: string) => new URL(path, response.url);
  await Promise.all([...source.matchAll(PATHS)].map(([, path]) => download(addressOf(path))));
  fs.writeFileSync(file, source.replace(PATHS, (_, path) => `"${fileOf(addressOf(path))}"`));
  return file;
};

const load = async (name: string) => {
  try {
    return await import(await download(new URL(name, CDN)));
  } finally {
    fs.rmSync("/npm", { recursive: true, force: true }); // Nothing of it is left in your folder.
  }
};

let last = Promise.resolve(); // One after the other, because they use the same folder.
export const npm = (name: string) => (last = last.catch(() => {}).then(() => load(name)));
