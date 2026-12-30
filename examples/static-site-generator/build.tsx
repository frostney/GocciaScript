// Every .mdx file directly in content/ becomes a page in out/. MDX's own compiler turns a post into a module.
import fs from "fs";
import { Day, Page } from "./components.tsx";
import { createElement } from "./jsx-runtime.ts";
import { npm } from "./esm-sh.ts";
import { title as siteTitle } from "./site.toml";

const { compile } = await npm("@mdx-js/mdx@3?bundle&target=deno");

const isDay = (date) => /^\d{4}-\d\d-\d\d$/.test(date) && !Number.isNaN(Date.parse(date));

const readPost = async (path: string) => {
  const module = `${path}.js`;
  const options = { jsxImportSource: "..", elementAttributeNameCase: "html" };
  const { value } = await compile(fs.readFileSync(path, "utf8"), options).catch((error) => {
    throw new Error(`${path}:${error}`);
  });
  fs.writeFileSync(module, String(value));
  const { default: Content, title, date } = await import(module);
  fs.rmSync(module);
  if (!title || !isDay(date)) throw new Error(`${path} has to export a title, and a date such as "2026-12-24"`);
  return { Content, title, date, file: path.split("/").pop().replace(".mdx", ".html") };
};

const write = (file: string, page) => {
  fs.writeFileSync(`out/${file}`, `<!doctype html>\n${page.text}\n`);
  console.log(`out/${file}`);
};

fs.mkdirSync("out", { recursive: true });
const posts = await Promise.all(fs.globSync("/content/*.mdx").map(readPost));
posts.sort((a, b) => b.date.localeCompare(a.date));

for (const { Content, title, date, file } of posts) {
  write(file, (
    <Page title={title}>
      <h1>{title}</h1>
      <p><Day>{date}</Day></p>
      <Content />
    </Page>
  ));
}
write("index.html", (
  <Page title={siteTitle}>
    <ul>
      {posts.map(({ file, title, date }) => (
        <li><a href={file}>{title}</a>, <Day>{date}</Day></li>
      ))}
    </ul>
  </Page>
));
