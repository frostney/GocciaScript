import fs from "fs";
import * as YAML from "goccia:yaml";
import { createElement, Html } from "./html.ts";
import { markdown } from "./markdown.tsx";
import { language, title as siteTitle } from "./site.toml";

const FRONT_MATTER = /^---\n(?<meta>[^]*?)\n---\n(?<body>[^]*)$/;
const longDate = new Intl.DateTimeFormat(language, { dateStyle: "long", timeZone: "UTC" });

const readPost = (path: string) => {
  const { meta, body } = fs.readFileSync(path, "utf8").match(FRONT_MATTER).groups;
  const { title, date } = YAML.parse(meta);
  const file = path.split("/").pop().replace(/\.md$/, ".html");
  return { title, body, file, date: new Date(date) };
};

const Page = ({ title, children }) => (
  <html lang={language}>
    <head>
      <meta charset="utf-8" />
      <title>{title}</title>
      <style>{new Html("body { font: 18px/1.6 Georgia; max-width: 36rem; margin: auto }")}</style>
    </head>
    <body>
      <header><a href="index.html">{siteTitle}</a></header>
      <main>{children}</main>
    </body>
  </html>
);

const write = (file: string, page) => {
  fs.writeFileSync(`out/${file}`, `<!doctype html>\n${page.text}\n`);
  console.log(`out/${file}`);
};

const posts = fs.globSync("content/*.md")
  .map(readPost)
  .toSorted((a, b) => b.date - a.date);

fs.mkdirSync("out", { recursive: true });
for (const post of posts) {
  write(post.file, (
    <Page title={post.title}>
      <h1>{post.title}</h1>
      <p>{longDate.format(post.date)}</p>
      {markdown(post.body)}
    </Page>
  ));
}
write("index.html", (
  <Page title={siteTitle}>
    <ul>
      {posts.map(({ file, title, date }) => (
        <li><a href={file}>{title}</a>, {longDate.format(date)}</li>
      ))}
    </ul>
  </Page>
));
