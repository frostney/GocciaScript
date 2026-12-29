// Enough Markdown for a blog: headings, lists, code, paragraphs, links, bold and italics.
import { createElement, Html, toHtml } from "./html.ts";

const CODE = /^```(?<language>\w*)\n(?<code>[^]*?)\n```/;
const HEADING = /^(?<hashes>#{1,6}) (?<title>.+)/;

const inline = (text: string) => new Html(
  toHtml(text)
    .replace(/`(.+?)`/g, "<code>$1</code>")
    .replace(/\*\*(.+?)\*\*/g, "<strong>$1</strong>")
    .replace(/\*(.+?)\*/g, "<em>$1</em>")
    .replace(/\[(.+?)\]\((.+?)\)/g, '<a href="$2">$1</a>'),
);

const block = (text: string) => {
  const code = text.match(CODE)?.groups;
  if (code) return <pre><code class={code.language}>{code.code}</code></pre>;

  const heading = text.match(HEADING)?.groups;
  if (heading) return createElement(`h${heading.hashes.length}`, null, inline(heading.title));

  if (text.startsWith("- ")) {
    return <ul>{text.split("\n").map((line) => <li>{inline(line.slice(2))}</li>)}</ul>;
  }
  return <p>{inline(text)}</p>;
};

// A blank line ends a block, except inside code.
const BLOCKS = /```[^]*?\n```|\S[^]*?(?=\n\s*\n|\s*$)/g;
export const markdown = (text: string) => text.match(BLOCKS).map(block);
