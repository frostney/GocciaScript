// Enough Markdown for a blog: headings, lists, code, paragraphs, links, bold and italics.
import { createElement, Html, toHtml } from "./html.ts";

const CODE = /^```(?<language>\S*).*\n(?<code>[^]*?)\n```/;
const HEADING = /^(?<hashes>#{1,6}) (?<title>.+)/;

// In `code`, these characters mark nothing.
const asEntity = (character: string) => `&#${character.charCodeAt(0)};`;

const inline = (text: string) => new Html(
  toHtml(text)
    .replace(/`(.+?)`/g, (_, code) => `<code>${code.replace(/[*[\]]/g, asEntity)}</code>`)
    .replace(/\*\*(.+?)\*\*/g, "<strong>$1</strong>")
    .replace(/\*(?! )(.+?)\*/g, "<em>$1</em>")
    .replace(/\[(.+?)\]\((.+?)\)/g, '<a href="$2">$1</a>'),
);

const block = (text: string) => {
  const code = text.match(CODE)?.groups;
  if (code) return <pre><code class={code.language}>{code.code}</code></pre>;

  const heading = text.match(HEADING)?.groups;
  if (heading) return createElement(`h${heading.hashes.length}`, null, inline(heading.title));

  if (text.startsWith("- ")) {
    return <ul>{text.split(/\n(?=- )/).map((line) => <li>{inline(line.slice(2))}</li>)}</ul>;
  }
  return <p>{inline(text)}</p>;
};

// A heading is one line. Other blocks end at a blank line, a heading or code.
const BLOCKS = /```[^]*?\n```|(?<=^|\n)#{1,6} .+|\S[^]*?(?=\n(?:\s*\n|#{1,6} |```)|\s*$)/g;
export const markdown = (text: string) => (text.match(BLOCKS) ?? []).map(block);
