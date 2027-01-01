import { expect } from "bun:test";
import { inlineParts } from "@/lib/inline-text";

/** Options, files, calls, operators, names in camel case and the names of the
 *  programs. */
const CODE =
  /(?:^|\s)--[a-z]|(?<!Node|\bNext(?=\.js\b))\.(?:[jt]sx?|m[jt]s|json|toml|npmrc)\b|\w\(\)|[!=]==?|\b(?!macOS\b)[a-z]+[A-Z]\w*|\b(?:var|eval|node_modules|Goccia(?!Script\b)[A-Z]\w*)\b|\b[A-Za-z]+\.(?:prototype|random|now)\b/;

/** A text for a reader has its code marked, and no long dash. */
export function expectCodeMarked(text: string) {
  const words = inlineParts(text)
    .filter(({ kind }) => kind !== "code")
    .map((part) => part.text.replace(/`[^`]*`/g, ""))
    .join("");
  expect(words).not.toMatch(CODE);
  expect(words).not.toContain("—");
}

/** The same for each line of a page's Markdown outside its code blocks. That
 *  has the sentences which a function puts together, and the titles. */
export function expectPageMarked(markdown: string) {
  const prose = markdown
    .replace(/^---\n[\s\S]*?\n---\n/, "")
    .replace(/^ *(`{3,}|~{3,})[\s\S]*?\n *\1$/gm, "");
  expect(prose).toContain("# ");
  for (const line of prose.split("\n")) expectCodeMarked(line);
}
