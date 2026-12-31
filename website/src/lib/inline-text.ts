/** A page's texts are Markdown with two things in it: `code` and [links](/docs).
 *  A page shows them inside the sentence, its Markdown alternate has the text as
 *  it is written, and a label or a description takes the words alone. */
export type InlinePart =
  | { kind: "text" | "code"; text: string }
  | { kind: "link"; text: string; href: string };

const CODE_OR_LINK = /`([^`]+)`|\[((?:`[^`]*`|[^\]`])+)\]\(([^)\s]+)\)/g;

export function inlineParts(markdown: string): InlinePart[] {
  const parts: InlinePart[] = [];
  let end = 0;
  const addText = (text: string) => {
    if (text) parts.push({ kind: "text", text });
  };
  for (const {
    0: match,
    1: code,
    2: label,
    3: href,
    index,
  } of markdown.matchAll(CODE_OR_LINK)) {
    addText(markdown.slice(end, index));
    parts.push(
      code === undefined
        ? { kind: "link", text: label, href }
        : { kind: "code", text: code },
    );
    end = index + match.length;
  }
  addText(markdown.slice(end));
  return parts;
}

/** The words of a text, for a reader that takes no Markdown. */
export const plainText = (markdown: string): string =>
  inlineParts(markdown)
    .map(({ kind, text }) => (kind === "link" ? plainText(text) : text))
    .join("");

/** The addresses a text links to. */
export const linksIn = (markdown: string): string[] =>
  inlineParts(markdown).flatMap((part) =>
    part.kind === "link" ? [part.href] : [],
  );
