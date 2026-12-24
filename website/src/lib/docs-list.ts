import { docsParts } from "./docs-source";

/** The pages of the docs in their groups, in Markdown: for the Markdown version
 *  of `/docs`, and with whole addresses for `llms.txt`. */
export function docsList(origin = ""): string {
  return docsParts()
    .flatMap(({ title, groups }) => [
      `## ${title}`,
      ...groups.flatMap(({ title, text, links }) => [
        `### ${title}`,
        text,
        links
          .map(
            ({ href, title, text }) =>
              `- [${title}](${origin}${href}): ${text}`,
          )
          .join("\n"),
      ]),
    ])
    .join("\n\n");
}
