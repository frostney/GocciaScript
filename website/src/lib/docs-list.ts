import { absoluteUrl } from "./agent-discovery";
import { docsParts } from "./docs-source";

/** The pages of the docs in their groups, as `/docs` shows them, for
 *  `llms.txt`. */
export function docsList(origin: string): string {
  return docsParts()
    .map(
      ({ title, groups }) =>
        `## Documentation: ${title}\n\n${groups
          .map(
            ({ title, links }) =>
              `### ${title}\n\n${links
                .map(
                  ({ href, title, text }) =>
                    `- [${title}](${absoluteUrl(origin, href)}): ${text}`,
                )
                .join("\n")}`,
          )
          .join("\n\n")}`,
    )
    .join("\n\n");
}
