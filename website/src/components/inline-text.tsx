import { Code } from "@astryxdesign/core/Code";
import { Link } from "@astryxdesign/core/Link";
import { Text } from "@astryxdesign/core/Text";
import { inlineParts } from "@/lib/inline-text";

/** Next.js loads a page before it is asked for. A file, such as the JSON of all
 *  runs or an install script, is a plain link, so that only a visitor who wants
 *  it loads it. */
export const linkElement = (href: string) =>
  /^\/(api\/|install(\.ps1)?$)|\.md$/.test(href) ? "a" : undefined;

/** A text of a page, with its `code` and its links inside the sentence. A line
 *  never ends inside a name or an option, such as after the hyphens of one. */
export function InlineText({ children }: { children: string }) {
  return inlineParts(children).map((part, index) => {
    if (part.kind === "text") return part.text;
    if (part.kind === "link")
      return (
        <Link
          key={index}
          as={linkElement(part.href)}
          href={part.href}
          type="inherit"
          color="primary"
          hasUnderline
        >
          <InlineText>{part.text}</InlineText>
        </Link>
      );
    const code = (
      <Code key={index} color="inherit">
        {part.text}
      </Code>
    );
    return part.text.includes(" ") ? (
      code
    ) : (
      <Text key={index} type="inherit" color="inherit" textWrap="nowrap">
        {code}
      </Text>
    );
  });
}
