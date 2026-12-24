import { HStack } from "@astryxdesign/core/HStack";
import { Link } from "@astryxdesign/core/Link";
import { Section } from "@astryxdesign/core/Section";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import type { ReactNode } from "react";

/** One part of a page: as wide as the window with 1160px of content, and a
 *  hairline above it. The first part of a page is its `top`. The look is the
 *  theme's `section` variants. */
export function PageSection({
  isTop = false,
  children,
}: {
  isTop?: boolean;
  children: ReactNode;
}) {
  return <Section variant={isTop ? "page-top" : "page"}>{children}</Section>;
}

/** A heading and the sentence under it, with a control at their right. */
export function PageHead({
  title,
  text,
  children,
}: {
  title: ReactNode;
  text?: string;
  children?: ReactNode;
}) {
  return (
    <HStack gap={6} wrap="wrap" hAlign="between" vAlign="end">
      <VStack gap={4}>
        {title}
        {text && (
          <VStack maxWidth="38rem">
            <Prose>{text}</Prose>
          </VStack>
        )}
      </VStack>
      {children}
    </HStack>
  );
}

/** A text in which a line never ends between the hyphens and the name of a
 *  command-line option. */
export function OptionText({ children }: { children: string }) {
  return children.split(/(--[\w-]+)/).map((part, index) =>
    // Every second part is an option.
    index % 2 === 1 ? (
      <Text key={index} type="code" color="inherit" textWrap="nowrap">
        {part}
      </Text>
    ) : (
      part
    ),
  );
}

/** A text whose parts between backticks are code. */
export function CodeText({ children }: { children: string }) {
  return children.split("`").map((part, index) =>
    index % 2 === 0 ? (
      part
    ) : (
      <Text key={index} type="code">
        {part}
      </Text>
    ),
  );
}

/** A paragraph of a page. */
export function Prose({ children }: { children: ReactNode }) {
  return (
    <Text
      as="p"
      display="block"
      type="large"
      weight="normal"
      color="secondary"
      textWrap="pretty"
    >
      {children}
    </Text>
  );
}

/** A link in a page's text. Next.js loads a page before it is asked for. A file,
 *  such as the JSON of all runs, is a plain link, so that only a visitor who
 *  wants it loads it. */
export function TextLink({
  href,
  children,
}: {
  href: string;
  children: ReactNode;
}) {
  return (
    <Link
      as={/^\/api\/|\.md$/.test(href) ? "a" : undefined}
      href={href}
      type="large"
      weight="normal"
      color="primary"
      hasUnderline
    >
      {children}
    </Link>
  );
}
