import { Heading } from "@astryxdesign/core/Heading";
import { HStack } from "@astryxdesign/core/HStack";
import { Link } from "@astryxdesign/core/Link";
import { Section } from "@astryxdesign/core/Section";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import type { ReactNode } from "react";
import { InlineText, linkElement } from "@/components/inline-text";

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

/** The heading of a part of a page. With an `id`, a link can open the part. */
export function SectionHeading({
  id,
  children,
}: {
  id?: string;
  children: string;
}) {
  return (
    <Heading id={id} level={2} type="display-3" textWrap="balance">
      {children}
    </Heading>
  );
}

/** A paragraph of a page. A text in it is one of the site's texts, with its code
 *  and its links. */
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
      {typeof children === "string" ? (
        <InlineText>{children}</InlineText>
      ) : (
        children
      )}
    </Text>
  );
}

/** A link on a line of its own. A link in a sentence is part of its text. */
export function TextLink({
  href,
  children,
}: {
  href: string;
  children: ReactNode;
}) {
  return (
    <Link
      as={linkElement(href)}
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
