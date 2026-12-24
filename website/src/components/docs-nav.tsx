"use client";

import { Divider } from "@astryxdesign/core/Divider";
import { SideNavItem, SideNavSection } from "@astryxdesign/core/SideNav";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import { usePathname } from "next/navigation";
import { useEffect, useRef } from "react";

type Props = {
  parts: {
    title: string;
    groups: { title: string; links: { href: string; title: string }[] }[];
  }[];
};

/** The entry of the page on show. A design decision has none of its own: the
 *  page that lists them all is its place. */
function activeHref(pathname: string): string {
  return /^\/docs\/adr-\d/.test(pathname) ? "/docs/adr" : pathname;
}

/** The pages of the docs in their groups: first those for people who use
 *  GocciaScript, then those for people who work on it. The frame is not
 *  Astryx's `SideNav`, which brings the code to resize and collapse a panel, and
 *  the site does neither. */
export function DocsNav({
  parts,
  onChoose,
}: Props & { onChoose?: () => void }) {
  const active = activeHref(usePathname());
  const nav = useRef<HTMLElement>(null);

  // The page on show can be further down the list than the window shows.
  useEffect(() => {
    const item = nav.current?.querySelector(`a[href="${active}"]`);
    const frame = nav.current?.parentElement;
    if (!item || !frame) return;
    const { top, bottom } = item.getBoundingClientRect();
    const seen = frame.getBoundingClientRect();
    if (top < seen.top || bottom > seen.bottom)
      frame.scrollTop += top - seen.top - seen.height / 3;
  }, [active]);

  return (
    <VStack as="nav" ref={nav} aria-label="Documentation" gap={6}>
      {parts.map((part, index) => (
        <VStack key={part.title}>
          {index > 0 && (
            <VStack gap={4}>
              <Divider />
              <Text type="large" weight="semibold">
                {part.title}
              </Text>
            </VStack>
          )}
          {part.groups.map(({ title, links }) => (
            <SideNavSection key={title} title={title}>
              {links.map(({ href, title }) => (
                <SideNavItem
                  key={href}
                  size="sm"
                  href={href}
                  label={title}
                  isSelected={href === active}
                  onClick={onChoose}
                />
              ))}
            </SideNavSection>
          ))}
        </VStack>
      ))}
    </VStack>
  );
}

/** The same list where there is no room for it beside the page. Each page starts
 *  with it closed, and choosing a part of the same page closes it too. It needs
 *  no JavaScript to open. */
export function DocsMenu({ parts }: Props) {
  const menu = useRef<HTMLDetailsElement>(null);
  return (
    <details key={usePathname()} ref={menu} className="docs-menu">
      <summary>All pages of the docs</summary>
      <DocsNav
        parts={parts}
        onChoose={() => {
          if (menu.current) menu.current.open = false;
        }}
      />
    </details>
  );
}
