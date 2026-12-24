"use client";

import { MobileNav } from "@astryxdesign/core/MobileNav";
import { SideNavItem, SideNavSection } from "@astryxdesign/core/SideNav";
import Link from "next/link";
import { GithubIcon } from "@/components/icons";
import { GITHUB_REPO_URL } from "@/lib/github";

export type PhoneMenuProps = {
  id: string;
  isOpen: boolean;
  onOpenChange: (isOpen: boolean) => void;
  links: readonly { href: string; label: string; isSelected: boolean }[];
};

/** The header's links on a narrow screen. `SiteShell` loads it on demand, so
 *  that a page on a wide one does not carry it. */
export function PhoneMenu({ id, isOpen, onOpenChange, links }: PhoneMenuProps) {
  // A click that opens a new tab or window leaves the menu open.
  const close = (event: React.MouseEvent) => {
    if (event.metaKey || event.ctrlKey || event.shiftKey || event.altKey)
      return;
    onOpenChange(false);
  };
  return (
    <MobileNav
      id={id}
      header="GocciaScript"
      label="Primary navigation"
      side="end"
      isOpen={isOpen}
      onOpenChange={onOpenChange}
    >
      <SideNavSection title="Explore" isHeaderHidden>
        {links.map((link) => (
          <SideNavItem key={link.href} as={Link} onClick={close} {...link} />
        ))}
        <SideNavItem
          href={GITHUB_REPO_URL}
          onClick={close}
          label="GitHub"
          icon={<GithubIcon size={16} />}
        />
      </SideNavSection>
    </MobileNav>
  );
}
