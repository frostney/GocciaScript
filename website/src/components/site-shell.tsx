"use client";

import { Icon } from "@astryxdesign/core/Icon";
import { IconButton } from "@astryxdesign/core/IconButton";
import { LinkProvider, Link as TextLink } from "@astryxdesign/core/Link";
import { TopNav, TopNavItem } from "@astryxdesign/core/TopNav";
import { VStack } from "@astryxdesign/core/VStack";
import Link from "next/link";
import { usePathname } from "next/navigation";
import { type ComponentType, useEffect, useId, useState } from "react";
import { MoonIcon, SunIcon } from "@/components/icons";
import { LogoMark } from "@/components/logo-mark";
import type { PhoneMenuProps } from "@/components/phone-menu";
import { useSiteTheme } from "@/components/site-theme";
import { GITHUB_REPO_URL } from "@/lib/github";
import { chooseTheme } from "@/lib/theme";

const PAGES = [
  { label: "Install", href: "/installation" },
  { label: "Docs", href: "/docs" },
  { label: "Examples", href: "/examples" },
  { label: "Playground", href: "/playground" },
  { label: "WebAssembly", href: "/webassembly" },
  {
    label: "Results",
    href: "/results",
    // The pages with the details, which have no entry of their own.
    parts: ["/compatibility", "/performance"],
  },
] satisfies { label: string; href: string; parts?: string[] }[];

/** Where the menu button takes the place of the links, as in `globals.css`. */
const PHONE_MENU = "(width < 720px)";

const isActive = (pathname: string, page: (typeof PAGES)[number]) =>
  [page.href, ...(page.parts ?? [])].some((path) => pathname.startsWith(path));

/** The header, the page and the footer, which the layout renders on the server.
 *  Astryx's `AppShell` would frame the same, but brings the animations of side
 *  panels the site does not have. */
export function SiteShell({
  children,
  footer,
}: {
  children: React.ReactNode;
  footer: React.ReactNode;
}) {
  const [menuOpen, setMenuOpen] = useState(false);
  const menuId = useId();
  const [PhoneMenu, setPhoneMenu] =
    useState<ComponentType<PhoneMenuProps> | null>(null);
  const theme = useSiteTheme();
  const pathname = usePathname() ?? "/";

  // The menu is loaded where its button is on show. A tap that comes first
  // opens it as soon as it is there, and one after a failed load tries again.
  const loadPhoneMenu = () => {
    if (PhoneMenu) return;
    import("@/components/phone-menu").then(
      (menu) => setPhoneMenu(() => menu.PhoneMenu),
      () => setMenuOpen(false),
    );
  };
  // biome-ignore lint/correctness/useExhaustiveDependencies: once per page, and again when the window becomes narrow
  useEffect(() => {
    const narrow = window.matchMedia(PHONE_MENU);
    const load = () => {
      if (narrow.matches) loadPhoneMenu();
      else setMenuOpen(false);
    };
    load();
    narrow.addEventListener("change", load);
    return () => narrow.removeEventListener("change", load);
  }, []);

  return (
    <LinkProvider component={Link}>
      <div className="shell" data-screen-label="GocciaScript website">
        <TextLink
          href="#content"
          color="inherit"
          onClick={(event) => {
            if (event.metaKey || event.ctrlKey || event.shiftKey) return;
            // Without a step in the history for it.
            event.preventDefault();
            document.getElementById("content")?.focus();
          }}
        >
          Skip to content
        </TextLink>
        <VStack as="header">
          <TopNav
            className="site-top-nav"
            label="Primary navigation"
            heading={
              <Link
                className="site-brand"
                href="/"
                aria-label="GocciaScript home"
              >
                <LogoMark size={36} />
                <span>
                  Goccia<em>Script</em>
                </span>
              </Link>
            }
            endContent={
              <div className="site-nav-actions">
                <div className="site-desktop-nav">
                  {PAGES.map((page) => (
                    <TopNavItem
                      key={page.href}
                      as={Link}
                      href={page.href}
                      label={page.label}
                      isSelected={isActive(pathname, page)}
                    />
                  ))}
                  <TopNavItem href={GITHUB_REPO_URL} label="GitHub" />
                </div>
                <IconButton
                  label={
                    theme === "dark"
                      ? "Switch to light mode"
                      : "Switch to dark mode"
                  }
                  icon={
                    theme === "dark" ? (
                      <SunIcon size={14} />
                    ) : (
                      <MoonIcon size={14} />
                    )
                  }
                  variant="ghost"
                  size="sm"
                  aria-pressed={theme === "dark"}
                  onClick={() =>
                    chooseTheme(theme === "dark" ? "light" : "dark")
                  }
                />
                <IconButton
                  label="Open navigation"
                  icon={<Icon icon="menu" />}
                  variant="ghost"
                  aria-haspopup="dialog"
                  aria-expanded={menuOpen}
                  aria-controls={PhoneMenu ? menuId : undefined}
                  onClick={() => {
                    setMenuOpen(true);
                    loadPhoneMenu();
                  }}
                />
              </div>
            }
          />
        </VStack>
        {PhoneMenu && (
          <PhoneMenu
            id={menuId}
            isOpen={menuOpen}
            onOpenChange={setMenuOpen}
            links={PAGES.map((page) => ({
              href: page.href,
              label: page.label,
              isSelected: isActive(pathname, page),
            }))}
          />
        )}

        <VStack as="main" id="content" tabIndex={-1}>
          {children}
        </VStack>

        {footer}
      </div>
    </LinkProvider>
  );
}
