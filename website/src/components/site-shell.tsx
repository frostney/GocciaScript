"use client";

import { Icon } from "@astryxdesign/core/Icon";
import { IconButton } from "@astryxdesign/core/IconButton";
import { LinkProvider, Link as TextLink } from "@astryxdesign/core/Link";
import { TopNav, TopNavItem } from "@astryxdesign/core/TopNav";
import { VStack } from "@astryxdesign/core/VStack";
import Link from "next/link";
import { usePathname } from "next/navigation";
import { type ComponentType, useEffect, useId, useState } from "react";
import { GithubIcon, MoonIcon, SunIcon } from "@/components/icons";
import { LogoMark } from "@/components/logo-mark";
import type { PhoneMenuProps } from "@/components/phone-menu";
import { useSiteTheme } from "@/components/site-theme";
import { GITHUB_REPO_URL } from "@/lib/github";
import { test262FigureText } from "@/lib/test262-counts";
import { chooseTheme } from "@/lib/theme";

const TABS = [
  { label: "Home", href: "/" },
  { label: "Installation", href: "/installation" },
  { label: "Docs", href: "/docs" },
  { label: "Compatibility", href: "/compatibility" },
  { label: "Performance", href: "/performance" },
  { label: "Playground", href: "/playground" },
  { label: "Sandbox", href: "/sandbox" },
] as const;

/** Where the menu button takes the place of the links, as in `globals.css`. */
const PHONE_MENU = "(width < 1024px)";

function isActive(pathname: string, href: string): boolean {
  return href === "/" ? pathname === "/" : pathname.startsWith(href);
}

/** The header, the page and the footer. Astryx's `AppShell` would frame the
 *  same, but brings the animations of side panels the site does not have. */
export function SiteShell({ children }: { children: React.ReactNode }) {
  const [conformance, setConformance] = useState<string | null>(null);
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

  useEffect(() => {
    const controller = new AbortController();
    async function loadHeadline() {
      try {
        const response = await fetch("/api/test262/headline", {
          signal: controller.signal,
        });
        if (!response.ok) return;
        const data = await response.json();
        if (
          !controller.signal.aborted &&
          typeof data.passed === "number" &&
          typeof data.total === "number" &&
          typeof data.unit === "string"
        ) {
          setConformance(test262FigureText(data));
        }
      } catch {
        // The live figure is optional; leave navigation unchanged on failure.
      }
    }
    void loadHeadline();
    return () => controller.abort();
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
            startContent={
              <div className="site-desktop-nav">
                {TABS.map((tab) => (
                  <TopNavItem
                    key={tab.href}
                    as={Link}
                    href={tab.href}
                    label={tab.label}
                    isSelected={isActive(pathname, tab.href)}
                  />
                ))}
              </div>
            }
            endContent={
              <div className="site-nav-actions">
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
                <div className="site-desktop-actions">
                  {conformance && (
                    <Link
                      className="nav-conformance"
                      href="/compatibility"
                      aria-label={`test262 ${conformance} passing on main. Open the compatibility dashboard`}
                    >
                      test262 {conformance}
                    </Link>
                  )}
                  <a
                    className="nav-cta"
                    href={GITHUB_REPO_URL}
                    target="_blank"
                    rel="noopener noreferrer"
                  >
                    <GithubIcon size={14} />
                    <span>GitHub</span>
                  </a>
                </div>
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
            links={TABS.map((tab) => ({
              href: tab.href,
              label:
                tab.href === "/compatibility" && conformance
                  ? `Compatibility · ${conformance}`
                  : tab.label,
              isSelected: isActive(pathname, tab.href),
            }))}
          />
        )}

        <VStack as="main" id="content" tabIndex={-1}>
          {children}
        </VStack>

        <footer className="footer">
          <div className="container footer-inner">
            <div className="footer-brand-row">
              <div className="footer-brand">
                <LogoMark size={28} />
                <span>
                  Goccia<em className="text-accent italic">Script</em>
                </span>
              </div>
              <small className="text-ink-3 text-[0.82rem]">
                — A drop of JavaScript, built for embedding.
              </small>
            </div>
          </div>
          <div className="mt-16">
            <div className="container">
              <div className="border-t border-rule-soft pt-6 text-[0.8rem] text-ink-3">
                <span>© 2026 GocciaScript contributors</span>
              </div>
            </div>
          </div>
        </footer>
      </div>
    </LinkProvider>
  );
}
