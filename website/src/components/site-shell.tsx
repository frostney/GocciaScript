"use client";

import { AppShell } from "@astryxdesign/core/AppShell";
import { IconButton } from "@astryxdesign/core/IconButton";
import { LinkProvider } from "@astryxdesign/core/Link";
import { MobileNav } from "@astryxdesign/core/MobileNav";
import { SideNavItem, SideNavSection } from "@astryxdesign/core/SideNav";
import { TopNav, TopNavHeading, TopNavItem } from "@astryxdesign/core/TopNav";
import Link from "next/link";
import { usePathname } from "next/navigation";
import { useEffect, useState } from "react";
import { GithubIcon, MoonIcon, SunIcon } from "@/components/icons";
import { LogoMark } from "@/components/logo-mark";
import { GITHUB_REPO_URL } from "@/lib/github";
import { test262FigureText } from "@/lib/test262-counts";
import { chooseTheme, followThemeChanges } from "@/lib/theme";
import { useTheme } from "@/lib/use-theme";

const TABS = [
  { label: "Home", href: "/" },
  { label: "Installation", href: "/installation" },
  { label: "Docs", href: "/docs" },
  { label: "Compatibility", href: "/compatibility" },
  { label: "Performance", href: "/performance" },
  { label: "Playground", href: "/playground" },
  { label: "Sandbox", href: "/sandbox" },
] as const;

function isActive(pathname: string, href: string): boolean {
  return href === "/" ? pathname === "/" : pathname.startsWith(href);
}

export function SiteShell({ children }: { children: React.ReactNode }) {
  const [conformance, setConformance] = useState<string | null>(null);
  // AppShell closes the menu for the rows it makes itself, not for these. Like
  // there, a click that opens a new tab or window leaves the menu open.
  const [menuOpen, setMenuOpen] = useState(false);
  const closeMenu = (event: React.MouseEvent) => {
    if (event.metaKey || event.ctrlKey || event.shiftKey || event.altKey)
      return;
    setMenuOpen(false);
  };
  const theme = useTheme();
  const pathname = usePathname() ?? "/";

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

  useEffect(followThemeChanges, []);

  const navigation = (
    <div className="astryx-desktop-nav">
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
  );

  const mobileNavigation = (
    <MobileNav header="GocciaScript" label="Primary navigation" side="end">
      <SideNavSection title="Explore" isHeaderHidden>
        {TABS.map((tab) => (
          <SideNavItem
            key={tab.href}
            as={Link}
            href={tab.href}
            onClick={closeMenu}
            label={
              tab.href === "/compatibility" && conformance
                ? `Compatibility · ${conformance}`
                : tab.label
            }
            isSelected={isActive(pathname, tab.href)}
          />
        ))}
        <SideNavItem
          href={GITHUB_REPO_URL}
          onClick={closeMenu}
          label="GitHub"
          icon={<GithubIcon size={16} />}
        />
      </SideNavSection>
    </MobileNav>
  );

  return (
    <LinkProvider component={Link}>
      <div className="shell" data-screen-label="GocciaScript website">
        <AppShell
          height="auto"
          variant="section"
          contentPadding={0}
          mobileNav={{
            content: mobileNavigation,
            breakpoint: "lg",
            isOpen: menuOpen,
            onOpenChange: setMenuOpen,
          }}
          topNav={
            <TopNav
              className="site-top-nav"
              label="Primary navigation"
              heading={
                <TopNavHeading
                  as={Link}
                  logo={
                    <span className="astryx-brand">
                      <LogoMark size={36} />
                      <span>
                        Goccia<em>Script</em>
                      </span>
                    </span>
                  }
                  logoLabel="GocciaScript home"
                  headingHref="/"
                />
              }
              startContent={navigation}
              endContent={
                <div className="astryx-nav-actions">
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
                  <div className="astryx-desktop-actions">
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
                </div>
              }
            />
          }
        >
          {children}
        </AppShell>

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
