import { expect, test } from "bun:test";
import { renderToStaticMarkup } from "react-dom/server";
import { SiteTheme } from "@/components/site-theme";

test("the server renders the light theme in a wrapper that globals.css can turn dark", () => {
  // `[data-theme="dark"] > body > [data-astryx-theme]` in globals.css keeps
  // the first paint dark, so the attributes and the nesting have to hold.
  const html = renderToStaticMarkup(<SiteTheme>page</SiteTheme>);
  const [, attributes] = html.match(/^<\w+ ([^>]*)>page<\/\w+>$/) ?? [];
  expect(attributes).toContain('data-astryx-theme="goccia"');
  expect(attributes).toContain('data-theme="light"');
});
