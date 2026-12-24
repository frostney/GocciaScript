/** The README's logo names SVG files that only GitHub serves. On `/docs/overview`
 *  the page draws the site's own mark in its place, and the Markdown view links the
 *  served PNG. */
export const README_LOGO_ALT = "GocciaScript logo";

export function isReadmeLogo(pagePath: string, alt: string): boolean {
  return pagePath === "README.md" && alt === README_LOGO_ALT;
}

export function linkServedLogo(markdown: string, pagePath: string): string {
  if (pagePath !== "README.md") return markdown;
  return markdown.replace(
    /<picture>[\s\S]*?<\/picture>/,
    `![${README_LOGO_ALT}](/logo.png)`,
  );
}
