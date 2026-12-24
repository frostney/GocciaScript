import { GOCCIASCRIPT_META_DESCRIPTION, HOME_TITLE } from "./positioning";

export const CANONICAL_SITE_URL = "https://www.gocciascript.dev/";
export const SITE_TITLE = `GocciaScript: ${HOME_TITLE[0].toLowerCase()}${HOME_TITLE.slice(1)}`;
export const SITE_DESCRIPTION = GOCCIASCRIPT_META_DESCRIPTION;

export function getSiteUrl(): string {
  const siteUrl = (
    process.env.NEXT_PUBLIC_SITE_URL ?? CANONICAL_SITE_URL
  ).trim();

  try {
    const url = new URL(siteUrl || CANONICAL_SITE_URL);
    if (url.hostname === "gocciascript.dev") {
      url.hostname = "www.gocciascript.dev";
    }
    return url.href;
  } catch {
    return CANONICAL_SITE_URL;
  }
}

export function getSiteUrlObject(): URL {
  return new URL(getSiteUrl());
}
