"use client";

import { useRouter } from "next/navigation";
import { useEffect } from "react";
import { movedTo } from "@/lib/docs-moved";

/** A link to a heading that this page no longer has, which the server cannot
 *  see, goes on to the page that holds it now (`moved`, by the heading's
 *  anchor). `/docs` was the README once, so a link to any of its headings goes
 *  to that page. */
export function DocsMovedAnchors({
  moved,
}: {
  moved?: Record<string, string>;
}) {
  const router = useRouter();
  useEffect(() => {
    const follow = () => {
      const anchor = window.location.hash.slice(1);
      if (!anchor || document.getElementById(anchor)) return;
      const page = movedTo(anchor, moved);
      if (page) router.replace(`/docs/${page}#${anchor}`);
    };
    follow();
    window.addEventListener("hashchange", follow);
    return () => window.removeEventListener("hashchange", follow);
  }, [router, moved]);
  return null;
}
