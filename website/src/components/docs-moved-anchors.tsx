"use client";

import { useRouter } from "next/navigation";
import { useEffect } from "react";

/** `/docs` was the README once. A link to one of its headings, which the server
 *  cannot see, goes on to the page that holds them now. */
export function DocsMovedAnchors() {
  const router = useRouter();
  useEffect(() => {
    const follow = () => {
      const { hash } = window.location;
      if (hash.length > 1 && !document.getElementById(hash.slice(1)))
        router.replace(`/docs/overview${hash}`);
    };
    follow();
    window.addEventListener("hashchange", follow);
    return () => window.removeEventListener("hashchange", follow);
  }, [router]);
  return null;
}
