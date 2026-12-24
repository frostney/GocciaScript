import { searchDocs } from "@/lib/docs-search";
import { docsIndex } from "@/lib/docs-search-server";

export const runtime = "nodejs";

/** The sections of the docs that fit `?q=`. An empty query finds nothing, and
 *  has the index ready for the next one. */
export function GET(request: Request) {
  const query = new URL(request.url).searchParams.get("q") ?? "";
  return Response.json(
    { matches: searchDocs(docsIndex(), query) },
    {
      headers: {
        // The CDN keeps an answer until the next deployment: the docs do not
        // change before that. An empty query has to reach the function each time.
        "cache-control": query
          ? "public, max-age=300, s-maxage=31536000"
          : "no-store",
      },
    },
  );
}
