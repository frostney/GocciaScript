import MiniSearch, { type Options, type SearchResult } from "minisearch";

/** What stands under one heading of a page of the docs. */
export type DocsSection = {
  id: number;
  href: string;
  /** The title of the page. */
  page: string;
  /** The heading, or the page's title for what comes before the first one. */
  heading: string;
  /** What else this place is called, and the line the groups
   *  (`docs-groups.ts`) give it. */
  name: string;
  about: string;
  /** What else a reader calls it, from the page's own comment. */
  words: string;
  text: string;
  /** Who the page is for: 0 for people who use GocciaScript, 1 for people who
   *  work on it, 2 for a decision record. */
  rank: 0 | 1 | 2;
};

export type DocsMatch = {
  href: string;
  heading: string;
  /** The page's title, where the heading is not already that. */
  page?: string;
  rank: DocsSection["rank"];
  /** The place in the text that matches. Every second piece, from the second
   *  one on, is a word the reader looked for. */
  excerpt: string[];
};

export type DocsIndex = MiniSearch<DocsSection>;

const MAX_QUERY = 100;
const MAX_MATCHES = 12;
const MAX_PER_PAGE = 3;
const EXCERPT = 160;

/** Words, operators such as `==`, and names with a dot or a hyphen, such as
 *  `console.log` and `--max-memory`, whole and in their parts. The type of a
 *  file is no part: `goccia.json` is not about JSON. */
function tokenize(text: string): string[] {
  const words =
    text.match(/[\p{L}\p{N}_$]+(?:[-.:/][\p{L}\p{N}_$]+)*|[=!<>?&|]{2,3}/gu) ??
    [];
  return words.flatMap((word) => {
    const parts = word
      .replace(/\.(?:json|md|[cm]?[jt]sx?|pas|wasm)$/, "")
      .split(/[-.:/]/);
    return parts[0] === word ? parts : [word, ...parts];
  });
}

/** "Generators" and "generator" are one word, and so are "classes" and
 *  "class", and "JS" and "JavaScript". */
function processTerm(term: string): string {
  const word = term.toLowerCase();
  if (word === "js") return "javascript";
  if (word.length <= 3) return word;
  return word.replace(/(ss|sh|ch|x)es$|([^s])s$/, "$1$2");
}

/** What a question has beside the words it is about. None is a keyword of
 *  the language that a reader looks for alone. */
const FILLERS = new Set(
  "a an and are by can do does from how i is it my on the to what where".split(
    " ",
  ),
);

/** The words of a query without the fillers, if there are others. */
function askedFor(query: string): string {
  const words = query.slice(0, MAX_QUERY).split(/\s+/);
  const rest = words.filter((word) => !FILLERS.has(word.toLowerCase()));
  return (rest.some(Boolean) ? rest : words).join(" ");
}

const OPTIONS: Options<DocsSection> = {
  fields: ["page", "heading", "name", "about", "words", "text"],
  storeFields: ["href", "page", "heading", "name", "about", "text", "rank"],
  tokenize,
  processTerm,
};

export function buildDocsIndex(sections: DocsSection[]): DocsIndex {
  const index = new MiniSearch(OPTIONS);
  index.addAll(sections);
  return index;
}

export const loadDocsIndex = (json: string): DocsIndex =>
  MiniSearch.loadJSON(json, OPTIONS);

/** The sections that fit a query, the best first. A page for users comes
 *  before one for contributors, and that before a decision record, unless it
 *  fits much worse. A section need not have every word: a reader's words are
 *  often others than the page's. MiniSearch counts how many it has once, and
 *  the weight here a second time. */
export function searchDocs(index: DocsIndex, query: string): DocsMatch[] {
  const asked = askedFor(query);
  const wordsOf = (text: string) =>
    ` ${tokenize(askedFor(text)).map(processTerm).join(" ")} `;
  const askedWords = wordsOf(query);
  const askedCount = new Set(tokenize(asked).map(processTerm)).size;
  const weigh = (section: SearchResult) => {
    const { rank, name, href } = section as unknown as DocsSection;
    const heading = wordsOf(section.heading);
    const isTop = rank < 2 && !href.includes("#");
    return (
      (section.queryTerms.length / askedCount) *
      [1, 0.3, 0.1][rank] *
      (isTop ? 1.7 : 1) *
      (name && wordsOf(name).startsWith(askedWords) ? 3 : 1) *
      (isTop && heading.startsWith(askedWords) ? 1.3 : 1) *
      (askedCount > 1 && heading.includes(askedWords) ? 1.5 : 1)
    );
  };
  const found = index
    .search(asked, {
      combineWith: "OR",
      // Only the last word can be half typed, and no operator.
      prefix: (term, position, terms) =>
        position === terms.length - 1 && /^[^=!<>?&|]./u.test(term),
      fuzzy: (term) => (term.length > 4 ? 0.2 : false),
      weights: { prefix: 0.3, fuzzy: 0.1 },
      boost: { page: 1.5, heading: 3, name: 4, about: 4, words: 1.5 },
    })
    .map((section) => ({ section, score: section.score * weigh(section) }))
    .sort((a, b) => b.score - a.score)
    .map(({ section }) => section);

  const perPage = new Map<string, number>();
  return found
    .filter(({ href }) => {
      const [page] = href.split("#");
      const before = perPage.get(page) ?? 0;
      perPage.set(page, before + 1);
      return before < MAX_PER_PAGE;
    })
    .slice(0, MAX_MATCHES)
    .map((result) => ({
      href: result.href,
      heading: result.heading,
      ...(result.heading !== result.page && { page: result.page }),
      rank: result.rank,
      excerpt: excerpt(result),
    }));
}

/** The stretch of the text with the most of the matched words, or the line the
 *  groups give the place where that has more of them. */
function excerpt({ text, about, terms }: SearchResult): string[] {
  const anyOf = [...terms]
    .sort((a, b) => b.length - a.length)
    .map(
      (term) =>
        term.replace(/[.*+?^${}()|[\]\\/]/g, "\\$&") +
        // What `processTerm` took off.
        (term.length > 2 ? "(?:e?s)?" : ""),
    )
    .join("|");
  const part = "[\\p{L}\\p{N}_$=!<>?&|]";
  const words = new RegExp(`(?<!${part})(?:${anyOf})(?!${part})`, "giu");
  const [inText, inAbout] = [text, about].map((source) =>
    bestStretch(source, words),
  );
  return !text || inAbout.variety > inText.variety
    ? inAbout.pieces
    : inText.pieces;
}

function bestStretch(
  text: string,
  words: RegExp,
): { variety: number; pieces: string[] } {
  const hits = [...text.matchAll(words)].map((hit) => ({
    word: processTerm(hit[0]),
    start: hit.index,
    end: hit.index + hit[0].length,
  }));
  const varietyFrom = (from: number) =>
    new Set(
      hits
        .filter(({ start, end }) => start >= from && end <= from + EXCERPT)
        .map(({ word }) => word),
    ).size;
  let best = hits[0]?.start ?? 0;
  let variety = varietyFrom(best);
  for (const { start } of hits) {
    const here = varietyFrom(start);
    if (here > variety) [best, variety] = [start, here];
  }

  // A few words before the first match, from the start of a word.
  let from = Math.max(0, best - 40);
  if (from > 0) {
    const space = text.indexOf(" ", from);
    from = space < 0 || space >= best ? best : space + 1;
  }
  let to = Math.min(text.length, from + EXCERPT);
  const lastSpace = text.lastIndexOf(" ", to);
  if (to < text.length && lastSpace > best) to = lastSpace;

  const pieces: string[] = [];
  let at = from;
  for (const { start, end } of hits) {
    if (start < at || end > to) continue;
    pieces.push(text.slice(at, start), text.slice(start, end));
    at = end;
  }
  pieces.push(text.slice(at, to));
  if (from > 0) pieces[0] = `… ${pieces[0]}`;
  if (to < text.length) pieces[pieces.length - 1] += " …";
  return { variety, pieces };
}
