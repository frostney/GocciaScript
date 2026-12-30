"use client";

import { Button } from "@astryxdesign/core/Button";
import {
  CommandPalette,
  CommandPaletteFooter,
  CommandPaletteInput,
  useCommandPaletteContext,
} from "@astryxdesign/core/CommandPalette";
import { useMediaQuery } from "@astryxdesign/core/hooks";
import { Text } from "@astryxdesign/core/Text";
import type { SearchableItem } from "@astryxdesign/core/Typeahead";
import { VStack } from "@astryxdesign/core/VStack";
import { useRouter } from "next/navigation";
import { Fragment, useEffect, useMemo, useRef, useState } from "react";
import { InlineText } from "@/components/inline-text";
import type { DocsMatch } from "@/lib/docs-search";

export type DocsSearchDialogProps = {
  isOpen: boolean;
  onOpenChange: (isOpen: boolean) => void;
  /** Hears where the reader goes, before the page changes. */
  onChoose: (href: string) => void;
};

type Item = SearchableItem<{ group: string; match: DocsMatch }>;

const GROUPS = ["For using GocciaScript", "For working on GocciaScript"];
/** How long a reader rests before a request goes out. */
const REST_MS = 120;

const ask = (query: string, signal?: AbortSignal) =>
  fetch(`/api/docs-search?q=${encodeURIComponent(query)}`, { signal });

/** The answers of `/api/docs-search`, each asked for once. */
function docsSearch(setHasFailed: (hasFailed: boolean) => void) {
  const answers = new Map<string, Item[]>();
  let request = new AbortController();
  return {
    bootstrap: () => {
      // The first answer can take a second, while the server reads its index.
      ask("").catch(() => {});
      return [];
    },
    cancel: () => request.abort(),
    search: async (typed: string): Promise<Item[]> => {
      const query = typed.trim().toLowerCase();
      const known = answers.get(query);
      if (known) {
        setHasFailed(false);
        return known;
      }
      request = new AbortController();
      const { signal } = request;
      await new Promise((resolve) => setTimeout(resolve, REST_MS));
      signal.throwIfAborted();
      try {
        const response = await ask(query, signal);
        if (!response.ok) throw new Error(`${response.status}`);
        const { matches }: { matches: DocsMatch[] } = await response.json();
        const items = matches.map((match) => ({
          id: match.href,
          label: match.heading,
          auxiliaryData: { group: GROUPS[match.rank > 0 ? 1 : 0], match },
        }));
        answers.set(query, items);
        setHasFailed(false);
        return items;
      } catch (error) {
        if (!signal.aborted) setHasFailed(true);
        throw error;
      }
    },
  };
}

/** The search of the docs: a field and the sections that fit it. */
export function DocsSearchDialog({
  isOpen,
  onOpenChange,
  onChoose,
}: DocsSearchDialogProps) {
  const router = useRouter();
  const [hasFailed, setHasFailed] = useState(false);
  const source = useMemo(() => docsSearch(setHasFailed), []);
  const hasKeyboard = useMediaQuery("(hover: hover)");
  return (
    <CommandPalette<Item>
      label="Search the docs"
      isOpen={isOpen}
      onOpenChange={onOpenChange}
      maxHeight="min(480px, 80dvh)"
      searchSource={source}
      value=""
      onValueChange={(href) => {
        if (!href) return;
        onChoose(href);
        router.push(href);
      }}
      input={<SearchInput />}
      footer={
        hasKeyboard ? undefined : (
          <CommandPaletteFooter>
            <CloseButton />
          </CommandPaletteFooter>
        )
      }
      renderItem={(item) =>
        item.auxiliaryData && <Match match={item.auxiliaryData.match} />
      }
      emptyBootstrapText={
        <InlineText>
          Type a word, an option such as `--max-memory` or an error message.
        </InlineText>
      }
      emptySearchText={<NoResults hasFailed={hasFailed} />}
    />
  );
}

/** Enter opens the best match while the reader has not moved to another, also
 *  when it comes before the answer. */
function SearchInput() {
  const palette = useCommandPaletteContext();
  const opensBest = useRef(false);
  useEffect(() => {
    if (!opensBest.current || !palette || palette.isBusy) return;
    opensBest.current = false;
    const [best] = palette.selectableItems;
    if (!best) return;
    palette.selectItem(best.value);
    palette.onClose();
  });
  const [, setAsked] = useState(0);
  return (
    <CommandPaletteInput
      label="Search the docs"
      placeholder="Search the docs"
      onChange={() => {
        opensBest.current = false;
      }}
      onKeyDown={(event) => {
        opensBest.current = false;
        if (
          event.key !== "Enter" ||
          event.nativeEvent.isComposing ||
          !palette?.search.trim() ||
          palette.highlightedIndex >= 0
        )
          return;
        event.preventDefault();
        opensBest.current = true;
        setAsked((asked) => asked + 1);
      }}
    />
  );
}

function CloseButton() {
  const palette = useCommandPaletteContext();
  return (
    <Button label="Close" variant="ghost" onClick={() => palette?.onClose()} />
  );
}

function NoResults({ hasFailed }: { hasFailed: boolean }) {
  const palette = useCommandPaletteContext();
  // The answer is on its way. The space keeps the line's height.
  if (palette?.isBusy) return "\u00a0";
  if (hasFailed) return "The search didn't answer. Please try again.";
  return (
    <>
      Nothing found for “{palette?.search.trim()}”. Try one word of it, or
      another name for the same thing.
    </>
  );
}

function Match({ match: { heading, page, excerpt } }: { match: DocsMatch }) {
  return (
    <VStack gap={0.5}>
      <Text weight="semibold">{heading}</Text>
      {page && <Text type="supporting">{page}</Text>}
      <Text type="supporting" color="secondary">
        {excerpt.map((piece, index) => (
          // The pieces of one text, which have nothing else to tell them apart.
          <Fragment key={index}>
            {index % 2 === 0 ? piece : <Text weight="semibold">{piece}</Text>}
          </Fragment>
        ))}
      </Text>
    </VStack>
  );
}
