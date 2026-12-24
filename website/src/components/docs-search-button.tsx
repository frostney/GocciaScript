"use client";

import { Button } from "@astryxdesign/core/Button";
import { Icon } from "@astryxdesign/core/Icon";
import { Kbd } from "@astryxdesign/core/Kbd";
import { usePathname } from "next/navigation";
import { type ComponentType, useCallback, useEffect, useState } from "react";
import type { DocsSearchDialogProps } from "@/components/docs-search-dialog";

/** Whether a key press opens the search: Cmd+K, Ctrl+K, or a slash that is not
 *  typed into a field. */
export function opensSearch({
  key,
  metaKey,
  ctrlKey,
  altKey,
  shiftKey,
  target,
}: Pick<
  KeyboardEvent,
  "key" | "metaKey" | "ctrlKey" | "altKey" | "shiftKey" | "target"
>): boolean {
  if (altKey) return false;
  // A browser that fills in a form sends an event without a key.
  if (metaKey || ctrlKey) return !shiftKey && key?.toLowerCase() === "k";
  return (
    key === "/" &&
    !(target as Element | null)?.closest?.(
      "input, textarea, select, [contenteditable]",
    )
  );
}

/** The result a reader chose, until its page is on show. */
let chosen: string | undefined;

/** Reads on at the place a result leads to, as after a link in the page:
 *  closing the search has put the focus back on its button. */
function goOnAtChosen(pathname: string) {
  if (!chosen) return;
  const [page, id] = chosen.split("#");
  if (page !== pathname) return;
  chosen = undefined;
  const heading = id
    ? document.getElementById(id)
    : document.querySelector<HTMLElement>("main h1");
  if (!heading) return;
  heading.tabIndex = -1;
  heading.focus({ preventScroll: true });
  // The router does not scroll to a place that is in the address already.
  if (id) heading.scrollIntoView();
  else scrollTo(0, 0);
}

/** Opens the search of the docs. What the search is made of is loaded then,
 *  not with the page. */
export function DocsSearchButton({ width }: { width?: string }) {
  const [isOpen, setIsOpen] = useState(false);
  const [Dialog, setDialog] =
    useState<ComponentType<DocsSearchDialogProps> | null>(null);
  const [hasFailed, setHasFailed] = useState(false);

  const pathname = usePathname();
  useEffect(() => {
    if (!isOpen) goOnAtChosen(pathname);
  }, [isOpen, pathname]);

  const open = useCallback(() => {
    // The browser does not ask again for code that did not load.
    if (hasFailed) return location.reload();
    setIsOpen(true);
    import("@/components/docs-search-dialog").then(
      (search) => setDialog(() => search.DocsSearchDialog),
      () => {
        setIsOpen(false);
        setHasFailed(true);
      },
    );
  }, [hasFailed]);

  useEffect(() => {
    const onKeyDown = (event: KeyboardEvent) => {
      if (event.defaultPrevented || !opensSearch(event)) return;
      event.preventDefault();
      open();
    };
    document.addEventListener("keydown", onKeyDown);
    return () => document.removeEventListener("keydown", onKeyDown);
  }, [open]);

  const label = hasFailed ? "Reload the page to search" : "Search the docs";
  return (
    <>
      <Button
        label={label}
        variant="secondary"
        width={width}
        icon={<Icon icon="search" size="sm" />}
        endContent={!hasFailed && <Kbd keys="mod+k" />}
        // Without it the keys are part of the name, also where they are hidden.
        aria-label={label}
        aria-haspopup="dialog"
        aria-keyshortcuts="Meta+K Control+K /"
        onClick={open}
      />
      {Dialog && (
        <Dialog
          isOpen={isOpen}
          onOpenChange={setIsOpen}
          onChoose={(href) => {
            chosen = href;
          }}
        />
      )}
    </>
  );
}
