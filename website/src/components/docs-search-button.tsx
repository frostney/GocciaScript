"use client";

import { Button } from "@astryxdesign/core/Button";
import { Icon } from "@astryxdesign/core/Icon";
import { Kbd } from "@astryxdesign/core/Kbd";
import { type ComponentType, useCallback, useEffect, useState } from "react";
import type { DocsSearchDialogProps } from "@/components/docs-search-dialog";

/** Opens the search of the docs. What the search is made of is loaded then,
 *  not with the page. */
export function DocsSearchButton({ width }: { width?: string }) {
  const [isOpen, setIsOpen] = useState(false);
  const [Dialog, setDialog] =
    useState<ComponentType<DocsSearchDialogProps> | null>(null);

  const open = useCallback(() => {
    setIsOpen(true);
    import("@/components/docs-search-dialog").then(
      (search) => setDialog(() => search.DocsSearchDialog),
      () => setIsOpen(false),
    );
  }, []);

  useEffect(() => {
    const onKeyDown = (event: KeyboardEvent) => {
      const isShortcut =
        event.key.toLowerCase() === "k" &&
        (event.metaKey || event.ctrlKey) &&
        !event.altKey &&
        !event.shiftKey;
      const isSlash =
        event.key === "/" &&
        !event.metaKey &&
        !event.ctrlKey &&
        !event.altKey &&
        !(event.target as Element).closest?.(
          "input, textarea, select, [contenteditable]",
        );
      if (event.defaultPrevented || !(isShortcut || isSlash)) return;
      event.preventDefault();
      open();
    };
    document.addEventListener("keydown", onKeyDown);
    return () => document.removeEventListener("keydown", onKeyDown);
  }, [open]);

  return (
    <>
      <Button
        label="Search the docs"
        variant="secondary"
        width={width}
        icon={<Icon icon="search" size="sm" />}
        endContent={<Kbd keys="mod+k" />}
        aria-haspopup="dialog"
        aria-keyshortcuts="Meta+K Control+K /"
        onClick={open}
      />
      {Dialog && <Dialog isOpen={isOpen} onOpenChange={setIsOpen} />}
    </>
  );
}
