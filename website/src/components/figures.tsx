"use client";

import { Collapsible } from "@astryxdesign/core/Collapsible";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import dynamic from "next/dynamic";
import { useState, useSyncExternalStore } from "react";
import type { Figures } from "@/lib/tables";

const FigureTables = dynamic(() => import("@/components/figure-tables"), {
  loading: () => <Text color="secondary">Loading the tables…</Text>,
});

function onHashChange(read: () => void) {
  window.addEventListener("hashchange", read);
  return () => window.removeEventListener("hashchange", read);
}

/** The figures behind a page's charts, as tables. They and the code that draws
 *  them load when a visitor asks for them, or comes to `id` with the address. */
export function FiguresAsTables({
  id,
  figures,
}: {
  id?: string;
  figures: Figures[];
}) {
  const isAddressed = useSyncExternalStore(
    onHashChange,
    () => id !== undefined && window.location.hash === `#${id}`,
    () => false,
  );
  const [chosen, setChosen] = useState<boolean | null>(null);
  const isOpen = chosen ?? isAddressed;
  return (
    <VStack id={id}>
      <Collapsible
        trigger="All figures as a table"
        chevronPosition="start"
        isOpen={isOpen}
        onOpenChange={setChosen}
      >
        {isOpen && <FigureTables figures={figures} />}
      </Collapsible>
    </VStack>
  );
}
