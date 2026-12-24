"use client";

import { Collapsible } from "@astryxdesign/core/Collapsible";
import { Text } from "@astryxdesign/core/Text";
import dynamic from "next/dynamic";
import { useState } from "react";
import type { Figures } from "@/lib/performance-text";

const FigureTables = dynamic(() => import("@/components/figure-tables"), {
  loading: () => <Text color="secondary">Loading the tables…</Text>,
});

/** The figures behind a page's charts, as tables. They and the code that draws
 *  them load when a visitor asks for them. */
export function FiguresAsTables({ figures }: { figures: Figures[] }) {
  const [isOpen, setIsOpen] = useState(false);
  return (
    <Collapsible
      trigger="All figures as a table"
      chevronPosition="start"
      isOpen={isOpen}
      onOpenChange={setIsOpen}
    >
      {isOpen && <FigureTables figures={figures} />}
    </Collapsible>
  );
}
