"use client";

import { Heading } from "@astryxdesign/core/Heading";
import { proportional, Table } from "@astryxdesign/core/Table";
import { VStack } from "@astryxdesign/core/VStack";
import type { Figures } from "@/lib/tables";

/** Room for a column's longest figure on one line, in pixels. */
const widthFor = (index: number, rows: string[][]) =>
  Math.max(88, ...rows.map((row) => row[index].length * 8 + 16));

export default function FigureTables({ figures }: { figures: Figures[] }) {
  return (
    <VStack gap={8} paddingBlockStart={4}>
      {figures.map(({ title, columns, rows }) => (
        <VStack key={title} gap={3}>
          <Heading level={3}>{title}</Heading>
          <Table
            density="compact"
            aria-label={title}
            idKey="0"
            columns={columns.map((header, index) => ({
              key: String(index),
              header,
              align: index === 0 ? "start" : "end",
              width:
                index === 0
                  ? proportional(2, { minWidth: 130 })
                  : proportional(1, { minWidth: widthFor(index, rows) }),
            }))}
            data={rows.map((row) => Object.fromEntries(row.entries()))}
          />
        </VStack>
      ))}
    </VStack>
  );
}
